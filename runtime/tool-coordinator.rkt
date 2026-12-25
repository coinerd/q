#lang racket/base

;; runtime/tool-coordinator.rkt — tool call extraction, scheduling, and result assembly
;; STABILITY: internal
;;
;; Extracted from runtime/iteration.rkt (A-02, v0.16.1 Wave 4) for
;; single-responsibility separation. Handles the tool-call lifecycle
;; within an agent iteration:
;;   1. Extract tool calls from assistant messages
;;   2. Dispatch hooks (tool-call, tool.execution.start/end)
;;   3. Run tool batch through scheduler
;;   4. Emit typed tool-execution-start/end events via emit-typed-event!
;;   5. Create tool-result messages
;;   6. Dispatch tool-result hooks
;;
;; ── LAYER EXCEPTION (same as iteration.rkt, ARCH-01 / #341) ──
;; Upward imports into tools/ and extensions/ layers. See iteration.rkt
;; header comment for full rationale.

(require racket/contract
         racket/dict
         racket/list
         racket/path
         json
         (only-in "session/session-config.rkt"
                  session-config?
                  hash->session-config
                  config-settings
                  config-provider
                  config-model-name
                  config-session-index
                  config-parallel-tools
                  config-permission-config
                  config-project-dir)
         (only-in "../util/tool/tool-types.rkt" tool-call?)
         (only-in "layer-adapters.rkt" tool-result? tool-registry?)
         ;; v1.03.11 W2 (#10366): single trusted channel for completion evidence,
         ;; plus the corrective W5 (#10370) production wiring.
         (only-in "context-assembly/trusted-evidence.rkt"
                  trusted-completion-metadata
                  current-completion-verification-runtime
                  call-with-completion-evidence-context
                  produce-completion-evidence!
                  clear-completion-evidence!)
         ;; v1.03.12 P1 (T2/T3): bounded/redacted gate decision telemetry.
         (only-in "context-assembly/completion-gate-telemetry.rkt"
                  make-completion-gate-event)
         (only-in "../util/content/content-parts.rkt" make-tool-result-part tool-call-part?)
         (only-in "../util/event/event.rkt" make-event)
         ;; Pure extraction utilities (moved to util/tool/tool-extract.rkt)
         (only-in "../util/tool/tool-extract.rkt"
                  extract-tool-calls-from-messages
                  find-malformed-tool-calls
                  parse-tool-call-args)
         (only-in "../util/message/message.rkt"
                  message?
                  message-id
                  message-role
                  message-content
                  make-message)
         (only-in "../util/tool/tool-types.rkt"
                  make-tool-call
                  tool-call-id
                  tool-call-name
                  tool-call-arguments
                  tool-result-content)
         (only-in "../util/content/content-parts.rkt"
                  tool-call-part-id
                  tool-call-part-name
                  tool-call-part-arguments)
         (only-in "../util/tool/tool-types.rkt" tool-result-is-error?)
         "../util/event/event-bus.rkt"
         ;; ARCH-01 upward import — runtime→tools
         (only-in "layer-adapters.rkt" make-exec-context make-error-result list-tools-jsexpr)
         ;; W2: the exec-context carries THIS session's trusted scratch root; the
         ;; direct and sandboxed planes both key off that one value.
         (only-in "layer-adapters.rkt" allocated-session-scratch-root)
         ;; Permission gate via adapter
         (only-in "layer-adapters.rkt" permission-config? make-default-permission-config)
         ;; ARCH-01 upward import via adapter
         (only-in "layer-adapters.rkt" run-tool-batch scheduler-result scheduler-result-results)
         ;; Hooks + extension registry via adapter
         (only-in "layer-adapters.rkt" dispatch-hooks extension-registry?)
         (only-in "../util/event/event-bus.rkt" event-bus?)
         (only-in "session/session-store.rkt" append-entries!)
         ;; W1 (#10218): durable task-ledger append at the typed-outcome
         ;; boundary. Telemetry (outcome.captured) stays; durability is added
         ;; only when the session opts into `task-ledger-enabled?`.
         (only-in "task-memory/task-ledger-store.rkt"
                  task-ledger-enabled?
                  load-task-ledger-events
                  persist-classified-outcomes!)
         (only-in "../runtime/settings.rkt"
                  q-settings
                  q-settings?
                  q-settings-global
                  q-settings-project
                  q-settings-merged)
         (only-in "../llm/provider.rkt" provider?)
         (only-in "../util/content/content-helpers.rkt" tool-result-content->string)
         (only-in "../util/ids.rkt" generate-id now-seconds)
         (only-in "../util/cancellation.rkt" cancellation-token?)
         (only-in "../util/capability.rkt" current-session-capabilities)
         (only-in "../util/hook-types.rkt" hook-result-action hook-result-payload hook-result?)
         ;; QUAL-01 (v0.22.0): shared runtime helpers
         (only-in "runtime-helpers.rkt" emit-session-event! maybe-dispatch-hooks)
         ;; G13: typed event emission for tool execution
         (only-in "../agent/event-emitter.rkt" emit-typed-event!)
         (only-in "../agent/event-structs/tool-events.rkt"
                  make-tool-execution-start-event
                  make-tool-execution-end-event
                  make-tool-execution-update-event)
         ;; P2: outcome classification for trace emissions
         (only-in "../util/outcome/outcome-types.rkt"
                  classify-tool-outcome
                  typed-tool-outcome-kind
                  typed-tool-outcome-status
                  typed-tool-outcome-payload))

(provide (contract-out [extract-tool-calls-from-messages (-> (listof message?) (listof tool-call?))]
                       [make-tool-result-messages
                        (-> (listof tool-call?) (listof tool-result?) string? (listof message?))]
                       [handle-tool-calls-pending
                        (->* ((listof message?) ; new-msgs
                              list? ; ctx-with-steering
                              (or/c extension-registry? #f) ; ext-reg
                              (or/c tool-registry? #f) ; reg
                              event-bus? ; bus
                              string? ; session-id
                              (or/c path-string? path?) ; log-path
                              (or/c cancellation-token? #f) ; token
                              session-config?) ; config
                             (#:permission-config (or/c permission-config? #f))
                             (listof message?))]
                       [handle-tool-calls-pending/outcome
                        (->* ((listof message?) list?
                                                (or/c extension-registry? #f)
                                                (or/c tool-registry? #f)
                                                event-bus?
                                                string?
                                                (or/c path-string? path?)
                                                (or/c cancellation-token? #f)
                                                session-config?)
                             (#:permission-config (or/c permission-config? #f))
                             tool-batch-outcome?)]))
(provide (struct-out tool-batch-outcome))

;; v1.03.11 W5 (#10370): a completion decision is any set-task-state call with
;; a task-complete event. Only the event/name are read from the call; NEVER the
;; tool arguments for evidence. Tool arguments cannot forge a verification.
(define (task-complete-tool-call? tc)
  (and (equal? (tool-call-name tc) "set-task-state")
       (let ([args (parse-tool-call-args (tool-call-arguments tc))])
         (and (hash? args) (member (hash-ref args 'event #f) '("task-complete" task-complete))))))

;; D1 (#9351): pre-start dispatch deadline for tool batches, in milliseconds.
;; 0 or #f disables the watchdog (legacy behavior).
(define current-tool-dispatch-timeout-ms (make-parameter 60000))
;; Pure helpers (W2 #4192)
(provide classify-tool-results
         build-blocked-tool-results
         permission-config-for-execution
         capabilities-for-tool-execution
         current-tool-dispatch-timeout-ms)

;; v0.31.5 W1: export struct
(provide tool-call-actions
         tool-call-actions?
         tool-call-actions-calls-to-run
         tool-call-actions-blocked?
         tool-call-actions-final-calls
         find-malformed-tool-calls)

;; ============================================================
;; Tool runtime settings
;; ============================================================

(define (settings-for-tool-execution config)
  (define settings (config-settings config))
  (define provider (config-provider config))
  (define model (config-model-name config))
  (define merged
    (cond
      [(q-settings? settings) (q-settings-merged settings)]
      [(hash? settings) settings]
      [else (hash)]))
  (define with-provider
    (if (provider? provider)
        (hash-set merged 'provider provider)
        merged))
  (define with-model
    (if model
        (hash-set (hash-set with-provider 'model model) 'default-model model)
        with-provider))
  (if (q-settings? settings)
      (q-settings (q-settings-global settings) (q-settings-project settings) with-model)
      with-model))

;; Select the permission config used by normal agent tool execution.
;; A valid explicit per-call config takes precedence over the session-resolved
;; config; the final fallback remains deny-by-default.
(define (permission-config-for-execution config explicit)
  (or explicit (config-permission-config config) (make-default-permission-config)))

;; Resolve capability authority at the runtime boundary. A configured session
;; value wins; otherwise capture the current session parameter. make-exec-context
;; canonicalizes this value into an immutable fail-closed snapshot.
(define (capabilities-for-tool-execution config)
  (if (dict-has-key? config 'capabilities)
      (dict-ref config 'capabilities)
      (current-session-capabilities)))

;; ============================================================
;; Helpers (QUAL-01: emit-session-event! and maybe-dispatch-hooks
;;           now imported from runtime-helpers.rkt)
;; ============================================================

;; now-seconds imported from util/ids.rkt

;; ============================================================
;; Exported functions
;; ============================================================

;; The structured result keeps the complete next-iteration context separate
;; from just the calls/results produced by this batch.  This prevents callers
;; from mistaking historical tool messages in the context for current results.
(struct tool-batch-outcome (updated-context effective-current-calls current-result-messages)
  #:transparent)

;; v0.31.5 W1: Pure function for tool-call actions
(struct tool-call-actions (calls-to-run blocked? final-calls))

;; classify-tool-results : (listof tool-call?) (listof tool-result?) -> (listof hasheq?)
;; Pure: maps tool calls + results to status classification hashes.
(define (classify-tool-results tool-calls results)
  (for/list ([tc (in-list tool-calls)]
             [tr (in-list results)])
    (hasheq 'name (tool-call-name tc) 'status (if (tool-result-is-error? tr) 'error 'completed))))

;; build-blocked-tool-results : (listof tool-call?) -> (listof tool-result?)
;; Pure: creates error results for every tool call when execution is blocked.
(define (build-blocked-tool-results tool-calls)
  (for/list ([tc (in-list tool-calls)])
    (make-error-result (format "Tool call '~a' blocked by extension" (tool-call-name tc)))))

(define (compute-tool-call-actions tool-calls amended hook-res)
  (if (and hook-res (eq? (hook-result-action hook-res) 'block))
      (tool-call-actions '() #t tool-calls)
      (tool-call-actions amended #f '())))

;; extract-tool-calls-from-messages, find-malformed-tool-calls, and
;; parse-tool-call-args are now imported from util/tool/tool-extract.rkt

;; True for read results whose contents are durable planning artifacts.
;; planning-read addresses .planning indirectly by artifact name, while the
;; ordinary read tool must name a path within a .planning directory.
(define (planning-read-call? tc)
  (define name (tool-call-name tc))
  (define args (tool-call-arguments tc))
  (define raw-path (and (hash? args) (or (hash-ref args 'path #f) (hash-ref args "path" #f))))
  (define path-text
    (cond
      [(path? raw-path) (path->string raw-path)]
      [(string? raw-path) raw-path]
      [else #f]))
  (or (equal? name "planning-read")
      (and (equal? name "read")
           path-text
           (regexp-match? #px"(^|[/\\\\])\\.planning([/\\\\]|$)" path-text))))

;; Create tool-result messages from scheduler results.
(define (make-tool-result-messages tool-calls results parent-msg-id)
  (for/list ([tc (in-list tool-calls)]
             [tr (in-list results)])
    (define msg-id (generate-id))
    (define error? (tool-result-is-error? tr))
    (define base-meta (hasheq 'toolCallId (tool-call-id tc) 'isError error?))
    (define meta
      (if (and (not error?) (planning-read-call? tc))
          (hash-set* base-meta 'gsd-pin #t 'gsd-pin-reason "successful planning artifact read")
          base-meta))
    (make-message msg-id
                  parent-msg-id
                  'tool
                  'tool-result
                  (list (make-tool-result-part (tool-call-id tc) (tool-result-content tr) error?))
                  (now-seconds)
                  meta)))

;; Handle tool-calls-pending: extract calls, run through scheduler, emit events,
;; and return updated context for the next loop iteration.
;; Phase 1: Preparation + Hook dispatch (EFFECTFUL — calls extension hooks)
(define (prepare-tool-execution-phase new-msgs ext-reg)
  (define tool-calls (extract-tool-calls-from-messages new-msgs))
  (define assistant-msg-id (latest-assistant-message-id new-msgs))
  (define-values (amended hook-res) (maybe-dispatch-hooks ext-reg 'tool-call tool-calls))
  (define actions (compute-tool-call-actions tool-calls amended hook-res))
  (values tool-calls assistant-msg-id actions))

;; Phase 2: Execution + Event emission (EFFECTFUL — scheduler + events)
(define (execute-tool-batch-phase tool-calls-to-run
                                  reg
                                  ext-reg
                                  bus
                                  session-id
                                  log-path
                                  token
                                  config
                                  per-tool-start-ms
                                  batch-start-ms
                                  perm-cfg
                                  #:claim-dispatch [claim-dispatch (lambda () #t)])
  ;; Dispatch 'tool.execution.started hook before tool batch
  (when (and ext-reg (not (null? tool-calls-to-run)))
    (maybe-dispatch-hooks
     ext-reg
     'tool.execution.started
     (hasheq 'tools (map tool-call-name tool-calls-to-run) 'count (length tool-calls-to-run))))
  ;; B3 fix: Emit tool.execution.updated event so TUI shows progress
  ;; during long-running tool batches (e.g. bash commands with 120s timeouts).
  (when (not (null? tool-calls-to-run))
    (emit-typed-event!
     bus
     (make-tool-execution-update-event
      #:session-id session-id
      #:turn-id #f
      #:timestamp (current-inexact-milliseconds)
      #:tool-name (format "~a tools starting" (length tool-calls-to-run))
      #:progress (hasheq 'total (length tool-calls-to-run) 'running (length tool-calls-to-run)))))
  ;; D1 (#9351): execution counts as STARTED only after the first progress
  ;; emit succeeded. publish! is synchronous fan-out, so a stalled subscriber
  ;; here (the 01M05MCKP incident) must trip the pre-start deadline, not
  ;; wait forever. FLOW-F1 (#10062): the start decision is an atomic
  ;; claim-dispatch swap at this exact point — once it succeeds the
  ;; scheduler owns the batch and the watchdog cannot revoke it; a #f
  ;; return means the watchdog already revoked dispatch authority while
  ;; this thread was stalled in the publish, and the batch must not run.
  ;; FLOW-F1-R1 (#10103 review round 2): even empty/malformed-only batches
  ;; must claim authority. A literal #t here made the later persistence
  ;; check unconditional for those batches, so a phase-1 stall past the
  ;; deadline could still append late results beside watchdog synthetics.
  ;; Permission-blocked batches never enter this phase (they claim via the
  ;; blocked-claimed? path in run-phases instead).
  (define dispatch-claimed? (claim-dispatch))
  ;; W5 (#10370): produce trusted completion evidence at the real decision
  ;; boundary — after dispatch is claimed (so check subprocess time is not
  ;; charged to the dispatch watchdog) and before the immutable exec-context
  ;; metadata snapshot below. The producer no-ops unless the runtime record
  ;; explicitly enables the gate; any check failure is fail-closed.
  (define gate-runtime (current-completion-verification-runtime))
  (define gate-enabled?
    (eq? (and (hash? gate-runtime) (hash-ref gate-runtime 'enabled? #f)) #t))
  (define task-complete-call? (ormap task-complete-tool-call? tool-calls-to-run))
  (define (emit-gate-event! name fields)
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning "completion gate telemetry failed: ~a"
                                              (exn-message e)))])
      (emit-session-event! bus session-id name (make-completion-gate-event name fields))))
  (when (and gate-enabled? dispatch-claimed? reg task-complete-call?)
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning "completion evidence production failed: ~a"
                                              (exn-message e))
                                 (clear-completion-evidence!))])
      (define ev (produce-completion-evidence!))
      (emit-gate-event!
       "tool.completion-gate.evidence"
       (hasheq 'result
               (hash-ref ev 'result #f)
               'preflight-reason
               (hash-ref ev 'preflight-reason #f)
               'verification-ms
               (hash-ref ev 'verification-ms 0)
               'checks-count
               (hash-ref ev 'checks-count 0)
               'timed-out-checks
               (hash-ref ev 'timed-out-checks 0)
               'attempts
               (hash-ref ev 'attempts 0)))
      (emit-gate-event!
       "tool.completion-gate.decision"
       (hasheq 'gate-enabled? #t
               'task-complete-call? #t
               'evidence-produced? (if ev #t #f)
               'preflight-reason? (hash-ref ev 'preflight-reason #f)))))
  ;; Feature-off emits no telemetry; gate-ON batches without a task-complete
  ;; call directly measure non-exercise instead of inferring it from checks.
  (when (and gate-enabled? (not (and dispatch-claimed? reg task-complete-call?)))
    (emit-gate-event!
     "tool.completion-gate.decision"
     (hasheq 'gate-enabled? #t
             'task-complete-call? #f
             'evidence-produced? #f
             'preflight-reason? #f)))
  (define sched-result
    (cond
      [(or (not dispatch-claimed?) (not reg)) (scheduler-result '() (hasheq))]
      [else
       ;; The coordinator already dispatched the batch-level 'tool-call hook in
       ;; preparation. Suppress the scheduler's per-call duplicate while still
       ;; forwarding execution lifecycle hooks.
       (let ([hook-dispatcher-fn (and ext-reg
                                      (lambda (hook-point payload)
                                        (and (not (eq? hook-point 'tool-call))
                                             (dispatch-hooks hook-point payload ext-reg))))])
         (run-tool-batch
          tool-calls-to-run
          reg
          #:hook-dispatcher hook-dispatcher-fn
          #:exec-context
          (make-exec-context
           #:working-directory
           (or (config-project-dir config) (current-directory) (path-only log-path))
           #:cancellation-token token
           #:event-publisher
           (lambda (event-type payload)
             (cond
               [(equal? event-type "tool.execution.started")
                (define tcid (hash-ref payload 'tool-call-id #f))
                (define start-ms (hash-ref payload 'start-ms (current-inexact-milliseconds)))
                (when tcid
                  (hash-set! per-tool-start-ms tcid start-ms))
                (emit-typed-event! bus
                                   (make-tool-execution-start-event
                                    #:session-id session-id
                                    #:turn-id #f
                                    #:timestamp (current-inexact-milliseconds)
                                    #:tool-name (hash-ref payload 'tool-name "unknown")
                                    #:tool-call-id (or tcid "unknown")))]
               [else (emit-session-event! bus session-id event-type payload)]))
           #:runtime-settings (settings-for-tool-execution config)
           #:call-id (generate-id)
           #:session-metadata
           (let ([base-meta
                  (hasheq 'session-id session-id 'session-index (config-session-index config))]
                 [cev (trusted-completion-metadata)])
             (if cev
                 (hash-set base-meta 'completion-verification cev)
                 base-meta))
           #:permission-config (permission-config-for-execution config perm-cfg)
           #:capabilities (capabilities-for-tool-execution config)
           ;; W2: one trusted scratch root per agent session. A
           ;; session with no allocation sends #f: there is no
           ;; process-wide fallback that sanctions the scratch
           ;; base directory.
           #:scratch-root (and session-id (allocated-session-scratch-root session-id)))
          #:parallel? (config-parallel-tools config)))]))
  ;; Dispatch 'tool.execution.completed hook after tool batch
  ;; FLOW-F1-R1 (#10103 review): a lost claim means the watchdog revoked
  ;; dispatch while this thread was stalled — skip all post-execution
  ;; extension effects; the watchdog owns this batch's answers.
  (when (and dispatch-claimed? ext-reg (not (null? tool-calls-to-run)))
    (maybe-dispatch-hooks ext-reg
                          'tool.execution.completed
                          (hasheq 'tools
                                  (classify-tool-results tool-calls-to-run
                                                         (scheduler-result-results sched-result))
                                  'count
                                  (length tool-calls-to-run))))
  ;; G13: Emit typed tool-execution-end events.
  ;; v0.99.50 W3: Also emit a correlated protocol record because the v1 typed
  ;; end-event schema predates tool-call identity and cannot be changed without
  ;; breaking its public/red-module contract.
  (for ([tc (in-list tool-calls-to-run)]
        [tr (in-list (scheduler-result-results sched-result))])
    (define duration-ms
      (inexact->exact (floor (- (current-inexact-milliseconds)
                                (hash-ref per-tool-start-ms (tool-call-id tc) batch-start-ms)))))
    (define result-summary (if (tool-result-is-error? tr) 'error 'completed))
    (emit-typed-event! bus
                       (make-tool-execution-end-event
                        #:session-id session-id
                        #:turn-id #f
                        #:timestamp (current-inexact-milliseconds)
                        #:tool-name (tool-call-name tc)
                        #:duration-ms duration-ms
                        #:result-summary result-summary
                        #:result-error (and (tool-result-is-error? tr) (tool-result-error-text tr))
                        #:result (and (not (tool-result-is-error? tr)) (tool-result-content tr))))
    (emit-session-event! bus
                         session-id
                         "tool.execution.correlated-completed"
                         (hasheq 'tool-name
                                 (tool-call-name tc)
                                 'tool-call-id
                                 (tool-call-id tc)
                                 'duration-ms
                                 duration-ms
                                 'result-present?
                                 #t
                                 'result-summary
                                 result-summary)))
  ;; FLOW-F1 (#10062): surface the claim result so the caller can skip
  ;; assembly and persistence for a batch whose dispatch was revoked.
  (values sched-result dispatch-claimed?))

;; Helper: extract error text from tool-result content for event propagation.
;; Bug fix (v0.97.x): ALL tool failures showed "tool failed" because
;; tool-execution-end-event had no error text field.
(define (tool-result-error-text tr)
  (define content (tool-result-content tr))
  (cond
    [(string? content) content]
    [(pair? content)
     (define first-part (car content))
     (if (hash? first-part)
         (or (hash-ref first-part 'text #f) (format "~a" content))
         (format "~a" content))]
    [else (format "~a" content)]))

;; Phase 3: Assembly (pure result construction)
(define (assemble-tool-results-phase tool-calls
                                     tool-calls-to-run
                                     sched-result
                                     assistant-msg-id
                                     tool-call-blocked?
                                     ext-reg)
  (define tool-result-msgs
    (if tool-call-blocked?
        (make-tool-result-messages tool-calls
                                   (build-blocked-tool-results tool-calls)
                                   assistant-msg-id)
        (make-tool-result-messages tool-calls-to-run
                                   (scheduler-result-results sched-result)
                                   assistant-msg-id)))
  ;; Dispatch 'tool-result hook
  (define tool-result-msgs-amended
    (let-values ([(amended hook-res) (maybe-dispatch-hooks ext-reg 'tool-result tool-result-msgs)])
      (if (and hook-res (eq? (hook-result-action hook-res) 'block)) tool-result-msgs amended)))
  ;; F1: Validate -- filter to only message? values
  (filter message? tool-result-msgs-amended))

;; Orchestrator: ties the three phases together.
(define (handle-tool-calls-pending/outcome new-msgs
                                           ctx-with-steering
                                           ext-reg
                                           reg
                                           bus
                                           session-id
                                           log-path
                                           token
                                           config-raw
                                           #:permission-config [perm-cfg #f])
  (define config
    (if (session-config? config-raw)
        config-raw
        (hash->session-config config-raw)))
  ;; D1 (#9351): pre-start dispatch deadline. Phases 1+2 run on a worker
  ;; thread. If tool execution has not STARTED within the deadline (e.g. a
  ;; synchronous bus subscriber stalls the first tool.execution.updated
  ;; publish — the 01M05MCKP incident: 35 dispatches accepted, 34 started,
  ;; turn open for 92 minutes), emit tool.dispatch.timeout and answer every
  ;; pending call with a synthetic error tool-result so the model can react
  ;; and the turn recovers instead of hanging forever. Once execution HAS
  ;; started, the scheduler's own per-tool timeouts own the remainder: the
  ;; wait is unbounded. A deadline of 0/#f disables the watchdog entirely.
  ;; FLOW-F1 (#10062): start-vs-timeout is arbitrated by a single authority
  ;; cell. Exactly one side can win the atomic pending->… swap, so a batch
  ;; either runs to completion under scheduler ownership OR is answered by
  ;; the synthetic timeout — never both. Before this fix the watchdog
  ;; persisted synthetic results while the unstalled worker could still
  ;; execute the batch and append a second durable result per call.
  (define dispatch-authority (box 'pending))
  (define (claim-dispatch!)
    (box-cas! dispatch-authority 'pending 'started))
  (define result-ch (make-channel))
  ;; FLOW-F1-N2 (#10103): read and normalize the watchdog value BEFORE the
  ;; worker spawns. #f or 0 disables the deadline (legacy behavior); any
  ;; normalization failure must surface on this thread rather than orphan an
  ;; unowned worker already running the batch.
  (define timeout-ms (let ([v (current-tool-dispatch-timeout-ms)]) (and v (positive? v) v)))
  ;; FLOW-F1-R1 (#10103): after a won revocation no consumer remains for
  ;; result-ch, so a bare channel-put would park the worker on a channel
  ;; nobody drains — retirement then depends on GC reaping, not on bounded
  ;; completion. The worker rendezvouses with the consumer OR the retire
  ;; notice (posted exactly when the watchdog abandons result-ch), so it
  ;; always retires promptly.
  (define retire-sem (make-semaphore))
  (define (run-phases)
    (let/ec bail
      (define (bail-revoked!)
        (bail 'dispatch-revoked))
      ;; Phase 1: Preparation
      (define-values (tool-calls assistant-msg-id actions)
        (prepare-tool-execution-phase new-msgs ext-reg))
      (define tool-calls-to-run (tool-call-actions-calls-to-run actions))
      (define tool-call-blocked? (tool-call-actions-blocked? actions))
      ;; A permission-blocked batch never dispatches execution; that is a
      ;; normal outcome, not a watchdog timeout. Claim authority so the
      ;; watchdog stands down — and if the watchdog already revoked while
      ;; phase 1 hooks ran, the lost claim must propagate exactly like the
      ;; stall path so blocked results are not persisted beside synthetics.
      (define blocked-claimed?
        (if tool-call-blocked?
            (claim-dispatch!)
            #f))
      ;; Phase 2: Execution
      (define batch-start-ms (current-inexact-milliseconds))
      (define per-tool-start-ms (make-hash))
      (define-values (sched-result dispatch-claimed?)
        (if tool-call-blocked?
            (values (scheduler-result '() (hasheq)) blocked-claimed?)
            (execute-tool-batch-phase tool-calls-to-run
                                      reg
                                      ext-reg
                                      bus
                                      session-id
                                      log-path
                                      token
                                      config
                                      per-tool-start-ms
                                      batch-start-ms
                                      perm-cfg
                                      #:claim-dispatch claim-dispatch!)))
      ;; FLOW-F1-R1 (#10103 review): resolve persistence authority immediately
      ;; after phase 2. When the watchdog has revoked dispatch (the stalled
      ;; batch path), assembly and its side-effecting extension hooks
      ;; (tool-result / tool.execution.completed) must NOT run at all — the
      ;; watchdog owns answers and durable records for that batch.
      (define persist-committed? (or dispatch-claimed? (claim-dispatch!)))
      (unless persist-committed?
        (bail-revoked!))
      ;; Phase 3: Assembly
      (define malformed-calls (find-malformed-tool-calls new-msgs))
      (define assembled-msgs
        (assemble-tool-results-phase tool-calls
                                     tool-calls-to-run
                                     sched-result
                                     assistant-msg-id
                                     tool-call-blocked?
                                     ext-reg))
      ;; v0.99.78 Bug A: malformed tool-call arguments must not kill the turn.
      ;; Append an error tool-result for each malformed call so the model sees
      ;; the parse failure and can retry with corrected JSON. The malformed
      ;; calls were excluded from extraction, so they never execute; the error
      ;; result answers their tool_call_id, preventing orphaned tool_calls on
      ;; the next request.
      (define validated-msgs
        (if (null? malformed-calls)
            assembled-msgs
            (append assembled-msgs
                    (malformed-call-result-messages malformed-calls assistant-msg-id))))
      ;; P2: Emit outcome-capture trace for classified tool outcomes.
      ;; W1 (#10218): at the SAME boundary, append the safe typed outcomes to
      ;; the session's append-only task ledger when opted in. No raw tool
      ;; output, no session-log mutation, no index/hash-chain change.
      (unless tool-call-blocked?
        (define classified
          (for/list ([tc (in-list tool-calls-to-run)]
                     [tr (in-list (scheduler-result-results sched-result))])
            (define tool-outcome (classify-tool-outcome tc tr))
            (when tool-outcome
              (emit-session-event! bus
                                   session-id
                                   "outcome.captured"
                                   (hasheq 'tool-name
                                           (tool-call-name tc)
                                           'outcome-kind
                                           (typed-tool-outcome-kind tool-outcome)
                                           'status
                                           (typed-tool-outcome-status tool-outcome)
                                           'has-payload
                                           (positive? (hash-count (typed-tool-outcome-payload
                                                                   tool-outcome))))))
            (cons tc tool-outcome)))
        (when (task-ledger-enabled? config)
          (define session-dir (path-only log-path))
          (define prior-events (load-task-ledger-events session-dir))
          (persist-classified-outcomes! session-dir session-id config classified prior-events)))
      ;; FLOW-F1 (#10062): a durable append must never race a won revocation.
      ;; If execution claimed authority this is trivially true; otherwise
      ;; (empty-batch paths where the phase never claims) resolve any pending
      ;; race atomically here. When the watchdog already revoked, skip
      ;; persistence AND surface a revoked marker instead of an outcome —
      ;; the watchdog owns the durable record.
      (when persist-committed?
        (append-entries! log-path validated-msgs))
      (define effective-current-calls
        (if tool-call-blocked?
            (tool-call-actions-final-calls actions)
            tool-calls-to-run))
      (if persist-committed?
          (tool-batch-outcome (append ctx-with-steering new-msgs validated-msgs)
                              effective-current-calls
                              validated-msgs)
          'dispatch-revoked)))
  ;; W5 (#10370): every tool batch runs in its own thread-local evidence
  ;; context with a fresh attempt counter. Parameters inherited from the
  ;; caller are deliberately replaced here so concurrent sessions/batches
  ;; cannot share evidence, attempts or bindings.
  (define rt (current-completion-verification-runtime))
  (define exec-directory
    (or (config-project-dir config)
        (and (path-string? log-path) (path-only log-path))
        (current-directory)))
  ;; Establish the batch-local evidence parameters BEFORE spawning so the
  ;; worker inherits them at creation. No setup work is added inside the
  ;; worker ahead of phase 1, preserving the pre-start watchdog deadline.
  (call-with-completion-evidence-context
   rt
   #:session-id (or session-id "unknown")
   #:turn-id (or (latest-assistant-message-id new-msgs) "unknown")
   #:directory exec-directory
   #:log-path log-path
   (lambda ()
     (thread (lambda ()
               (define msg
                 (with-handlers ([exn:fail? (lambda (e) (list 'exn e))])
                   (list 'ok (run-phases))))
               (sync (channel-put-evt result-ch msg) retire-sem)))))
  (define (claim->revoke!)
    (box-cas! dispatch-authority 'pending 'revoked))
  (define signal
    (cond
      [(not timeout-ms) (sync result-ch)]
      [else
       (define sig (sync result-ch (alarm-evt (+ (current-inexact-milliseconds) timeout-ms))))
       (cond
         [(pair? sig) sig]
         ;; Deadline expired: atomically revoke dispatch authority. If the
         ;; revoke WINS, no execution started — answer synthetically. If it
         ;; FAILS, execution already started: the scheduler owns the batch
         ;; and its per-tool timeouts own the remainder of the wait.
         [(claim->revoke!) 'dispatch-timeout]
         [else (sync result-ch)])]))
  (cond
    [(eq? signal 'dispatch-timeout)
     ;; FLOW-F1-R1 (#10103): this branch abandons result-ch; release the
     ;; worker from its terminal rendezvous first so it retires in bounded
     ;; time even if synthesis or persistence below raises.
     (semaphore-post retire-sem)
     (define pending-calls (extract-tool-calls-from-messages new-msgs))
     (emit-session-event! bus
                          session-id
                          "tool.dispatch.timeout"
                          (hasheq 'waited-ms
                                  timeout-ms
                                  'tool-call-ids
                                  (map (lambda (tc) (or (tool-call-id tc) "unknown")) pending-calls)
                                  'count
                                  (length pending-calls)))
     ;; FLOW-F1-N1 (#10103): malformed calls are excluded from extraction,
     ;; so the synthetic pass must answer them too — exactly one answer per
     ;; input id, parse-error semantics preserved from the assembly path.
     (define synthetic-msgs
       (append (synthetic-dispatch-timeout-results pending-calls timeout-ms)
               (malformed-call-result-messages (find-malformed-tool-calls new-msgs)
                                               (latest-assistant-message-id new-msgs))))
     ;; Persist the synthetic answers so the next model request never sees
     ;; orphaned tool_calls (which providers reject with 400s).
     (append-entries! log-path synthetic-msgs)
     (tool-batch-outcome (append ctx-with-steering new-msgs synthetic-msgs)
                         pending-calls
                         synthetic-msgs)]
    [(and (pair? signal) (eq? (car signal) 'exn)) (raise (cadr signal))]
    [(and (pair? signal) (eq? (car signal) 'ok))
     ;; FLOW-F1 (#10062): the worker only produces this marker after the
     ;; watchdog won revocation — at that point this thread has already
     ;; returned the synthetic outcome, so consuming the marker here would
     ;; mean the arbitration protocol was violated. Fail loudly.
     (define outcome (cadr signal))
     (if (eq? outcome 'dispatch-revoked)
         (error 'handle-tool-calls-pending/outcome
                "dispatch revoked but consumed: watchdog did not synthesize results")
         outcome)]
    [else (error 'handle-tool-calls-pending/outcome "unreachable watchdog signal: ~s" signal)]))

;; Id of the last assistant message in a batch, or #f when none exists.
;; Shared by the worker assembly path and the watchdog timeout path so both
;; parent their synthesized answers identically.
(define (latest-assistant-message-id msgs)
  (define asst-msgs (filter (lambda (m) (eq? (message-role m) 'assistant)) msgs))
  (if (null? asst-msgs)
      #f
      (message-id (last asst-msgs))))

;; FLOW-F1-N1 (#10103): parse-error answers for malformed tool-call
;; arguments, shared by the normal assembly path and the watchdog timeout
;; path so both emit identical text/metadata per malformed tool_call_id.
(define (malformed-call-result-messages malformed-calls parent-msg-id)
  (for/list ([m (in-list malformed-calls)])
    (make-message
     (generate-id)
     parent-msg-id
     'tool
     'tool-result
     (list
      (make-tool-result-part
       (hash-ref m 'id)
       (format
        "Tool call '~a' rejected: arguments are not valid JSON (~a). Fix the arguments and retry."
        (hash-ref m 'name)
        (hash-ref m 'raw))
       #t))
     (now-seconds)
     (hasheq 'toolCallId (hash-ref m 'id) 'isError #t))))

;; D1 (#9351): synthetic error answers for a dispatch that never started.
;; Mirrors the malformed-call pattern above so providers never see orphaned
;; tool_calls on the next request.
(define (synthetic-dispatch-timeout-results tool-calls waited-ms)
  (for/list ([tc (in-list tool-calls)])
    (make-message
     (generate-id)
     #f
     'tool
     'tool-result
     (list
      (make-tool-result-part
       (or (tool-call-id tc) "unknown")
       (format (string-append
                "Tool dispatch timed out after ~ams without starting execution; "
                "the runtime dropped the call. Treat it as failed and re-issue it if still needed.")
               waited-ms)
       #t))
     (now-seconds)
     (hasheq 'toolCallId (or (tool-call-id tc) "unknown") 'isError #t))))

;; Backward-compatible API: preserve the historical list return value without
;; executing, persisting, or emitting anything a second time.
(define (handle-tool-calls-pending new-msgs
                                   ctx-with-steering
                                   ext-reg
                                   reg
                                   bus
                                   session-id
                                   log-path
                                   token
                                   config-raw
                                   #:permission-config [perm-cfg #f])
  (tool-batch-outcome-updated-context (handle-tool-calls-pending/outcome new-msgs
                                                                         ctx-with-steering
                                                                         ext-reg
                                                                         reg
                                                                         bus
                                                                         session-id
                                                                         log-path
                                                                         token
                                                                         config-raw
                                                                         #:permission-config
                                                                         perm-cfg)))
;; v0.31.5 W1: placeholder for pure function extraction

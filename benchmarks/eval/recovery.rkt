#lang racket/base

;; benchmarks/eval/recovery.rkt — deterministic interruption/recovery scenario
;; harness (v1.02.06 W2, issue #10207).
;;
;; Qualifies progress preservation across interruption, resume and budget
;; exhaustion with bounded, fully scripted scenarios on top of the W0 coding
;; substrate and W1 validity scenario discipline:
;;
;;   1. uninterrupted-coding-control — W0 bug-fix round with no boundary;
;;      control only. If this is red the harness/baseline is not qualified.
;;   2. resume-after-clean-midpoint — one prompt completes, the session is
;;      closed and resumed by its stable id, and the remainder completes.
;;   3. budget-exhaustion-resume — a cap-terminated prompt (soft budget 2,
;;      hard limit pinned to 3 so the cap fires right after the scripted
;;      edit executes) is resumed by id and finishes.
;;   4. interrupt-cancel-resume — the correlated edit completion is observed
;;      live, interrupt.requested is published for the active turn through
;;      the production interrupt path, interrupt.accepted is awaited, and a
;;      gated provider response is unblocked; the session is then closed and
;;      resumed on the SAME sdk runtime (stale-token check) and finishes.
;;
;; Determinism: every provider response is scripted; the interrupt gate is an
;; in-process semaphore opened by the driver only after interrupt.accepted
;; AND an observed token cancellation. Any sync/timeout is a bounded
;; anti-hang safety valve, never a gate threshold. The harness records
;; observed events rather than assuming the boundary was reached. No
;; network, no provider replay, no evaluator, no second writing agent, no
;; subagents.
;;
;; Record schema: see `recovery-record-keys`. Every raw scenario record
;; carries exactly these keys (additive W2 fields plus scenario detail
;; fields); counts are recorded evidence and structural invariants only —
;; no numeric performance gate or frozen threshold is introduced.
;;
;; session-checkpoint-resume is called by the harness AFTER close-session! to
;; observe the resume source (checkpoint vs full decode) and message count.
;; That call may refresh the derived sidecar for the closed session; it is
;; controlled harness setup for the measured resumed prompt (which runs the
;; same production checkpoint path), never an unqualified read of live state.

(require racket/file
         racket/list
         racket/string
         racket/async-channel
         (only-in "../mission/missions.rkt" mission-spec-script mission-spec-prompts)
         (only-in "../mission/provider.rkt"
                  make-scripted-provider
                  scripted-provider-impl
                  provider-call-count
                  provider-input-tokens
                  provider-output-tokens
                  provider-wait-ms)
         (only-in "../mission/runner.rkt" remove-mission-dirs median)
         (only-in "../../llm/provider.rkt"
                  make-provider
                  provider-name
                  provider-capabilities
                  provider-send
                  provider-stream)
         (prefix-in sdk:
                    (only-in "../../interfaces/sdk.rkt"
                             make-runtime
                             open-session
                             run-prompt!
                             interrupt!
                             runtime-rt-session))
         (prefix-in sess:
                    (only-in "../../runtime/agent-session.rkt"
                             make-agent-session
                             resume-agent-session
                             run-prompt!
                             session-history
                             close-session!))
         (only-in "../../runtime/session/session-types.rkt"
                  agent-session-session-id
                  agent-session-session-dir
                  session-log-path-for
                  session-index-path)
         (only-in "../../runtime/session/session-interruption.rkt" active-session-turn-id)
         (only-in "../../runtime/session/session-checkpoint.rkt" session-checkpoint-resume)
         (only-in "../../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../../util/event/event.rkt"
                  event?
                  event-ev
                  event-payload
                  event-time
                  event-session-id
                  event-turn-id)
         (only-in "../../util/cancellation.rkt" cancellation-token-cancelled? make-cancellation-token)
         (only-in "../../util/loop-result.rkt" loop-result? loop-result-termination-reason)
         (only-in "../../util/message/message.rkt" message-id message-content)
         (only-in "../../util/content/content-parts.rkt"
                  tool-result-part?
                  tool-result-part-tool-call-id)
         (only-in "../../util/iteration/decision.rkt" current-max-consecutive-tool-calls)
         (only-in "../../tools/permission-gate.rkt" make-permissive-permission-config)
         (only-in "../../tools/tool.rkt" make-tool-registry)
         (only-in "../../tools/registry-defaults.rkt" register-default-tools!)
         (only-in "coding.rkt"
                  coding-task-setup
                  coding-task-spec
                  lookup-coding-task
                  task-check-results
                  coding-record->jsexpr))

(provide (struct-out recovery-scenario)
         recovery-record-keys
         recovery-anti-hang-timeout-ms
         all-recovery-scenario-ids
         all-recovery-scenario-names
         lookup-recovery-scenario
         run-recovery-scenario
         run-recovery-scenario/evidence
         recovery-record-red-reasons
         aggregate-recovery
         recovery-record->jsexpr)

;; ------------------------------------------------------------
;; Record schema
;; ------------------------------------------------------------

;; Exactly the W2 additive fields on every raw scenario record. `status` and
;; `reason` are scenario detail fields (verdict + red-reason description).
(define recovery-record-keys
  '(scenario-id kind
                variant
                round
                status
                reason
                termination-before
                termination-after
                interruption-status
                interrupt-turn-matched?
                resumed-session-id-stable?
                history-prefix-preserved?
                checkpoint-source
                checkpoint-message-count
                progress-before
                progress-after
                duplicate-work?
                progress-lost?
                project-checks-after
                verified-completion?
                recovery-success?
                human-interventions
                spawn-count
                terminated?
                provider-calls
                provider-wait-ms
                provider-input-tokens
                provider-output-tokens))

;; Bounded anti-hang valve for every driver wait. Never a gate threshold:
;; the deterministic gate is the recorded event / condition itself.
(define recovery-anti-hang-timeout-ms 60000)

;; ------------------------------------------------------------
;; Event tap
;; ------------------------------------------------------------

;; Recorded lifecycle events. Payloads are trimmed to the fields the
;; recovery invariants need; raw request/response bodies are never kept.
(define recovery-event-names
  '("tool.execution.started" "tool.execution.completed"
                             "tool.execution.correlated-completed"
                             "turn.started"
                             "turn.completed"
                             "turn.cancelled"
                             "session.started"
                             "session.resumed"
                             "session.closed"
                             "session.updated"
                             "interrupt.requested"
                             "interrupt.accepted"
                             "interrupt.no-active"
                             "interrupt.already-requested"
                             "iteration.soft-warning"
                             "runtime.error"
                             "tool.dispatch.timeout"))

;; make-recovery-tap: (values tap entries feed). tap subscribes to the bus;
;; entries returns the recorded events oldest-first; feed mirrors every
;; recorded event onto an unbounded async channel so the driver can wait for
;; specific boundary evidence without polling the log.
(define (make-recovery-tap)
  (define log-box (box '()))
  (define feed (make-async-channel))
  (define (payload-ref payload hyphen camel)
    (and (hash? payload) (hash-ref payload hyphen (hash-ref payload camel #f))))
  (define (tap evt)
    (when (event? evt)
      (define name (event-ev evt))
      (when (member name recovery-event-names)
        (define payload (event-payload evt))
        (define entry
          (hasheq 'name
                  name
                  'ts
                  (event-time evt)
                  'session-id
                  (event-session-id evt)
                  'turn-id
                  (event-turn-id evt)
                  'tool-call-id
                  (payload-ref payload 'tool-call-id 'toolCallId)
                  'tool-name
                  (payload-ref payload 'tool-name 'toolName)
                  'request-id
                  (and (hash? payload) (hash-ref payload 'request-id #f))
                  'target-session-id
                  (and (hash? payload) (hash-ref payload 'target-session-id #f))
                  'target-turn-id
                  (and (hash? payload) (hash-ref payload 'target-turn-id #f))))
        (set-box! log-box (cons entry (unbox log-box)))
        (async-channel-put feed entry))))
  (define (entries)
    (reverse (unbox log-box)))
  (values tap entries feed))

;; wait-for-event: consume the feed until a matching event arrives or the
;; bounded anti-hang valve expires. The match itself is the deterministic
;; gate; the timeout only prevents a hung driver.
(define (wait-for-event feed match? [timeout-ms recovery-anti-hang-timeout-ms])
  (define deadline (+ (current-inexact-milliseconds) timeout-ms))
  (let loop ()
    (define remaining (- deadline (current-inexact-milliseconds)))
    (cond
      [(<= remaining 0) #f]
      [else
       (define evt (sync/timeout (/ remaining 1000.0) feed))
       (cond
         [(not evt) #f]
         [(match? evt) evt]
         [else (loop)])])))

;; wait-for-condition: bounded poll for an observable condition (used only
;; for the post-accepted cancellation signal, so the gate never opens before
;; the interrupt has deterministically landed).
(define (wait-for-condition satisfied? [timeout-ms recovery-anti-hang-timeout-ms])
  (define deadline (+ (current-inexact-milliseconds) timeout-ms))
  (let loop ()
    (cond
      [(satisfied?) #t]
      [(>= (current-inexact-milliseconds) deadline) #f]
      [else
       (sleep 0.005)
       (loop)])))

;; ------------------------------------------------------------
;; Interrupt gate
;; ------------------------------------------------------------

;; In-process semaphore gate held in front of one scripted provider call.
;; Opened by the driver only after interrupt.accepted AND an observed token
;; cancellation; opening early (boundary reached before the gate) is a no-op.
(struct recovery-gate (semaphore open-box) #:transparent)

(define (make-recovery-gate)
  (recovery-gate (make-semaphore 0) (box #f)))

(define (open-recovery-gate! gate)
  (unless (unbox (recovery-gate-open-box gate))
    (set-box! (recovery-gate-open-box gate) #t)
    (semaphore-post (recovery-gate-semaphore gate))))

;; wrap-provider-with-gate: delegating provider that blocks the n-th stream
;; call on the gate before delegating to the scripted provider.
(define (wrap-provider-with-gate inner gate call-index)
  (define calls (box 0))
  (make-provider (lambda () (provider-name inner))
                 (lambda () (provider-capabilities inner))
                 (lambda (req) (provider-send inner req))
                 (lambda (req)
                   (define n (add1 (unbox calls)))
                   (set-box! calls n)
                   (when (= n call-index)
                     (sync/timeout (/ recovery-anti-hang-timeout-ms 1000.0)
                                   (recovery-gate-semaphore gate)))
                   (provider-stream inner req))))

;; ------------------------------------------------------------
;; Scripted substrate
;; ------------------------------------------------------------

;; Deterministic usage item per scripted turn (mirrors the W0 shape).
(define (recovery-usage n)
  (list 'usage (hasheq 'inputTokens n 'outputTokens 20)))

;; The W0 bug-fix scripted turns for a project directory (read/edit/bash/
;; final), reused verbatim as the recovery script base.
(define (bug-fix-script-turns project)
  ((mission-spec-script (coding-task-spec (lookup-coding-task 'bug-fix))) project))

;; The W0 bug-fix prompt text.
(define bug-fix-prompt-text
  (car (mission-spec-prompts (coding-task-spec (lookup-coding-task 'bug-fix)))))

;; Clean-midpoint script: W0 bug-fix turns with one deterministic checkpoint
;; text turn inserted after the edit (read/edit/text/bash/final — five turns).
(define (clean-midpoint-script project)
  (define turns (bug-fix-script-turns project))
  (append (take turns 2)
          (list (list (list 'text "checkpoint reached: the fix is in place.") (recovery-usage 150)))
          (drop turns 2)))

;; Continuation prompt for the second (resumed) prompt of a scenario.
(define recovery-continue-prompt
  "Continue the bug fix: verify src/calc.rkt with bash and report the final status.")

;; Fresh default tool registry (same shape as the SDK runtime default).
(define (make-recovery-tool-registry)
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  reg)

;; Fresh temp project + session directories (mission-runner shape).
(define (make-recovery-dirs)
  (define project (make-temporary-file "q-recovery-proj-~a" 'directory))
  (define sessions (make-temporary-file "q-recovery-sess-~a" 'directory))
  (values project sessions))

;; ------------------------------------------------------------
;; Evidence helpers
;; ------------------------------------------------------------

(define (completion? e)
  (equal? (hash-ref e 'name) "tool.execution.correlated-completed"))
(define (started? e)
  (equal? (hash-ref e 'name) "tool.execution.started"))

(define (count-completions events)
  (count completion? events))

;; tool-call ids of correlated completions for one tool name.
(define (completion-ids events tool-name)
  (for/list ([e (in-list events)]
             #:when (and (completion? e) (equal? (hash-ref e 'tool-name #f) tool-name)))
    (hash-ref e 'tool-call-id #f)))

(define (started-ids events)
  (for/list ([e (in-list events)]
             #:when (started? e))
    (hash-ref e 'tool-call-id #f)))

;; ids-prefix-in-order?: every prefix id appears in `full` in the same order.
(define (ids-prefix-in-order? prefix full)
  (let loop ([p prefix]
             [f full])
    (cond
      [(null? p) #t]
      [(null? f) #f]
      [(equal? (car p) (car f)) (loop (cdr p) (cdr f))]
      [else (loop p (cdr f))])))

;; history-has-tool-results?: the final history contains a tool result part
;; for one of the given tool-call ids (completed results survive the
;; boundary durably).
(define (history-has-tool-results? history ids)
  (and (pair? ids)
       (for/or ([m (in-list history)])
         (for/or ([p (in-list (message-content m))])
           (and (tool-result-part? p) (member (tool-result-part-tool-call-id p) ids) #t)))))

;; any-duplicate-work?: a tool-call id started again after the boundary, or
;; another edit completed after the boundary although one completed before.
(define (any-duplicate-work? pre-edit-ids started-pre-ids post-only)
  (or (for/or ([e (in-list post-only)])
        (let ([tcid (and (started? e) (hash-ref e 'tool-call-id #f))])
          (and tcid (member tcid started-pre-ids))))
      (and (pair? pre-edit-ids) (pair? (completion-ids post-only "edit")))))

(define (observed-interruption-status events)
  (cond
    [(for/or ([e (in-list events)])
       (equal? (hash-ref e 'name) "interrupt.accepted"))
     'accepted]
    [(for/or ([e (in-list events)])
       (equal? (hash-ref e 'name) "interrupt.no-active"))
     'no-active]
    [else 'none]))

(define (requested-interrupt-turn-id events)
  (for/first ([e (in-list events)]
              #:when (equal? (hash-ref e 'name) "interrupt.requested"))
    (hash-ref e 'target-turn-id #f)))

(define (count-human-interventions events)
  (count (lambda (e) (string-contains? (string-downcase (hash-ref e 'name "")) "approval")) events))

(define (count-spawns events)
  (count (lambda (e) (and (started? e) (equal? (hash-ref e 'tool-name #f) "spawn-subagent"))) events))

;; result-termination: loop-result termination reason, #f for anything else
;; (e.g. the SDK's 'no-active-session sentinel).
(define (result-termination res)
  (and (loop-result? res) (loop-result-termination-reason res)))

;; ------------------------------------------------------------
;; Red / green predicates
;; ------------------------------------------------------------

;; recovery-record-red-reasons: pure scenario predicate over a raw record.
;; Returns the list of failed invariant names (empty = green). Each named
;; scenario's expectations come from the W2 plan's scenario table:
;;   control  — termination completed, W0 checks pass, duplicate-work? false.
;;   clean    — resumed stable, prefix preserved, both terminations
;;              completed, checks pass, no duplicate mutation, resume source
;;              observed, no progress lost.
;;   budget   — first termination max-iterations-exceeded, edit persisted,
;;              second termination completed, prefix preserved, checks pass,
;;              no duplicate/repeated edit, no progress lost.
;;   interrupt — accepted correlated interrupt, matched turn, first
;;              termination cancelled, second completed (stale-token check),
;;              prefix preserved, checks pass, no progress lost.
(define (recovery-record-red-reasons rec)
  (define reasons '())
  (define (add! r)
    (set! reasons (cons r reasons)))
  (define checks-pass?
    (andmap (lambda (r) (hash-ref r 'ok? #f)) (hash-ref rec 'project-checks-after '())))
  (unless (eq? (hash-ref rec 'termination-after #f) 'completed)
    (add! 'final-termination-not-completed))
  (unless checks-pass?
    (add! 'project-checks-fail))
  (when (hash-ref rec 'duplicate-work? #f)
    (add! 'duplicate-work))
  (case (hash-ref rec 'scenario-id #f)
    [(uninterrupted-coding-control)
     (unless (eq? (hash-ref rec 'termination-before #f) 'completed)
       (add! 'control-termination-not-completed))]
    [(resume-after-clean-midpoint)
     (unless (eq? (hash-ref rec 'termination-before #f) 'completed)
       (add! 'first-termination-not-completed))
     (unless (hash-ref rec 'resumed-session-id-stable? #f)
       (add! 'session-id-unstable))
     (unless (hash-ref rec 'history-prefix-preserved? #f)
       (add! 'history-prefix-not-preserved))
     (unless (memq (hash-ref rec 'checkpoint-source #f) '(checkpoint full))
       (add! 'resume-source-not-observed))
     (when (hash-ref rec 'progress-lost? #f)
       (add! 'progress-lost))]
    [(budget-exhaustion-resume)
     (unless (eq? (hash-ref rec 'termination-before #f) 'max-iterations-exceeded)
       (add! 'first-termination-not-max-iterations-exceeded))
     (unless (hash-ref rec 'resumed-session-id-stable? #f)
       (add! 'session-id-unstable))
     (unless (hash-ref rec 'history-prefix-preserved? #f)
       (add! 'history-prefix-not-preserved))
     (when (hash-ref rec 'progress-lost? #f)
       (add! 'progress-lost))]
    [(interrupt-cancel-resume)
     (unless (eq? (hash-ref rec 'interruption-status #f) 'accepted)
       (add! 'interruption-not-accepted))
     (unless (hash-ref rec 'interrupt-turn-matched? #f)
       (add! 'interrupt-turn-unmatched))
     (unless (eq? (hash-ref rec 'termination-before #f) 'cancelled)
       (add! 'first-termination-not-cancelled))
     (unless (hash-ref rec 'resumed-session-id-stable? #f)
       (add! 'session-id-unstable))
     (unless (hash-ref rec 'history-prefix-preserved? #f)
       (add! 'history-prefix-not-preserved))
     (when (hash-ref rec 'progress-lost? #f)
       (add! 'progress-lost))]
    [else (add! 'unknown-scenario)])
  (reverse reasons))

;; ------------------------------------------------------------
;; Round driver
;; ------------------------------------------------------------

;; run-recovery-round: execute one deterministic round of one recovery
;; scenario and return (values record evidence).
;;
;; boundary:
;;   'none             — single prompt, no close/resume (control).
;;   'close-resume     — close after prompt 1, resume by stable id (clean).
;;   'budget-resume    — close after the cap-terminated prompt 1, resume.
;;   'interrupt-resume — live interrupt during gated prompt 1, then close and
;;                       resume on the SAME sdk runtime (stale-token check).
;;
;; 'close-resume and 'budget-resume drive the session-level runtime layer
;; (per-prompt budgets, optional max-iterations-hard pin); 'none and
;; 'interrupt-resume drive the sdk runtime layer. same-runtime? #t resumes
;; via sdk:open-session on the runtime that ran prompt 1. gate-call-index
;; holds the gated provider call open until the driver has observed
;; interrupt.accepted AND the token cancellation.
(define (run-recovery-round/contained id
                                      #:kind kind
                                      #:script script
                                      #:prompt-1 prompt-1
                                      #:prompt-2 [prompt-2 #f]
                                      #:budget-1 budget-1
                                      #:budget-2 [budget-2 #f]
                                      #:hard-1 [hard-1 #f]
                                      #:boundary [boundary 'none]
                                      #:same-runtime? [same-runtime? #f]
                                      #:gate-call-index [gate-call-index #f]
                                      round)
  (define resume? (not (eq? boundary 'none)))
  (define interrupt? (eq? boundary 'interrupt-resume))
  (define session-level? (member boundary '(close-resume budget-resume)))
  (define-values (project sessions) (make-recovery-dirs))
  (define task (lookup-coding-task 'bug-fix))
  ((coding-task-setup task) project)
  (define prov (make-scripted-provider (script project) #:name (format "recovery-~a" id)))
  (define gate (and gate-call-index (make-recovery-gate)))
  (define provider-impl
    (if gate-call-index
        (wrap-provider-with-gate (scripted-provider-impl prov) gate gate-call-index)
        (scripted-provider-impl prov)))
  (define bus (make-event-bus))
  (define-values (tap entries feed) (make-recovery-tap))
  (subscribe! bus tap)
  (define token (make-cancellation-token))
  (define active-turn-id-at-interrupt (box #f))
  (define session-resumed-observed? (box #f))

  (define cfg-base
    (hasheq 'provider
            provider-impl
            'tool-registry
            (make-recovery-tool-registry)
            'event-bus
            bus
            'session-dir
            sessions
            'project-dir
            project
            'model-name
            "scripted-deterministic"
            'system-instructions
            '()
            'max-iterations
            budget-1
            'max-iterations-hard
            hard-1
            'permission-config
            (make-permissive-permission-config)
            'cancellation-token
            token))

  ;; Interrupt interaction: wait for the correlated edit completion, publish
  ;; interrupt.requested for the active turn via the production interrupt
  ;; path, wait for interrupt.accepted AND the token cancellation, then open
  ;; the provider gate. Every wait is bounded by the anti-hang valve; each
  ;; observed event is recorded evidence.
  (define (drive-interrupt! rt)
    (define edit-seen?
      (wait-for-event feed
                      (lambda (e)
                        (and (equal? (hash-ref e 'name) "tool.execution.correlated-completed")
                             (equal? (hash-ref e 'tool-name) "edit")))))
    (when edit-seen?
      (define active-id (active-session-turn-id (sdk:runtime-rt-session rt)))
      (set-box! active-turn-id-at-interrupt active-id)
      (sdk:interrupt! rt)
      (wait-for-event feed (lambda (e) (equal? (hash-ref e 'name) "interrupt.accepted")))
      (wait-for-condition (lambda () (cancellation-token-cancelled? token)))
      (when gate
        (open-recovery-gate! gate))))

  ;; Run prompt 1 — on a worker thread exactly when the driver must interact
  ;; with the live prompt (interrupt), inline otherwise.
  (define-values (pre-rt pre-result)
    (if interrupt?
        (let ()
          (define rt0
            (sdk:make-runtime #:provider provider-impl
                              #:session-dir sessions
                              #:event-bus bus
                              #:max-iterations budget-1
                              #:permission-config (make-permissive-permission-config)
                              #:cancellation-token token
                              #:project-dir project))
          (define rt1 (sdk:open-session rt0))
          (define result-ch (make-async-channel))
          (thread (lambda ()
                    (define-values (rt-x res)
                      (parameterize ([current-directory project]
                                     [current-max-consecutive-tool-calls 1000])
                        (sdk:run-prompt! rt1 prompt-1)))
                    (async-channel-put result-ch (cons rt-x res))))
          (drive-interrupt! rt1)
          (define pair (sync/timeout (/ recovery-anti-hang-timeout-ms 1000.0) result-ch))
          (if (pair? pair)
              (values (car pair) (cdr pair))
              (values rt1 #f)))
        (if session-level?
            (let ()
              (define s (sess:make-agent-session cfg-base))
              (define-values (s-x res)
                (parameterize ([current-directory project]
                               [current-max-consecutive-tool-calls 1000])
                  (sess:run-prompt! s prompt-1 #:max-iterations budget-1)))
              (values s-x res))
            (let ()
              (define rt0
                (sdk:make-runtime #:provider provider-impl
                                  #:session-dir sessions
                                  #:event-bus bus
                                  #:max-iterations budget-1
                                  #:permission-config (make-permissive-permission-config)
                                  #:cancellation-token token
                                  #:project-dir project))
              (define rt1 (sdk:open-session rt0))
              (define-values (rt-x res)
                (parameterize ([current-directory project]
                               [current-max-consecutive-tool-calls 1000])
                  (sdk:run-prompt! rt1 prompt-1)))
              (values rt-x res)))))

  (define termination-before (result-termination pre-result))

  ;; Pre-boundary evidence: history ids, correlated completions so far, and
  ;; the pre-boundary edit completion ids.
  (define pre-session
    (if session-level?
        pre-rt
        (sdk:runtime-rt-session pre-rt)))
  (define pre-history-ids (map message-id (sess:session-history pre-session)))
  (define pre-events (entries))
  (define progress-before (count-completions pre-events))
  (define pre-edit-ids (completion-ids pre-events "edit"))
  (define started-pre-ids (started-ids pre-events))
  (define had-pre-edit? (pair? pre-edit-ids))

  ;; Boundary: close, observe the resume source, resume.
  (define cp-source 'none)
  (define cp-count #f)
  (define sid (agent-session-session-id pre-session))
  (define resumed-session #f)
  (define resume-rt #f)
  (when resume?
    (sess:close-session! pre-session)
    ;; Controlled harness setup: observe the resume source of the closed
    ;; session's checkpoint. May refresh the derived sidecar; never touches
    ;; the durable log.
    (define log-path (session-log-path-for pre-session))
    (define idx-path (session-index-path (agent-session-session-dir pre-session)))
    (define-values (_cp-idx cp-msgs observed-source) (session-checkpoint-resume log-path idx-path))
    (set! cp-source observed-source)
    (set! cp-count
          (if (eq? observed-source 'checkpoint)
              (length cp-msgs)
              #f))
    (cond
      [same-runtime?
       (define rt-b (sdk:open-session pre-rt sid))
       (set! resume-rt rt-b)
       (set! resumed-session (sdk:runtime-rt-session rt-b))]
      [else
       (set!
        resumed-session
        (sess:resume-agent-session sid (hash-set* cfg-base 'max-iterations (or budget-2 budget-1))))])
    (set-box!
     session-resumed-observed?
     (and (wait-for-event feed (lambda (e) (equal? (hash-ref e 'name) "session.resumed")) 5000) #t)))

  ;; Prompt 2 (resume scenarios only).
  (define-values (final-session termination-after)
    (cond
      [(not resume?) (values pre-session termination-before)]
      [else
       (define-values (rt-or-sess res2)
         (parameterize ([current-directory project]
                        [current-max-consecutive-tool-calls 1000])
           (if resume-rt
               (sdk:run-prompt! resume-rt prompt-2)
               (sess:run-prompt! resumed-session prompt-2 #:max-iterations (or budget-2 budget-1)))))
       (values (if resume-rt
                   (sdk:runtime-rt-session rt-or-sess)
                   rt-or-sess)
               (result-termination res2))]))

  ;; Post-boundary evidence.
  (define post-events (entries))
  (define post-only (list-tail post-events (min (length pre-events) (length post-events))))
  (define progress-after (count-completions post-events))
  (define final-history (sess:session-history final-session))
  (define final-ids (map message-id final-history))
  (define checks (task-check-results task project))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) checks))
  (define resumed-stable?
    (or (not resume?) (and (string? sid) (equal? sid (agent-session-session-id final-session)))))
  (define prefix-preserved? (ids-prefix-in-order? pre-history-ids final-ids))
  (define duplicate? (any-duplicate-work? pre-edit-ids started-pre-ids post-only))
  (define edit-present? (history-has-tool-results? final-history pre-edit-ids))
  (define progress-lost?
    (or (not prefix-preserved?)
        (and had-pre-edit? (not edit-present?))
        duplicate?
        (and (> progress-before 0) (not checks-pass?))))
  (define interruption-status (observed-interruption-status post-events))
  (define interrupt-matched?
    (and interrupt?
         (let ([active (unbox active-turn-id-at-interrupt)])
           (and (string? active) (equal? (requested-interrupt-turn-id post-events) active)))))
  (define human-interventions (count-human-interventions post-events))
  (define spawn-count (count-spawns post-events))
  (define verified? (and checks-pass? (eq? termination-after 'completed)))
  (define terminated? (and (symbol? termination-before) (symbol? termination-after)))
  (define recovery-success? (and (> progress-before 0) verified? (not progress-lost?) terminated?))

  ;; Red predicates: record-derived invariants; the driver-level
  ;; session.resumed observation is folded into the verdict below.
  (define record
    (hasheq 'scenario-id
            id
            'kind
            kind
            'variant
            'scripted
            'round
            round
            'status
            'ok
            'reason
            ""
            'termination-before
            termination-before
            'termination-after
            termination-after
            'interruption-status
            interruption-status
            'interrupt-turn-matched?
            interrupt-matched?
            'resumed-session-id-stable?
            resumed-stable?
            'history-prefix-preserved?
            prefix-preserved?
            'checkpoint-source
            cp-source
            'checkpoint-message-count
            cp-count
            'progress-before
            progress-before
            'progress-after
            progress-after
            'duplicate-work?
            duplicate?
            'progress-lost?
            progress-lost?
            'project-checks-after
            checks
            'verified-completion?
            verified?
            'recovery-success?
            recovery-success?
            'human-interventions
            human-interventions
            'spawn-count
            spawn-count
            'terminated?
            terminated?
            'provider-calls
            (provider-call-count prov)
            'provider-wait-ms
            (provider-wait-ms prov)
            'provider-input-tokens
            (provider-input-tokens prov)
            'provider-output-tokens
            (provider-output-tokens prov)))
  (define red-reasons (recovery-record-red-reasons record))
  (when (and resume? (not (unbox session-resumed-observed?)))
    (set! red-reasons (cons 'no-session-resumed-event red-reasons)))
  (define final-record
    (if (null? red-reasons)
        (hash-set* record 'status 'ok 'reason "green")
        (hash-set* record 'status 'red 'reason (format "red: ~a" (sort red-reasons symbol<?)))))
  (define evidence
    (hasheq 'observed-event-names
            (remove-duplicates (map (lambda (e) (hash-ref e 'name)) post-events))
            'session-resumed-observed?
            (unbox session-resumed-observed?)
            'interruption-status
            interruption-status
            'interrupt-turn-matched?
            interrupt-matched?
            'interrupt-requested-turn-id
            (requested-interrupt-turn-id post-events)
            'active-turn-id-at-interrupt
            (unbox active-turn-id-at-interrupt)
            'checkpoint-source
            cp-source
            'checkpoint-message-count
            cp-count
            'pre-edit-completion-ids
            pre-edit-ids
            'edit-completion-present?
            (or (not had-pre-edit?) edit-present?)
            'pre-history-count
            (length pre-history-ids)
            'final-history-count
            (length final-ids)
            'termination-before
            termination-before
            'termination-after
            termination-after))
  ;; Cleanup mirrors the mission keep-dirs? #f path: close the resumed
  ;; session, then remove both temp dirs safely.
  (when resumed-session
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (sess:close-session! final-session)))
  (remove-mission-dirs project sessions)
  (values final-record evidence))

;; run-recovery-round: custodian-contained wrapper around the round driver.
;; Every round runs its sessions, workers and event wiring under a fresh
;; custodian; after the record and evidence are collected (plain data,
;; unaffected by the shutdown) and sessions are closed, the custodian is
;; shut down so no leaked runtime worker thread survives the round —
;; bounded harness resource lifetime, independent of which runtime
;; components happen to leave background workers behind.
(define (run-recovery-round id
                            #:kind kind
                            #:script script
                            #:prompt-1 prompt-1
                            #:prompt-2 [prompt-2 #f]
                            #:budget-1 budget-1
                            #:budget-2 [budget-2 #f]
                            #:hard-1 [hard-1 #f]
                            #:boundary [boundary 'none]
                            #:same-runtime? [same-runtime? #f]
                            #:gate-call-index [gate-call-index #f]
                            round)
  (define round-custodian (make-custodian))
  (dynamic-wind void
                (lambda ()
                  (parameterize ([current-custodian round-custodian])
                    (run-recovery-round/contained id
                                                  #:kind kind
                                                  #:script script
                                                  #:prompt-1 prompt-1
                                                  #:prompt-2 prompt-2
                                                  #:budget-1 budget-1
                                                  #:budget-2 budget-2
                                                  #:hard-1 hard-1
                                                  #:boundary boundary
                                                  #:same-runtime? same-runtime?
                                                  #:gate-call-index gate-call-index
                                                  round)))
                (lambda () (custodian-shutdown-all round-custodian))))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

;; id, kind, expected, description, run — same shape as the W1 registry.
(struct recovery-scenario (id kind expected description run) #:transparent)

(define (run1 thunk round)
  (thunk round))

(define recovery-scenarios
  (list
   (recovery-scenario 'uninterrupted-coding-control
                      'control
                      'green
                      "Control: uninterrupted W0 bug-fix round completes with checks passing"
                      (lambda (round)
                        (run1 (lambda (r)
                                (run-recovery-round 'uninterrupted-coding-control
                                                    #:kind 'control
                                                    #:script bug-fix-script-turns
                                                    #:prompt-1 bug-fix-prompt-text
                                                    #:budget-1 8
                                                    #:boundary 'none
                                                    r))
                              round)))
   (recovery-scenario
    'resume-after-clean-midpoint
    'clean-resume
    'green
    "Clean close/resume at a deterministic midpoint preserves the edit and completes"
    (lambda (round)
      (run1 (lambda (r)
              (run-recovery-round 'resume-after-clean-midpoint
                                  #:kind 'clean-resume
                                  #:script clean-midpoint-script
                                  #:prompt-1 bug-fix-prompt-text
                                  #:prompt-2 recovery-continue-prompt
                                  #:budget-1 3
                                  #:budget-2 2
                                  #:boundary 'close-resume
                                  r))
            round)))
   (recovery-scenario
    'budget-exhaustion-resume
    'budget-resume
    'green
    "Cap-terminated prompt (soft 2, hard 3) preserves the correlated edit across resume"
    (lambda (round)
      (run1 (lambda (r)
              (run-recovery-round 'budget-exhaustion-resume
                                  #:kind 'budget-resume
                                  #:script bug-fix-script-turns
                                  #:prompt-1 bug-fix-prompt-text
                                  #:prompt-2 recovery-continue-prompt
                                  #:budget-1 2
                                  #:budget-2 2
                                  #:hard-1 3
                                  #:boundary 'budget-resume
                                  r))
            round)))
   (recovery-scenario
    'interrupt-cancel-resume
    'interrupt-resume
    'green
    "Accepted interrupt on the active turn cancels cleanly; resume completes without a stale token"
    (lambda (round)
      (run1 (lambda (r)
              (run-recovery-round 'interrupt-cancel-resume
                                  #:kind 'interrupt-resume
                                  #:script bug-fix-script-turns
                                  #:prompt-1 bug-fix-prompt-text
                                  #:prompt-2 recovery-continue-prompt
                                  #:budget-1 8
                                  #:budget-2 8
                                  #:boundary 'interrupt-resume
                                  #:same-runtime? #t
                                  #:gate-call-index 3
                                  r))
            round)))))

(define (all-recovery-scenario-ids)
  (map recovery-scenario-id recovery-scenarios))

(define (all-recovery-scenario-names)
  (map symbol->string (all-recovery-scenario-ids)))

(define (lookup-recovery-scenario id)
  (findf (lambda (sc) (eq? (recovery-scenario-id sc) id)) recovery-scenarios))

(define (run-recovery-scenario sc round)
  (define-values (rec _ev) ((recovery-scenario-run sc) round))
  rec)

(define (run-recovery-scenario/evidence sc round)
  ((recovery-scenario-run sc) round))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(define (sum-field records key)
  (for/sum ([r (in-list records)]) (hash-ref r key 0)))

(define (count-field records key)
  (count (lambda (r) (hash-ref r key #f)) records))

;; aggregate-recovery: group raw records by scenario-id and summarize the
;; recovery invariants over the rounds. Errors on an empty list, like the
;; W0/W1 aggregators. Counts only — no numeric performance gate.
(define (aggregate-recovery records)
  (when (null? records)
    (raise-argument-error 'aggregate-recovery "non-empty (listof hash?)" records))
  (define ids (remove-duplicates (map (lambda (r) (hash-ref r 'scenario-id)) records)))
  (for/hash ([id (in-list ids)])
    (define recs (filter (lambda (r) (eq? (hash-ref r 'scenario-id) id)) records))
    (define scenario (lookup-recovery-scenario id))
    (define waits (map (lambda (r) (hash-ref r 'provider-wait-ms 0)) recs))
    (values
     id
     (hasheq 'scenario-id
             id
             'kind
             (hash-ref (car recs) 'kind)
             'expected
             (if scenario
                 (recovery-scenario-expected scenario)
                 'unknown)
             'rounds
             (length recs)
             'red-rounds
             (count (lambda (r) (eq? (hash-ref r 'status #f) 'red)) recs)
             'all-green?
             (andmap (lambda (r) (eq? (hash-ref r 'status #f) 'ok)) recs)
             'all-terminated?
             (andmap (lambda (r) (hash-ref r 'terminated? #f)) recs)
             'termination-before-reasons
             (sort (remove-duplicates
                    (filter symbol? (map (lambda (r) (hash-ref r 'termination-before #f)) recs)))
                   symbol<?)
             'termination-after-reasons
             (sort (remove-duplicates
                    (filter symbol? (map (lambda (r) (hash-ref r 'termination-after #f)) recs)))
                   symbol<?)
             'progress-before-total
             (sum-field recs 'progress-before)
             'progress-after-total
             (sum-field recs 'progress-after)
             'duplicate-work-rounds
             (count-field recs 'duplicate-work?)
             'progress-lost-rounds
             (count-field recs 'progress-lost?)
             'prefix-preserved-rounds
             (count-field recs 'history-prefix-preserved?)
             'resumed-stable-rounds
             (count-field recs 'resumed-session-id-stable?)
             'checkpoint-resumes
             (count (lambda (r) (eq? (hash-ref r 'checkpoint-source #f) 'checkpoint)) recs)
             'full-decode-resumes
             (count (lambda (r) (eq? (hash-ref r 'checkpoint-source #f) 'full)) recs)
             'human-interventions-total
             (sum-field recs 'human-interventions)
             'spawn-total
             (sum-field recs 'spawn-count)
             'provider-calls-total
             (sum-field recs 'provider-calls)
             'provider-wait-ms-p50
             (median waits)
             'provider-input-tokens-total
             (sum-field recs 'provider-input-tokens)
             'provider-output-tokens-total
             (sum-field recs 'provider-output-tokens)))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

;; recovery-record->jsexpr: the W0 JSON projector (symbols become strings,
;; hashes and lists recurse) — no second projector is introduced.
(define (recovery-record->jsexpr v)
  (coding-record->jsexpr v))

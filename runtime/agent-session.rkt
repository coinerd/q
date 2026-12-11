#lang racket/base
;;
;; COMPOSITION ROOT: This module wires together dependencies from
;; lower layers. It should not be imported by other production modules.
;;

;; runtime/agent-session.rkt — session lifecycle orchestration (façade)
;; STABILITY: evolving
;;
;; Central runtime layer that ties together session store, core loop,
;; provider, tool registry, and event bus into a coherent agent session.
;; v0.22.9: Refactored into façade. Core prompt execution pipeline
;; extracted to session-lifecycle.rkt. This module retains session
;; creation/resume/fork/close and re-exports all public symbols.
;;
;; Provides:
;;   make-agent-session     — create new session (generate ID, init log)
;;   resume-agent-session   — resume existing session (load log + index)
;;   fork-session           — fork session at a given point
;;   run-prompt!            — run a user prompt through the full agent loop
;;   session-id             — get the session ID
;;   session-history        — get full message history (replayed from log)
;;   session-active?        — check if session is active (not closed)
;;   close-session!         — close/deactivate a session
;;   agent-session?         — predicate

(require "../util/worker-tool-policy.rkt"
         racket/contract
         racket/string
         racket/file
         racket/list
         racket/path
         racket/dict
         (only-in "../util/error/errors.rkt" raise-session-error)
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../util/message/message.rkt" message-id message-kind message?)
         "../agent/queue.rkt"
         "../util/event/event-bus.rkt"
         (only-in "../util/hook-types.rkt" hook-result-action hook-result-payload)
         "session/session-store.rkt"
         ;; W1 (#10218): fork carries the parent's durable task ledger.
         (only-in "task-memory/task-ledger-store.rkt" task-ledger-path-for)
         "../runtime/session-index.rkt"
         (only-in "session/session-checkpoint.rkt" write-session-checkpoint!)
         (only-in "../util/event/event-types.rkt" injection-event-topic)
         "compaction/compactor.rkt"
         (only-in "../util/extension/extensions.rkt" extension-name)
         (only-in "layer-adapters.rkt"
                  list-extensions
                  ;; W2: per-session trusted scratch allocation
                  allocate-session-scratch-root!
                  bind-session-scratch-root!
                  release-session-scratch-root!
                  take-adopted-session-scratch-root!)
         ;; TR BOUNDARY: event-payloads.rkt is #lang typed/racket.
         (only-in "../util/event/event-payloads.rkt"
                  session-start-payload
                  session-end-payload
                  session-switch-payload)
         "../util/ids.rkt"
         (only-in "runtime-helpers.rkt" emit-session-event! maybe-dispatch-hooks)
         (only-in "../agent/event-emitter.rkt" emit-typed-event!)
         (only-in "../agent/blackboard.rkt" current-blackboard)
         (only-in "../agent/blackboard-subscriber.rkt"
                  claim-blackboard-subscription!
                  session-owns-blackboard-subscription?
                  start-blackboard-subscriber!
                  stop-blackboard-session-subscription!
                  stop-blackboard-subscription!)
         (only-in "../agent/event-structs/session-events.rkt"
                  session-start-event
                  session-resumed-event
                  session-shutdown-event)
         "session/session-types.rkt"
         (only-in "session/session-repository.rkt"
                  make-session-repository
                  repository-backend-supported?
                  close-session-repository!)
         (only-in "session/lifecycle-state.rkt" make-lifecycle-state lifecycle-state? lifecycle-state)
         (only-in "session/session-events.rkt"
                  wire-session-event-handlers!
                  teardown-session-event-handlers!
                  seed-mid-session-dedup!)
         (only-in "../llm/token-budget.rkt" estimate-context-tokens)
         (only-in "session/session-controls.rkt"
                  set-model!
                  cycle-model!
                  thinking-levels
                  thinking-level?
                  thinking-level->budget
                  set-thinking-level!
                  request-shutdown!
                  force-shutdown!
                  shutdown-requested?
                  force-shutdown-requested?
                  reset-shutdown-flags!)
         ;; v0.22.9: extracted from this module
         (only-in "session/session-lifecycle.rkt" run-prompt! ensure-persisted! buffer-or-append!)
         (only-in "compaction/session-compaction.rkt" maybe-compact-context)
         (only-in "session/session-config.rkt"
                  session-config?
                  hash->session-config
                  current-task-state-aware-rollout-rate
                  current-context-assembly-profile
                  config-provider
                  config-tool-registry
                  config-event-bus
                  config-extension-registry
                  config-model-name
                  config-system-instructions
                  config-thinking-level
                  config-session-dir
                  config-settings
                  config-memory-enabled?)
         (only-in "provider/model-registry.rkt" model-registry?)
         ;; LF2 (GAP-10): conclusion-to-memory bridge
         (only-in "memory/conclusion-bridge.rkt" persist-high-value-conclusions!)
         (only-in "memory/service.rkt" current-memory-backend)
         ;; F8: browser service lifecycle (extracted to browser-integration.rkt, v0.98.16 W1)
         (only-in "browser-integration.rkt"
                  try-make-playwright-adapter
                  make-mock-browser-adapter
                  configure-session-browser!)
         (only-in "../browser/service.rkt" current-browser-service)
         (only-in "../runtime/memory/service.rkt" initialize-memory-backend!)
         ;; v0.99.18 W4 (F-HS-07): Clear hot-swap state on session teardown
         (only-in "../agent/registry.rkt" set-session-active! set-hot-swap-enabled!)
         ;; v0.99.20 W3 (§3.4): Stop watcher on session teardown
         (only-in "../agent/registry-watcher.rkt" stop-registry-watcher!)
         "session/session-path.rkt")
(require "session/session-mutation.rkt")
(require (only-in "../util/cancellation.rkt" cancel-token!))

;; RKT-F2-R1 (#10123): runtimes own their blackboard registrations. The CLI
;; registration is claimed by the default session; every other session adds a
;; distinct registration. All session creation paths call this helper.
(define (attach-session-blackboard! sess)
  (define bb (current-blackboard))
  (define bus (agent-session-event-bus sess))
  (define sid (agent-session-session-id sess))
  (when (and bb bus)
    (cond
      [(session-owns-blackboard-subscription? sid) (void)]
      [(claim-blackboard-subscription! bb sid) (void)]
      [else (void (start-blackboard-subscriber! bus bb #:owner sid #:reset? #f))])))

(provide agent-session?
         ;; v0.32.8: Convenience accessors (stable API)
         session-provider
         session-tool-registry
         session-event-bus
         session-extension-registry
         agent-session-session-dir
         agent-session-start-time
         agent-session-queue
         agent-session-index
         agent-session-extension-registry
         agent-session-model-name
         agent-session-system-instructions
         agent-session-compacting?
         agent-session-last-compaction-time
         agent-session-persisted?
         agent-session-pending-entries
         agent-session-prompt-running?
         buffer-or-append!
         (contract-out ;; NOTE (W-01): This is the ONLY entry point that accepts raw hashes for backward compat.
          [make-agent-session (-> (or/c hash? session-config?) agent-session?)]
          [resume-agent-session (-> string? (or/c session-config? hash?) agent-session?)]
          [fork-session (->* (agent-session?) ((or/c string? #f)) agent-session?)]
          [run-prompt!
           (->* (agent-session? (or/c string? message?))
                (#:max-iterations (or/c exact-nonnegative-integer? #f)
                                  #:ensure-persisted! (or/c procedure? #f)
                                  #:buffer-or-append! (or/c procedure? #f))
                any)]
          [session-id (-> agent-session? string?)]
          [session-history (-> agent-session? (listof message?))]
          [session-active? (-> agent-session? boolean?)]
          [close-session! (->* (agent-session?) (#:timeout-ms exact-positive-integer?) void?)])
         ;; v0.42.2: Session control contracts (B5-01)
         ;; Session controls
         (contract-out [set-model! (-> agent-session? string? void?)]
                       [cycle-model! (-> agent-session? model-registry? (or/c string? #f))]
                       [set-thinking-level! (-> agent-session? thinking-level? void?)]
                       [request-shutdown! (-> agent-session? void?)]
                       [force-shutdown! (-> agent-session? void?)]
                       [reset-shutdown-flags! (-> agent-session? void?)]
                       [shutdown-requested? (-> agent-session? boolean?)]
                       [force-shutdown-requested? (-> agent-session? boolean?)]
                       [ensure-persisted! (-> agent-session? void?)])
         ;; Pure helpers (W1 #4191)
         slice-entries-up-to
         make-session-struct
         maybe-compact-context
         ;; Thinking level control (#1153)
         thinking-levels
         thinking-level?
         thinking-level->budget
         agent-session-thinking-level
         ;; Graceful shutdown (#1158)
         agent-session-shutdown-requested?
         agent-session-force-shutdown?
         session-rollout-enabled?
         open-or-resume-session)

;; ============================================================
;; ARCH-05: struct definition moved to session-types.rkt
;; ============================================================

;; ============================================================
;; Helpers
;; ============================================================

;; ============================================================
;; Pure helpers (extracted for testability)
;; ============================================================

;; slice-entries-up-to : (listof message?) (or/c string? #f) -> (listof message?)
;; Pure: returns entries truncated up to and including parent-entry-id.
;; If parent-entry-id is #f or not found, returns all entries.
(define (slice-entries-up-to entries parent-entry-id)
  (if parent-entry-id
      (let ([id-exists? (for/or ([e (in-list entries)])
                          (equal? (message-id e) parent-entry-id))])
        (cond
          [(not id-exists?) entries]
          [else
           (let loop ([remaining entries]
                      [acc '()])
             (cond
               [(null? remaining) (reverse acc)]
               [(equal? (message-id (car remaining)) parent-entry-id)
                (reverse (cons (car remaining) acc))]
               [else (loop (cdr remaining) (cons (car remaining) acc))]))]))
      entries))

;; make-session-struct : keyword-based pure constructor wrapping agent-session.
;; All fields are keyword args with sensible defaults.

;; open-session-repository* : path-string -> (or/c session-repository? #f)
;; W3 cutover: open the no-follow root capability for a session store root.
;; Ensures the root dir exists, then opens it as the held descriptor. Any failure
;; (unsupported backend, permission, or a swapped-root symlink) falls back to #f
;; so the session uses the legacy path-based persistence — never escapes.
(define (open-session-repository* base-dir)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (make-directory* base-dir)
    (and (repository-backend-supported?) (make-session-repository base-dir))))

(define (make-session-struct #:id id
                             #:dir dir
                             #:provider [provider #f]
                             #:tool-registry [tool-registry #f]
                             #:event-bus [event-bus #f]
                             #:extension-registry [extension-registry #f]
                             #:model-name [model-name #f]
                             #:system-instructions [system-instructions '()]
                             #:index [index #f]
                             #:queue [queue #f]
                             #:config [config #f]
                             #:active? [active? #t]
                             #:start-time [start-time (now-seconds)]
                             #:pending-entries [pending-entries '()]
                             #:thinking-level [thinking-level #f]
                             #:lifecycle [lifecycle (make-lifecycle-state)]
                             #:repository [repository #f])
  (agent-session id
                 dir
                 provider
                 tool-registry
                 event-bus
                 extension-registry
                 model-name
                 system-instructions
                 index
                 queue
                 config
                 active?
                 start-time
                 pending-entries
                 thinking-level
                 lifecycle
                 repository))

;; session-rollout-enabled? : string? -> boolean?
;; Deterministic A/B assignment using session-id hash modulo 100.
(define (session-rollout-enabled? sid)
  (define rate (current-task-state-aware-rollout-rate))
  (define profile (current-context-assembly-profile))
  ;; v0.78.4 G4: If an explicit profile is set (not 'off), always allow
  (or (not (eq? profile 'off))
      (and (> rate 0.0)
           (< (modulo (equal-hash-code sid) 100) (inexact->exact (round (* rate 100)))))))

(define (resolve-agent-session-path who base-dir session-id [artifact #f])
  (with-handlers ([exn:fail? (lambda (e)
                               (raise-session-error
                                (format "~a: unsafe session identifier: ~a" who (exn-message e))
                                session-id
                                (hasheq 'session-root base-dir)))])
    (resolve-session-path base-dir session-id artifact)))

;; ============================================================
;; W2: per-session trusted scratch allocation
;; ============================================================
;;
;; The session owner (this module) allocates exactly ONE trusted scratch root
;; per agent session, keyed by the real session id, BEFORE the session can run
;; any tool. Consequences that matter:
;;   - two sessions in the same q process own two distinct roots; neither is
;;     reachable from the other (tools/scratch.rkt registry);
;;   - there is no process-wide root and no base-directory fallback, so a
;;     session that has no allocation has no scratch at all (fail closed);
;;   - an allocation failure (symlinked container/session directory, or a mode
;;     that cannot be enforced) aborts session creation: a scratch boundary
;;     that cannot be enforced is never silently downgraded.
;;   - a root that a trusted producer allocated and advertised BEFORE the
;;     session existed (the /go executor prompt) is adopted explicitly for
;;     exactly one session creation and bound to this session id.
(define (allocate-scratch-root-for-session! sid)
  (define adopted (take-adopted-session-scratch-root!))
  (if adopted
      (bind-session-scratch-root! sid adopted)
      (allocate-session-scratch-root! sid)))

;; ============================================================
;; make-agent-session
;; ============================================================

(define (make-agent-session config)
  ;; v0.30.4: Convert hash to session-config for typed access
  (define cfg
    (if (session-config? config)
        config
        (hash->session-config config)))
  (define sid (generate-id))
  (define base-dir (config-session-dir cfg))
  ;; W2: one trusted scratch root for THIS session, before any tool can run.
  (allocate-scratch-root-for-session! sid)
  (define dir (resolve-agent-session-path 'make-agent-session base-dir sid))

  ;; M4 W0: Rollout gate — deterministically assign task-state-aware? based on session-id hash
  (define task-state-aware? (session-rollout-enabled? sid))
  (define cfg-with-rollout
    (capture-worker-tool-policy (dict-set cfg 'task-state-aware? task-state-aware?)))

  (define session-created-at (now-seconds))

  (define repo (open-session-repository* base-dir))

  (define sess
    (make-session-struct #:id sid
                         #:dir dir
                         #:repository repo
                         #:provider (config-provider cfg-with-rollout)
                         #:tool-registry (config-tool-registry cfg-with-rollout)
                         #:event-bus (config-event-bus cfg-with-rollout)
                         #:extension-registry (config-extension-registry cfg-with-rollout)
                         #:model-name (config-model-name cfg-with-rollout)
                         #:system-instructions (config-system-instructions cfg-with-rollout)
                         #:queue (make-queue)
                         #:config cfg-with-rollout
                         #:start-time session-created-at
                         #:thinking-level (config-thinking-level cfg-with-rollout)))

  (attach-session-blackboard! sess)

  ;; Emit session.started
  (emit-typed-event! (agent-session-event-bus sess)
                     (session-start-event "session.started" (current-inexact-milliseconds) sid #f #f))

  ;; Eagerly persist session directory and version header
  (ensure-persisted! sess)

  ;; Dispatch 'session-start hook
  (define-values (_start-payload _session-start-res)
    (maybe-dispatch-hooks (config-extension-registry cfg)
                          'session-start
                          (session-start-payload sid config 'new)))

  ;; Subscribe to fork.requested and compact.requested events from TUI/CLI
  (wire-session-event-handlers! sess fork-session)

  ;; #668: Emit resources.discover event
  (let ([ext-reg (config-extension-registry cfg)])
    (emit-session-event! (agent-session-event-bus sess)
                         sid
                         "resources.discover"
                         (hasheq 'session-id
                                 sid
                                 'extensions
                                 (if ext-reg
                                     (map extension-name (list-extensions ext-reg))
                                     '()))))

  ;; F8: Browser service initialization (feature-flagged)
  ;; Extracted to browser-integration.rkt (v0.98.16 W1)
  (configure-session-browser! (config-settings cfg-with-rollout) (agent-session-event-bus sess))

  ;; v0.95.15 W2: Initialize memory backend from session config
  (when (config-memory-enabled? cfg-with-rollout)
    (initialize-memory-backend! cfg-with-rollout))

  sess)

;; ============================================================
;; resume-agent-session
;; ============================================================

(define (resume-agent-session session-id config)
  ;; v0.30.4: Convert hash to session-config
  (define cfg
    (if (session-config? config)
        config
        (hash->session-config config)))
  (define base-dir (config-session-dir cfg))
  ;; W2: a resumed session is a NEW agent session (new id, new process): it
  ;; gets its own trusted scratch root, never a stale or global one.
  (allocate-scratch-root-for-session! session-id)
  ;; Resolve the complete session and artifact paths before any existence probe,
  ;; version-header rewrite, index write, hook, or event.
  (define dir (resolve-agent-session-path 'resume-agent-session base-dir session-id))
  (define log-path
    (resolve-agent-session-path 'resume-agent-session base-dir session-id "session.jsonl"))
  (define idx-path
    (resolve-agent-session-path 'resume-agent-session base-dir session-id "session.index"))

  (unless (directory-exists? dir)
    (raise-session-error (format "resume-agent-session: session directory not found: ~a" dir)
                         session-id
                         (hasheq 'path dir)))

  (when (file-exists? log-path)
    (ensure-session-version-header! log-path))

  (define idx
    (if (file-exists? log-path)
        (build-index! log-path idx-path)
        #f))

  ;; W3 cutover: the resumed session re-opens the no-follow root capability.
  (define repo (open-session-repository* base-dir))

  ;; Dispatch 'session-before-switch hook
  (define switch-payload (session-switch-payload session-id 'resume))
  (define-values (_amended-switch switch-res)
    (maybe-dispatch-hooks (config-extension-registry cfg) 'session-before-switch switch-payload))
  (when (and switch-res (eq? (hook-result-action switch-res) 'block))
    (raise-session-error 'resume-agent-session "session resume blocked by extension" session-id))

  (define sess
    (make-session-struct #:id session-id
                         #:dir dir
                         #:repository repo
                         #:provider (config-provider cfg)
                         #:tool-registry (config-tool-registry cfg)
                         #:event-bus (config-event-bus cfg)
                         #:extension-registry (config-extension-registry cfg)
                         #:model-name (config-model-name cfg)
                         #:system-instructions (config-system-instructions cfg)
                         #:index idx
                         #:queue (make-queue)
                         #:config cfg
                         #:thinking-level (config-thinking-level cfg)
                         #:lifecycle (lifecycle-state #f #f #t #f #f #f #f '() '() #f #f #f #f #f)))

  (attach-session-blackboard! sess)

  ;; v0.75.6: Load persisted task state and conclusions
  (when (file-exists? log-path)
    (guarded-set-task-fsm-state! sess (load-latest-task-state log-path))
    (define conclusions (load-conclusions log-path))
    (unless (null? conclusions)
      (guarded-set-task-conclusions! sess conclusions)))

  (emit-typed-event!
   (agent-session-event-bus sess)
   (session-resumed-event "session.resumed" (current-inexact-milliseconds) session-id #f session-id))

  (define resume-start-payload (session-start-payload session-id config 'resume))
  (maybe-dispatch-hooks (config-extension-registry cfg) 'session-start resume-start-payload)

  (wire-session-event-handlers! sess fork-session)

  ;; v0.95.15 W2: Initialize memory backend from session config
  (when (config-memory-enabled? cfg)
    (initialize-memory-backend! cfg))

  sess)

;; ============================================================
;; open-or-resume-session — F-11 canonical resolver
;; ============================================================

;; open-or-resume-session : (or/c hash? session-config?) -> agent-session?
;; If config has 'session-id, resume that exact durable session.
;; Otherwise, create a new session. Ensures --session <id> from
;; any CLI mode (print, single-shot, json, rpc, interactive, tui)
;; resumes the durable session instead of creating a silent sibling.
(define (open-or-resume-session config)
  (define maybe-sid
    (if (session-config? config)
        (dict-ref config 'session-id #f)
        (hash-ref config 'session-id #f)))
  (if maybe-sid
      (resume-agent-session maybe-sid config)
      (make-agent-session config)))

;; ============================================================
;; fork-session
;; ============================================================

(define (fork-session sess [parent-entry-id #f])
  (unless (session-active? sess)
    (raise-session-error (format "fork-session: session ~a is closed" (agent-session-session-id sess))
                         (agent-session-session-id sess)))
  (let* ([ext-reg (agent-session-extension-registry sess)]
         [fork-payload (hasheq 'session-id
                               (agent-session-session-id sess)
                               'parent-entry-id
                               parent-entry-id
                               'reason
                               "user-fork")])
    (maybe-dispatch-hooks ext-reg 'session-before-fork fork-payload)
    (fork-session-internal sess parent-entry-id)))

(define (fork-session-internal sess parent-entry-id)
  (define new-id (generate-id))
  ;; W2: a fork is a distinct agent session and gets its own scratch root.
  (allocate-scratch-root-for-session! new-id)
  (define base-dir (path-only (simple-form-path (agent-session-session-dir sess))))
  (define current-id (agent-session-session-id sess))
  (define log-path (resolve-agent-session-path 'fork-session base-dir current-id "session.jsonl"))
  (define new-dir (resolve-agent-session-path 'fork-session base-dir new-id))
  (define new-log-path (resolve-agent-session-path 'fork-session base-dir new-id "session.jsonl"))
  (define new-idx-path (resolve-agent-session-path 'fork-session base-dir new-id "session.index"))

  ;; Load and slice the complete source before creating any destination artifact.
  (define entries
    (if (file-exists? log-path)
        (load-session-log log-path)
        '()))
  (define entries-to-copy (slice-entries-up-to entries parent-entry-id))

  (make-directory* new-dir)
  (append-entries! new-log-path entries-to-copy)
  ;; W1 (#10218): carry the parent's append-only task ledger into the fork
  ;; before any fork-side outcome append. Event identity, correlation ids and
  ;; branch provenance are copied verbatim — fork never merges or rewrites
  ;; parent history. Feature-off sessions have no ledger file to copy.
  (define parent-ledger (task-ledger-path-for (path-only log-path)))
  (define new-ledger (task-ledger-path-for new-dir))
  (when (file-exists? parent-ledger)
    (call-with-output-file new-ledger
                           (lambda (out) (display (file->string parent-ledger) out))
                           #:exists 'replace))
  (define new-idx
    (if (null? entries-to-copy)
        #f
        (build-index! new-log-path new-idx-path)))

  ;; W3 cutover: the forked session re-opens the no-follow root capability.
  (define new-repo (open-session-repository* base-dir))

  (define new-sess
    (make-session-struct #:id new-id
                         #:dir new-dir
                         #:repository new-repo
                         #:provider (agent-session-provider sess)
                         #:tool-registry (agent-session-tool-registry sess)
                         #:event-bus (agent-session-event-bus sess)
                         #:extension-registry (agent-session-extension-registry sess)
                         #:model-name (agent-session-model-name sess)
                         #:system-instructions (agent-session-system-instructions sess)
                         #:index new-idx
                         #:queue (make-queue)
                         #:config (agent-session-config sess)
                         #:thinking-level (agent-session-thinking-level sess)
                         #:lifecycle (lifecycle-state #f #f #t #f #f #f #f '() '() #f #f #f #f #f)))

  (attach-session-blackboard! new-sess)

  (emit-session-event!
   (agent-session-event-bus sess)
   current-id
   "session.forked"
   (hasheq 'newSessionId new-id 'parentSessionId current-id 'forkPoint (or parent-entry-id "latest")))

  ;; RKT-F1 (#10072): the fork inherits the parent's mid-session dedup set —
  ;; the forked session carries the parent's conclusions and must not
  ;; re-persist what the parent already persisted.
  (seed-mid-session-dedup! sess new-sess)

  (when (agent-session-extension-registry sess)
    (maybe-dispatch-hooks (agent-session-extension-registry sess)
                          'session-start
                          (hasheq 'session-id new-id 'reason 'fork 'parent-session-id current-id)))

  new-sess)

;; ============================================================
;; Accessors
;; ============================================================

(define (session-id sess)
  (agent-session-session-id sess))

(define (session-history sess)
  (define log-path (session-log-path-for sess))
  (if (file-exists? log-path)
      (filter (lambda (m) (not (eq? (message-kind m) 'session-info))) (load-session-log log-path))
      '()))

(define (session-active? sess)
  (agent-session-active? sess))

(define default-close-ownership-timeout-ms 30000)

(define (close-session! sess #:timeout-ms [timeout-ms default-close-ownership-timeout-ms])
  (define sid (agent-session-session-id sess))
  ;; FLOW-F3 (#10069): closure request, pending cleanup and completed closure
  ;; are semantically distinct. The request below feeds the exactly-once
  ;; cleanup claim (claim-close-cleanup!) — the historical guard warned but
  ;; still fell through, so a concurrent or repeated close re-ran the
  ;; destructive steps. The marking is race-tolerant: the claim under the
  ;; session-operation-lock is the atomic gate, so a lost interleave here
  ;; only duplicates an idempotent 'request. (No nested lock acquisition —
  ;; the session-operation-lock is not reentrant.)
  (define request
    (cond
      [(eq? (session-close-state-ref sess) 'done) 'already-done]
      [(agent-session-closed? sess) 'already-requested]
      [else
       (guarded-set-closed! sess #t)
       (session-close-state-set! sess 'request)
       'requested]))
  (cond
    [(memq request '(already-done already-requested))
     (log-warning "session-lifecycle: close-session! called on already-closed session ~a" sid)
     (void)]
    [else
     ;; ── W0-F3: coordinate with prompt/compaction ownership ──
     ;; A close must not deactivate the session or close its repository while
     ;; a prompt is still writing (session.updated after session.closed).
     ;; Request graceful shutdown, cancel the active provider stream, then
     ;; wait (bounded) for ownership release by the writer's dynamic-wind.
     (when (or (agent-session-prompt-running? sess) (agent-session-compacting? sess))
       (guarded-set-shutdown-requested! sess #t)
       (define token (dict-ref (agent-session-config sess) 'cancellation-token #f))
       (when token
         (cancel-token! token))
       ;; Same-thread close (e.g. an extension hook inside the prompt) must
       ;; not wait for itself: defer destructive cleanup to the writer's
       ;; unwind — cleanup runs at ownership release, never mid-prompt.
       (define owner-thread (prompt-owner-thread sess))
       (cond
         [(and owner-thread (eq? owner-thread (current-thread)))
          ;; The caller owns the session, so this defers; 'inline is
          ;; unreachable here by construction but handled for safety.
          (when (eq? (mark-close-pending! sess) 'inline)
            (run-destructive-close-cleanup! sess))]
         [else
          (define deadline (+ (current-inexact-milliseconds) timeout-ms))
          (let wait-for-ownership ()
            (cond
              [(and (not (agent-session-prompt-running? sess)) (not (agent-session-compacting? sess)))
               (void)]
              [(>= (current-inexact-milliseconds) deadline)
               ;; Ownership timeout: do NOT destroy resources the writer
               ;; still owns — defer destructive cleanup to ownership
               ;; release. mark-close-pending! is atomic with the ownership
               ;; observation: if the writer released while this closer was
               ;; timing out, it claims request->done inline ('inline) so
               ;; the close completes here instead of being orphaned with a
               ;; pending state no future release would consume.
               (log-warning
                "session-lifecycle: close ~a deferred (timeout ~a ms waiting for prompt/compaction ownership)"
                sid
                timeout-ms)
               (when (eq? (mark-close-pending! sess) 'inline)
                 (run-destructive-close-cleanup! sess))]
              [else
               (sleep 0.01)
               (wait-for-ownership)]))]))
     ;; ── Cleanup ──
     ;; Completed inline when no ownership was outstanding or the writer
     ;; released within the bounded wait; pending closes complete at
     ;; ownership release (finish-deferred-close-at-release!).
     (when (claim-close-cleanup! sess)
       (run-destructive-close-cleanup! sess))]))

(define (run-destructive-close-cleanup! sess)
  (define sid (agent-session-session-id sess))

  ;; ── Cleanup steps ──
  ;; Each step is wrapped to prevent one failure from suppressing subsequent
  ;; steps. Logging provides session and operation context for diagnosis.

  ;; Step 1: Browser service cleanup (F8)
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (log-warning
                      "session-lifecycle: cleanup step 1 (browser-service) failed for ~a: ~a"
                      sid
                      (exn-message e)))])
    (when (current-browser-service)
      (current-browser-service #f)))

  ;; Step 2: Session persistence + event emission (only for active sessions)
  (when (session-active? sess)
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning
                                  "session-lifecycle: cleanup step 2a (persist) failed for ~a: ~a"
                                  sid
                                  (exn-message e)))])
      (ensure-persisted! sess))
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning
                                  "session-lifecycle: cleanup step 2b (emit-closed) failed for ~a: ~a"
                                  sid
                                  (exn-message e)))])
      (emit-typed-event!
       (agent-session-event-bus sess)
       (session-shutdown-event "session.closed" (current-inexact-milliseconds) sid #f "normal"))
      (let ([session-duration (- (now-seconds) (agent-session-start-time sess))])
        (define shutdown-payload (session-end-payload sid session-duration))
        (void (maybe-dispatch-hooks (agent-session-extension-registry sess)
                                    'session-shutdown
                                    shutdown-payload))))
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (log-warning
                        "session-lifecycle: cleanup step 2c (persist-conclusions) failed for ~a: ~a"
                        sid
                        (exn-message e)))])
      (persist-high-value-conclusions! (agent-session-task-conclusions sess)
                                       #:backend (current-memory-backend)
                                       #:session-id sid))
    ;; Mark session inactive
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (log-warning
                        "session-lifecycle: cleanup step 2d (set-inactive) failed for ~a: ~a"
                        sid
                        (exn-message e)))])
      (guarded-set-active! sess #f)))

  ;; Step 2e (RKT-F1-N2 #10098): detach only this session's shared-bus
  ;; subscriptions under the close claim; repeated/deferred close is a no-op.
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (log-warning
                      "session-lifecycle: cleanup step 2e (event handlers) failed for ~a: ~a"
                      sid
                      (exn-message e)))])
    (teardown-session-event-handlers! sess))

  ;; Step 3: Stop only this runtime's blackboard registration. Teardown never
  ;; consults the ambient blackboard, so other sessions keep their subscriptions.
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 3 (blackboard) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (stop-blackboard-session-subscription! sid))

  ;; Step 4: Clear hot-swap state (idempotent)
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 4 (hot-swap) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (set-session-active! #f)
    (set-hot-swap-enabled! #f))

  ;; Step 5: Stop auto-reload watcher (idempotent)
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 5 (watcher) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (stop-registry-watcher!))

  ;; Step 6: Release repository capability (idempotent)
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 6 (repository) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (define repo (agent-session-repository sess))
    (when repo
      (close-session-repository! repo)))

  ;; Step 7: forget this session's scratch binding (idempotent; never deletes
  ;; files and never touches another session's allocation).
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 7 (scratch) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (release-session-scratch-root! sid))

  ;; Step 8 (v1.02.03 W1 #10180): refresh the resume checkpoint from a
  ;; freshly built index of the current log (the full rebuild also re-saves
  ;; the sidecar, keeping checkpoint prefix, sidecar bytes and recorded
  ;; size consistent for the next incremental resume). Bounded: only after
  ;; a clean rebuild, and any failure logs a warning — close never blocks
  ;; on the derived checkpoint; the durable log's hash chain remains the
  ;; integrity authority.
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning
                                "session-lifecycle: cleanup step 8 (checkpoint) failed for ~a: ~a"
                                sid
                                (exn-message e)))])
    (define log-path (session-log-path-for sess))
    (when (file-exists? log-path)
      (define idx-path
        (session-index-path (session-identity-facet-session-dir (session->identity-facet sess))))
      (define fresh-idx (build-index-from-messages! (load-session-log log-path) idx-path))
      (write-session-checkpoint! log-path idx-path fresh-idx))))

;; FLOW-F3 (#10069): the destructive cleanup doubles as the deferred-close
;; finisher — release-prompt!/release-compaction! complete pending closes at
;; ownership release (normal, timeout and exceptional unwind paths alike).
(register-deferred-close-finisher! run-destructive-close-cleanup!)

;; ============================================================
;; Re-exported from extracted sub-modules
;; ============================================================
;; run-prompt!, ensure-persisted!, buffer-or-append!
;;   → session-lifecycle.rkt
;; wire-session-event-handlers! → session-events.rkt
;; set-model!, cycle-model!, thinking/shutdown controls → session-controls.rkt
;; maybe-compact-context → session-compaction.rkt
;; struct definition → session-types.rkt

#lang racket/base

;; runtime/session-mutation.rkt — Invariant-guarded session mutation functions (W-04)
;;
;; Wraps all set-agent-session-...! calls with transition checks.
;; Prevents invalid state transitions like #t→#t on prompt-running?.

(require racket/contract
         racket/set
         "session-types.rkt"
         (submod "session-types.rkt" internal)
         (only-in "session-config.rkt" session-config?)
         (only-in "../../util/error/errors.rkt" raise-session-error)
         (only-in "../session-index/schema.rkt" session-index?)
         (only-in "../context-assembly/task-state.rkt" task-states-list task-valid-direct-transition?)
         (only-in "../context-assembly/ws-evolution.rkt"
                  evolution-result?
                  evolution-result-evicted-conclusions
                  evolution-result-archived-entries)
         (only-in "../context-assembly/task-conclusion.rkt" task-conclusion-id)
         ;; BUG-0038 (v1.00.20 W3): shared tracked-file write seam — the
         ;; write-time staleness/idle guard re-exported here so session code
         ;; has one hygiene surface. See tracked-write-hygiene.rkt.
         "tracked-write-hygiene.rkt")

(provide (all-from-out "tracked-write-hygiene.rkt"))

(define-logger q-session-mutation)

;; One atomic ownership boundary shared by prompts plus manual/automatic compaction.
(define session-operation-lock (make-semaphore 1))
(define current-prompt-operation-session (make-parameter #f))
;; W0-F3: the thread that currently owns the prompt or compaction, so
;; close-session! can detect same-thread close calls and skip the ownership
;; wait (which would self-deadlock).
(define ownership-owner-threads (make-weak-hasheq))

(define (try-claim-compaction! sess [prompt-owned? #f])
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (cond
                           ;; FLOW-F3-N1 (#10096): a closing/closed session never
                           ;; admits a new compaction — same fence
                           ;; try-claim-prompt! already has. A late admission
                           ;; would let a compaction writer own (and write) the
                           ;; session after the closure request was recorded.
                           [(agent-session-closed? sess) #f]
                           [(agent-session-compacting? sess) #f]
                           [(and (agent-session-prompt-running? sess)
                                 (not (and prompt-owned?
                                           (eq? (current-prompt-operation-session) sess))))
                            #f]
                           [else
                            ;; Only the automatic path may request a prompt-owned nested claim,
                            ;; and the dynamic owner must be this exact session.
                            (set-agent-session-compacting?! sess #t)
                            (hash-set! ownership-owner-threads sess (current-thread))
                            #t]))))

(define (release-compaction! sess)
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (when (agent-session-compacting? sess)
                           (set-agent-session-compacting?! sess #f)
                           (hash-remove! ownership-owner-threads sess))))
  ;; FLOW-F3 (#10069): a deferred close completes at ownership release,
  ;; never while the compaction writer still owns the session.
  (finish-deferred-close-at-release! sess))

(define (try-claim-prompt! sess)
  (call-with-semaphore
   session-operation-lock
   (lambda ()
     (cond
       ;; W0-F3: a closing session must never accept a new prompt — otherwise a
       ;; prompt submitted during the close window could write after session.closed.
       [(agent-session-closed? sess) #f]
       [(or (agent-session-prompt-running? sess) (agent-session-compacting? sess)) #f]
       [else
        (set-agent-session-prompt-running?! sess #t)
        (hash-set! ownership-owner-threads sess (current-thread))
        #t]))))

(define (prompt-owner-thread sess)
  (hash-ref ownership-owner-threads sess #f))

;; ── FLOW-F3 (#10069): closure request / pending cleanup / completed closure ──
;; Destructive close cleanup must run EXACTLY ONCE and never while a writer
;; owns the session. The registry distinguishes the three states: 'request
;; (close requested, writer coordination in progress), 'pending (ownership
;; timeout or same-thread close: cleanup deferred to ownership release) and
;; 'done (destructive cleanup completed). All transitions are atomic under
;; the shared session-operation-lock. The REQUEST marking itself lives in
;; runtime/agent-session.rkt (close-session!) so the lifecycle trace ledger's
;; evidence anchors (W0-2/W0-3: agent-session-closed? / guarded-set-closed!)
;; resolve against their owning file; this module exposes the
;; registry primitives it composes.
(define close-cleanup-state (make-weak-hasheq))

;; Current close-cleanup state symbol for SESS ('request | 'pending | 'done | #f).
(define (session-close-state-ref sess)
  (call-with-semaphore session-operation-lock (lambda () (hash-ref close-cleanup-state sess #f))))

;; Set SESS's close-cleanup state symbol. FLOW-F3-N2 (#10096): transitions
;; are monotonic — #f → 'request → 'pending → 'done, same-state writes
;; idempotent. A delayed closer replaying its reservation after another
;; closer already advanced the state must never rewind 'pending/'done back
;; to 'request: rewinding 'pending orphans the deferred cleanup (the
;; ownership-release hook consumes only 'pending) and rewinding 'done
;; re-arms the exactly-once cleanup claim (duplicate destructive cleanup).
(define (session-close-state-set! sess state)
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (define (rank s)
                           (cond
                             [(not s) 0]
                             [(eq? s 'request) 1]
                             [(eq? s 'pending) 2]
                             [else 3]))
                         (define current (hash-ref close-cleanup-state sess #f))
                         (when (>= (rank state) (rank current))
                           (hash-set! close-cleanup-state sess state)))))

;; Installed by runtime/agent-session.rkt: procedure agent-session? -> void?
;; that runs the destructive close cleanup.
(define deferred-close-finisher (box #f))

(define (register-deferred-close-finisher! f)
  (set-box! deferred-close-finisher f))

;; Defer destructive cleanup until ownership release (timeout / same-thread
;; close). Returns 'pending when cleanup is deferred to the ownership-release
;; hook, or 'inline when the writer ALREADY released inside this critical
;; section — the release raced ahead of the timeout transition, so the close
;; must complete inline (request -> done right here) or no future release
;; would ever consume the pending state and the close would be orphaned.
;; No-op-with-'pending is impossible for an open request: an open 'request
;; always transitions (this is the orphan-prevention invariant, F1 #10069).
(define (mark-close-pending! sess)
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (cond
                           [(not (eq? (hash-ref close-cleanup-state sess #f) 'request)) 'pending]
                           [(or (agent-session-prompt-running? sess) (agent-session-compacting? sess))
                            (hash-set! close-cleanup-state sess 'pending)
                            'pending]
                           [else
                            ;; Writer released while the closer was timing
                            ;; out: claim inline (request -> done).
                            (hash-set! close-cleanup-state sess 'done)
                            'inline]))))

;; Exactly-once claim for INLINE completion: request -> done. A pending
;; close is left alone (the ownership-release hook completes it).
(define (claim-close-cleanup! sess)
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (if (eq? (hash-ref close-cleanup-state sess #f) 'request)
                             (begin
                               (hash-set! close-cleanup-state sess 'done)
                               #t)
                             #f))))

;; At ownership release: consume a pending deferred close (pending -> done)
;; and run the finisher OUTSIDE the operation lock — cleanup claims other
;; session resources and must not run under the ownership lock.
(define (finish-deferred-close-at-release! sess)
  (define finish?
    (call-with-semaphore session-operation-lock
                         (lambda ()
                           (and (eq? (hash-ref close-cleanup-state sess #f) 'pending)
                                (not (agent-session-prompt-running? sess))
                                (not (agent-session-compacting? sess))
                                (begin
                                  (hash-set! close-cleanup-state sess 'done)
                                  #t)))))
  (when finish?
    (define f (unbox deferred-close-finisher))
    (when f
      (f sess))))

(define (release-prompt! sess)
  (call-with-semaphore session-operation-lock
                       (lambda ()
                         (when (agent-session-prompt-running? sess)
                           (set-agent-session-prompt-running?! sess #f)
                           (hash-remove! ownership-owner-threads sess))))
  ;; FLOW-F3 (#10069): a deferred close completes at ownership release —
  ;; including exceptional unwind (the release runs in dynamic-wind) —
  ;; never while a writer still owns the session.
  (finish-deferred-close-at-release! sess))

;; v0.79.2 GAP-4: Injectable callback for persisting archived WS entries.
;; Signature: (-> ws-entry? void?). Runtime wires real implementation.
(define current-archive-entry-fn (make-parameter #f))
(provide (contract-out [guarded-set-prompt-running! (-> agent-session? boolean? void?)]
                       [guarded-set-compacting! (-> agent-session? boolean? void?)]
                       [guarded-set-shutdown-requested! (-> agent-session? boolean? void?)]
                       [guarded-set-force-shutdown! (-> agent-session? boolean? void?)]
                       [guarded-set-active! (-> agent-session? boolean? void?)]
                       [guarded-set-provider! (-> agent-session? any/c void?)]
                       [guarded-set-model-name! (-> agent-session? (or/c string? #f) void?)]
                       [guarded-set-config! (-> agent-session? (or/c session-config? hash? #f) void?)]
                       [guarded-set-index! (-> agent-session? (or/c session-index? #f) void?)]
                       [guarded-set-persisted! (-> agent-session? boolean? void?)]
                       [guarded-set-pending-entries! (-> agent-session? list? void?)]
                       [guarded-set-start-time! (-> agent-session? exact-nonnegative-integer? void?)]
                       [guarded-set-thinking-level! (-> agent-session? (or/c symbol? #f) void?)]
                       [guarded-set-last-compaction-time!
                        (-> agent-session? (or/c exact-nonnegative-integer? #f) void?)]
                       [guarded-set-task-fsm-state! (-> agent-session? (or/c symbol? #f) void?)]
                       [guarded-set-task-conclusions! (-> agent-session? list? void?)]
                       [guarded-set-recent-tool-calls! (-> agent-session? list? void?)]
                       [guarded-set-closed! (-> agent-session? boolean? void?)]
                       [guarded-set-working-set-evolved! (-> agent-session? evolution-result? void?)]
                       [valid-session-phase? (-> symbol? boolean?)]
                       [session-phase (-> agent-session? symbol?)])
         current-archive-entry-fn
         try-claim-compaction!
         release-compaction!
         try-claim-prompt!
         release-prompt!
         prompt-owner-thread
         current-prompt-operation-session
         mark-close-pending!
         claim-close-cleanup!
         session-close-state-ref
         session-close-state-set!
         register-deferred-close-finisher!)

;; Valid session phases derived from boolean flags
(define (valid-session-phase? phase)
  (and (memq phase '(idle running compacting shutting-down)) #t))

;; Get current phase from session flags
(define (session-phase sess)
  (cond
    [(agent-session-shutdown-requested? sess) 'shutting-down]
    [(agent-session-compacting? sess) 'compacting]
    [(agent-session-prompt-running? sess) 'running]
    [else 'idle]))

;; W-04: Guard prompt-running? transitions — no #t→#t
(define (guarded-set-prompt-running! sess value)
  (define current (agent-session-prompt-running? sess))
  (when (and current value)
    (raise-session-error (format "session ~a: prompt already running (invariant violation #t→#t)"
                                 (agent-session-session-id sess))
                         (agent-session-session-id sess)))
  (set-agent-session-prompt-running?! sess value))

;; W-04: Guard compacting? transitions — no #t→#t
(define (guarded-set-compacting! sess value)
  (define current (agent-session-compacting? sess))
  (when (and current value)
    (raise-session-error (format "session ~a: already compacting (invariant violation #t→#t)"
                                 (agent-session-session-id sess))
                         (agent-session-session-id sess)))
  (set-agent-session-compacting?! sess value))

;; W-04: Guard shutdown-requested? — idempotent (#t→#t allowed for safety)
(define (guarded-set-shutdown-requested! sess value)
  (set-agent-session-shutdown-requested?! sess value))

;; Guard force-shutdown? — idempotent
(define (guarded-set-force-shutdown! sess value)
  (set-agent-session-force-shutdown?! sess value))

;; Guard active? — idempotent
(define (guarded-set-active! sess value)
  (set-agent-session-active?! sess value))

;; v0.99.96: Allow provider switching for live model changes.
(define (guarded-set-provider! sess value)
  (set-agent-session-provider! sess value))

;; Guard closed? — only allows #f→#t transition (once-closed semantics)
;; Prevents a session from being un-closed after it has been closed.
(define (guarded-set-closed! sess value)
  (define current (agent-session-closed? sess))
  (when (and (not current) value)
    (set-agent-session-closed?! sess value)))

;; Guard model-name — type-safe wrapper
(define (guarded-set-model-name! sess value)
  (set-agent-session-model-name! sess value))

;; Guard config — type-safe wrapper
(define (guarded-set-config! sess value)
  (set-agent-session-config! sess value))

;; Guard index — type-safe wrapper
(define (guarded-set-index! sess value)
  (set-agent-session-index! sess value))

;; Guard persisted? — only allows #f→#t transition
(define (guarded-set-persisted! sess value)
  (define current (agent-session-persisted? sess))
  (when (and current (not value))
    (raise-session-error (format "session ~a: cannot un-mark as persisted"
                                 (agent-session-session-id sess))
                         (agent-session-session-id sess)))
  (set-agent-session-persisted?! sess value))

;; Guard pending-entries — type-safe wrapper
(define (guarded-set-pending-entries! sess value)
  (set-agent-session-pending-entries! sess value))

;; Guard start-time — type-safe wrapper
(define (guarded-set-start-time! sess value)
  (set-agent-session-start-time! sess value))

;; Guard thinking-level — type-safe wrapper
(define (guarded-set-thinking-level! sess value)
  (set-agent-session-thinking-level! sess value))

;; Guard last-compaction-time — type-safe wrapper
(define (guarded-set-last-compaction-time! sess value)
  (set-agent-session-last-compaction-time! sess value))

;; Guard task-fsm-state — validates FSM transition
;; v0.75.6: Validate that value is a known FSM state symbol.
;; v0.76.0 W1: Validate that the transition from current state is valid.
(define (guarded-set-task-fsm-state! sess value)
  ;; First, validate that value is a known state
  (when (and value (not (member value (task-states-list))))
    (raise-session-error (format "invalid task FSM state: ~a" value) #f))
  ;; Second, validate that the transition is allowed
  (define current (agent-session-task-fsm-state sess))
  (when (and value
             current
             (not (eq? current 'idle))
             (not (eq? value 'idle))
             (not (task-valid-direct-transition? current value)))
    (raise-session-error (format "invalid task FSM transition: ~a → ~a" current value) #f))
  (set-agent-session-task-fsm-state! sess value))

;; Guard recent-tool-calls — keeps last 10, validates list of symbols/strings
(define (guarded-set-recent-tool-calls! sess value)
  (unless (and (list? value) (andmap (lambda (v) (or (symbol? v) (string? v))) value))
    (raise-session-error "recent-tool-calls must be a list of symbols or strings" #f))
  (set-agent-session-recent-tool-calls! sess value))

;; Guard task-conclusions — type-safe wrapper
;; v0.78.0 W1: Fixed G5 — MERGE instead of REPLACE.
;; The "evicted-conclusions" field name is misleading; it's actually the
;; set of conclusions INJECTED by the evolution (to add to session).
;; We now merge (union by ID) with existing session conclusions.
(define (guarded-set-working-set-evolved! sess evolution-res)
  (when (and (agent-session? sess) (evolution-result? evolution-res))
    ;; v0.79.2 GAP-4: Log archived entries (no longer silently dropped)
    (define archived (evolution-result-archived-entries evolution-res))
    (when (pair? archived)
      (log-q-session-mutation-info (format "WS evolution archived ~a entries" (length archived)))
      ;; v0.79.2 GAP-4: Persist archived entries via injectable callback
      (define archive-fn (current-archive-entry-fn))
      (when archive-fn
        (for ([e (in-list archived)])
          (archive-fn e))))
    ;; Merge injected conclusions
    (define injected (evolution-result-evicted-conclusions evolution-res))
    (when (pair? injected)
      (define existing (agent-session-task-conclusions sess))
      (define existing-ids
        (for/set ([c (in-list existing)])
          (task-conclusion-id c)))
      ;; Merge: keep all existing + add new ones that don't already exist
      (define merged
        (append existing
                (filter (lambda (c) (not (set-member? existing-ids (task-conclusion-id c))))
                        injected)))
      (guarded-set-task-conclusions! sess merged))))

(define (guarded-set-task-conclusions! sess value)
  (set-agent-session-task-conclusions! sess value))

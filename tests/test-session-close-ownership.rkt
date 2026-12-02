#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; tests/test-session-close-ownership.rkt — FLOW-F3 (#10069): bounded session
;; close vs writer ownership. Closure request, pending cleanup and completed
;; closure are semantically distinct: destructive cleanup and the terminal
;; session.closed event must occur EXACTLY ONCE and never while a prompt or
;; compaction writer still owns the session.
;;
;; RED on 49ae004d5c: the ownership timeout path and the same-thread path fell
;; through into destructive cleanup WITHOUT ownership release — session.closed
;; was emitted while the writer still owned the session, the repository was
;; closed under an active writer, and the writer's terminal write landed after
;; session.closed (prohibited late persistence). The double-close guard warned
;; but still fell through, so a concurrent close re-ran destructive steps.
;;
;; Writer ownership is simulated through the module's own ownership seam
;; (try-claim-prompt!/release-prompt!) — the same seam the prompt's
;; dynamic-wind cleanup uses — so the fixtures are deterministic and scoped to
;; close-session!'s contract. End-to-end prompt coordination is pinned by
;; tests/test-session-cleanup.rkt (W0-F3).

(require rackunit
         racket/async-channel
         racket/list
         "helpers/session-fixture.rkt"
         (only-in "../runtime/session/session-types.rkt"
                  agent-session-active?
                  agent-session-closed?
                  agent-session-prompt-running?)
         (only-in "../runtime/session/session-mutation.rkt"
                  try-claim-prompt!
                  release-prompt!
                  guarded-set-closed!
                  mark-close-pending!
                  session-close-state-ref
                  session-close-state-set!)
         (only-in "../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../util/event/event.rkt" event-event)
         "../runtime/agent-session.rkt")

;; Collect event names from a bus.
(define (make-event-collector bus)
  (define events (box '()))
  (subscribe! bus (lambda (evt) (set-box! events (append (unbox events) (list (event-event evt))))))
  events)

(define (count-event events name)
  (length (filter (lambda (n) (string=? n name)) (unbox events))))

;; Wait until (pred) holds, bounded (for deferred completion at release).
(define (wait-for pred [timeout-s 5])
  (define deadline (+ (current-inexact-milliseconds) (* timeout-s 1000)))
  (let loop ()
    (cond
      [(pred) #t]
      [(>= (current-inexact-milliseconds) deadline) #f]
      [else
       (sleep 0.01)
       (loop)])))

;; ---------------------------------------------------------------------
;; 1. Ownership timeout: cleanup must DEFER, not destroy an owned session
;; ---------------------------------------------------------------------

(test-case "RED: ownership timeout defers cleanup instead of destroying owned resources"
  (define dir (make-temporary-file "q-close-timeout-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  ;; A writer owns the session and does not release (stuck writer, e.g. a
  ;; long compaction or hook body).
  (check-true (try-claim-prompt! sess) "writer claims ownership")
  ;; Close with a short timeout from a separate thread: it must return
  ;; WITHOUT running destructive cleanup.
  (define close-thread (thread (lambda () (close-session! sess #:timeout-ms 300))))
  (check-not-false (sync/timeout 5 (thread-dead-evt close-thread)) "close returned")
  ;; RED on main: cleanup ran at timeout — session.closed emitted and the
  ;; session deactivated while the writer still owned it.
  (check-equal? (count-event events "session.closed")
                0
                "closure request must not complete cleanup while the writer owns the session")
  (check-true (agent-session-active? sess) "session stays active until deferred cleanup completes")
  (check-true (agent-session-closed? sess) "closure request is recorded")
  ;; The writer releases: deferred cleanup completes exactly once.
  (release-prompt! sess)
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1)))
              "deferred cleanup completes at ownership release")
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (check-false (agent-session-active? sess))
  (check-true (agent-session-closed? sess))
  (delete-directory/files dir #:must-exist? #f))

(test-case "close cannot be orphaned by a release racing the timeout transition"
  ;; Review F1 (#10069): if the writer releases while the closer is between
  ;; its flag read and the timeout transition, the pending state must not
  ;; strand (the release hook sees 'request and skips; a later close
  ;; early-returns). mark-close-pending! must observe ownership atomically
  ;; and complete the close inline in that interleaving. Deterministic at
  ;; the ownership seam: exact request → release → mark ordering.
  (define dir (make-temporary-file "q-close-orphan-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (check-true (try-claim-prompt! sess) "writer claims ownership")
  ;; Closure request recorded (what close-session! does before waiting).
  (guarded-set-closed! sess #t)
  (session-close-state-set! sess 'request)
  ;; The writer releases BEFORE the closer's timeout transition runs —
  ;; the release hook sees 'request and skips.
  (release-prompt! sess)
  ;; The closer's timeout transition now fires against released ownership:
  ;; RED at the pre-fix head this stranded 'pending forever (no terminal
  ;; event, session stuck active #t / closed #t, retry closes early-return
  ;; on already-requested). The fix observes ownership atomically inside
  ;; mark-close-pending!: request → done, reported as 'inline so the
  ;; closer's timeout branch runs the cleanup itself.
  (check-eq? (mark-close-pending! sess)
             'inline
             "release-before-pending-transition must complete inline, not strand pending")
  (check-eq? (session-close-state-ref sess) 'done "close state consumed")
  ;; A retry close is a clean no-op (no hang, no duplicate terminal event).
  (close-session! sess)
  (check-equal? (count-event events "session.closed")
                0
                "the orphaned-pending race never emitted session.closed")
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; 2. Same-thread close: defer to the writer's unwind, never mid-write
;; ---------------------------------------------------------------------

(test-case "RED: same-thread close defers cleanup to the writer's unwind"
  (define dir (make-temporary-file "q-close-samethread-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  ;; The CURRENT thread owns the session (in-prompt extension-hook scenario).
  (check-true (try-claim-prompt! sess))
  ;; Same-thread close must not tear down its own writer: it defers.
  (close-session! sess)
  ;; RED on main: cleanup ran immediately — session.closed emitted mid-write.
  (check-equal? (count-event events "session.closed")
                0
                "same-thread close must not complete cleanup while its own writer owns the session")
  (check-true (agent-session-active? sess) "session stays active until unwind")
  (check-true (agent-session-closed? sess) "closure request is recorded")
  ;; The writer's unwind releases ownership; the deferred cleanup completes.
  (release-prompt! sess)
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1))))
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (check-false (agent-session-active? sess))
  (check-true (agent-session-closed? sess))
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; 3. Concurrent close: destructive cleanup exactly once
;; ---------------------------------------------------------------------

(test-case "RED: concurrent closes emit session.closed exactly once"
  (define dir (make-temporary-file "q-close-concurrent-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define entered (make-semaphore 0))
  (define release (make-semaphore 0))
  ;; The session.closed subscriber blocks its emitting thread inside the
  ;; cleanup, opening a deterministic window for a second close to race.
  (subscribe! bus
              (lambda (evt)
                (when (string=? (event-event evt) "session.closed")
                  (semaphore-post entered)
                  (semaphore-wait release))))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (define close-thread (thread (lambda () (close-session! sess #:timeout-ms 5000))))
  (define second-close-thread (thread (lambda () (close-session! sess #:timeout-ms 5000))))
  (dynamic-wind void
                (lambda ()
                  ;; Wait until the first close is blocked inside the session.closed emitter.
                  (check-not-false (sync/timeout 5 entered)
                                   "first close reached the terminal emitter")
                  ;; RED on main: the second close passed the broken guard and the
                  ;; still-true active? gate, then blocked in the same emitter.
                  (check-equal? (sync/timeout 1 entered)
                                #f
                                "second close must not reach the terminal emitter again"))
                (lambda ()
                  (semaphore-post release)
                  (semaphore-post release)))
  (check-not-false (sync/timeout 8 (thread-dead-evt close-thread)))
  (check-not-false (sync/timeout 8 (thread-dead-evt second-close-thread)))
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (check-false (agent-session-active? sess))
  (check-true (agent-session-closed? sess))
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; 4. Exceptional unwind: deferred cleanup still completes exactly once
;; ---------------------------------------------------------------------

(test-case "exceptional unwind completes deferred cleanup exactly once"
  (define dir (make-temporary-file "q-close-unwind-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (check-true (try-claim-prompt! sess))
  (close-session! sess #:timeout-ms 300)
  ;; Cleanup deferred at timeout (same contract as the normal release path).
  (check-equal? (count-event events "session.closed") 0)
  (check-true (agent-session-active? sess))
  ;; The writer crashes: its unwind still releases ownership, and the
  ;; deferred cleanup completes exactly once.
  (check-exn exn:fail?
             (lambda ()
               (dynamic-wind
                void
                (lambda () (raise (exn:fail "simulated writer crash" (current-continuation-marks))))
                (lambda () (release-prompt! sess)))))
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1)))
              "exceptional unwind still completes the deferred close")
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (check-false (agent-session-active? sess))
  (check-true (agent-session-closed? sess))
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; 5. Control: idle close is unchanged (request + cleanup + completion)
;; ---------------------------------------------------------------------

(test-case "control: idle close completes immediately and idempotently"
  (define dir (make-temporary-file "q-close-idle-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (close-session! sess)
  (check-equal? (count-event events "session.closed") 1)
  (check-false (agent-session-active? sess))
  (check-true (agent-session-closed? sess))
  (close-session! sess)
  (check-equal? (count-event events "session.closed") 1 "second close is a no-op")
  (delete-directory/files dir #:must-exist? #f))

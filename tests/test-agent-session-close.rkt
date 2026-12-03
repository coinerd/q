#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; tests/test-agent-session-close.rkt — FLOW-F3-N1/N2 (#10096): close-state
;; fences for compaction admission and monotonic close-state transitions.
;;
;; N1 (inherited follow-up from #10069): an independent late compaction
;; admission after closing/closed must make ZERO writes. Pre-fix,
;; try-claim-compaction! had no closed? refusal (try-claim-prompt! already
;; refuses a closing session, compaction did not): a prompt-owned nested
;; claim during the close window — or any claim after close completed —
;; was admitted, letting a compaction writer own (and write) the session
;; after the closure request was recorded.
;;
;; N2 (close-state rewind): a delayed closer whose reservation observed an
;; open state must not rewind pending/done closure states and must not
;; duplicate cleanup. Pre-fix, close-session!'s reservation
;; (guarded-set-closed! + session-close-state-set! 'request) was a raw
;; hash-set!: replayed after another closer already advanced the state, it
;; rewound 'pending → 'request (orphaning the deferred cleanup: the
;; ownership-release hook only consumes 'pending) or 'done → 'request
;; (re-arming claim-close-cleanup! for a duplicate destructive cleanup).
;;
;; rackunit aborts a test-case at its FIRST failing check, so each N2
;; mechanism has TWO test-cases — one for the state-rewind assertion and
;; one for its downstream consequence (orphaned finalization / re-armed
;; exactly-once claim). A combined case would abort at the rewind check in
;; a red run and never exercise the consequence; the split keeps both
;; pieces of mechanism evidence observable without the fix.
;;
;; The fixtures drive the REAL production seam close-session! composes
;; (guarded-set-closed!/session-close-state-set!/mark-close-pending!/
;; claim-close-cleanup! plus try-claim-prompt!/release-prompt! and
;; try-claim-compaction!/release-compaction!) — no mocks of the ownership
;; seam — in the deterministic orderings of the two races.

(require rackunit
         "helpers/session-fixture.rkt"
         (only-in "../runtime/session/session-types.rkt"
                  agent-session-active?
                  agent-session-closed?
                  agent-session-compacting?)
         (only-in "../runtime/session/session-mutation.rkt"
                  try-claim-prompt!
                  release-prompt!
                  try-claim-compaction!
                  release-compaction!
                  prompt-owner-thread
                  current-prompt-operation-session
                  guarded-set-closed!
                  claim-close-cleanup!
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

;; N2 pending race fixture, shared by both pending test-cases: a writer
;; owns the session and closer A times out and defers (state 'pending).
;; Both test-cases must observe the identical deterministic ordering.
(define (make-deferred-close-fixture)
  (define dir (make-temporary-file "q-close-n2-pending-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (check-true (try-claim-prompt! sess) "writer claims the session")
  (define close-thread (thread (lambda () (close-session! sess #:timeout-ms 300))))
  (check-not-false (sync/timeout 5 (thread-dead-evt close-thread)) "closer A deferred")
  (check-eq? (session-close-state-ref sess) 'pending "closer A deferred cleanup")
  (values dir events sess))

;; ---------------------------------------------------------------------
;; N1. Late compaction admission after close completed: refused, zero writes
;; ---------------------------------------------------------------------

(test-case "N1: compaction claim after close completed is refused with zero writes"
  (define dir (make-temporary-file "q-close-n1-late-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (close-session! sess)
  (check-equal? (count-event events "session.closed") 1 "close completed")
  (check-eq? (session-close-state-ref sess) 'done)
  ;; RED on 96562a889d: try-claim-compaction! had no closed? refusal — the
  ;; late claim was ADMITTED (compacting? #t, ownership registered) on a
  ;; session whose destructive cleanup already ran.
  (define admitted? (try-claim-compaction! sess))
  (when admitted?
    (release-compaction! sess)) ; keep the red run from leaking ownership
  (check-false admitted? "a closed session must refuse a late compaction claim")
  (check-false (agent-session-compacting? sess) "refusal makes zero ownership writes")
  (check-false (prompt-owner-thread sess) "refusal registers no owner thread")
  (check-equal? (count-event events "session.closed") 1 "still exactly one terminal event")
  (delete-directory/files dir #:must-exist? #f))

(test-case "N1: prompt-owned nested compaction claim is refused once closing began"
  (define dir (make-temporary-file "q-close-n1-window-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  ;; A prompt owns the session (the writer close must coordinate with).
  (check-true (try-claim-prompt! sess))
  ;; A closer on another thread records the closure request and defers.
  (define close-thread (thread (lambda () (close-session! sess #:timeout-ms 300))))
  (check-not-false (sync/timeout 5 (thread-dead-evt close-thread)) "close returned (deferred)")
  (check-true (agent-session-closed? sess) "closure request recorded")
  (check-eq? (session-close-state-ref sess) 'pending "cleanup deferred to ownership release")
  ;; Inside the still-running prompt extent, the automatic mid-prompt
  ;; compaction path (maybe-compact-context) asks for a prompt-owned nested
  ;; claim. RED on 96562a889d: admitted — the closing session took a NEW
  ;; compaction writer after the closure request.
  (define admitted?
    (parameterize ([current-prompt-operation-session sess])
      (try-claim-compaction! sess #t)))
  (when admitted?
    (release-compaction! sess)) ; keep the red run from leaking ownership
  (check-false admitted? "closing session must refuse even a prompt-owned compaction claim")
  (check-false (agent-session-compacting? sess) "refusal makes zero ownership writes")
  ;; The deferred close still completes exactly once at ownership release.
  (release-prompt! sess)
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1))))
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; N2a. State-rewind half: the reservation must not rewind pending/done
;; ---------------------------------------------------------------------

(test-case "N2: delayed closer reservation does not rewind the pending state"
  (define-values (dir events sess) (make-deferred-close-fixture))
  ;; A delayed closer B — which observed the OPEN state before A's
  ;; reservation — now runs the reservation sequence close-session!
  ;; performs (guarded-set-closed! + session-close-state-set! 'request).
  ;; RED on 96562a889d: the raw set rewound 'pending → 'request.
  (guarded-set-closed! sess #t)
  (session-close-state-set! sess 'request)
  (check-eq? (session-close-state-ref sess)
             'pending
             "delayed reservation must not rewind the pending close state")
  ;; Teardown: release the writer so the deferred close completes and the
  ;; fixture leaks neither ownership nor a temp directory.
  (release-prompt! sess)
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1)))
              "fixture teardown: deferred close completes at release")
  (delete-directory/files dir #:must-exist? #f))

(test-case "N2: delayed closer reservation does not rewind the done state"
  (define dir (make-temporary-file "q-close-n2-done-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (close-session! sess)
  (check-eq? (session-close-state-ref sess) 'done)
  (check-equal? (count-event events "session.closed") 1)
  ;; Delayed closer B replays its stale-open reservation. RED on
  ;; 96562a889d: the raw set rewound 'done → 'request.
  (guarded-set-closed! sess #t)
  (session-close-state-set! sess 'request)
  (check-eq? (session-close-state-ref sess)
             'done
             "delayed reservation must not rewind the completed close state")
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; N2b. Consequence half: what the rewind used to break
;; ---------------------------------------------------------------------

(test-case "N2: rewound pending close orphans the deferred finalization"
  (define-values (dir events sess) (make-deferred-close-fixture))
  ;; Delayed closer B replays its stale-open reservation, then the writer
  ;; releases ownership. RED on 96562a889d: the rewind to 'request
  ;; orphaned the close — the ownership-release hook consumes only
  ;; 'pending, so session.closed never fired and the session stayed active.
  (guarded-set-closed! sess #t)
  (session-close-state-set! sess 'request)
  (release-prompt! sess)
  (check-true (wait-for (lambda () (>= (count-event events "session.closed") 1)))
              "rewound close is orphaned: deferred cleanup must still complete at release")
  (check-equal? (count-event events "session.closed") 1 "terminal event exactly once")
  (check-false (agent-session-active? sess))
  (delete-directory/files dir #:must-exist? #f))

(test-case "N2: rewound done re-arms the exactly-once cleanup claim"
  (define dir (make-temporary-file "q-close-n2-rearm-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (close-session! sess)
  (check-eq? (session-close-state-ref sess) 'done)
  (check-equal? (count-event events "session.closed") 1)
  ;; Delayed closer B replays its stale-open reservation and then runs the
  ;; exactly-once claim close-session! uses for inline completion. RED on
  ;; 96562a889d: the 'done → 'request rewind re-armed the claim (it
  ;; returned #t), so B would run the destructive cleanup a second time.
  (guarded-set-closed! sess #t)
  (session-close-state-set! sess 'request)
  (check-false (claim-close-cleanup! sess)
               "cleanup claim must stay consumed: exactly-once finalization")
  (check-equal? (count-event events "session.closed") 1 "no duplicate cleanup")
  (delete-directory/files dir #:must-exist? #f))

;; ---------------------------------------------------------------------
;; Controls: open-session compaction and normal close are unchanged
;; ---------------------------------------------------------------------

(test-case "control: compaction claim on an open session still works"
  (define dir (make-temporary-file "q-close-ctl-open-~a" 'directory))
  (define sess (make-test-session #:dir dir #:event-bus (make-event-bus)))
  (check-true (try-claim-compaction! sess) "open session admits a compaction claim")
  (check-true (agent-session-compacting? sess))
  (release-compaction! sess)
  (check-false (agent-session-compacting? sess))
  (delete-directory/files dir #:must-exist? #f))

(test-case "control: compaction before close, then close, then late claim refused"
  (define dir (make-temporary-file "q-close-ctl-seq-~a" 'directory))
  (define bus (make-event-bus))
  (define events (make-event-collector bus))
  (define sess (make-test-session #:dir dir #:event-bus bus))
  (check-true (try-claim-compaction! sess) "pre-close compaction admitted")
  (release-compaction! sess)
  (close-session! sess)
  (check-equal? (count-event events "session.closed") 1 "normal close still completes")
  (check-false (agent-session-active? sess))
  (check-eq? (session-close-state-ref sess) 'done)
  (define admitted? (try-claim-compaction! sess))
  (when admitted?
    (release-compaction! sess))
  (check-false admitted? "post-close compaction refused")
  (check-equal? (count-event events "session.closed") 1)
  (delete-directory/files dir #:must-exist? #f))

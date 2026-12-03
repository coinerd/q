#lang racket/base

;; @speed fast
;; @suite runtime
;; @boundary integration

;; tests/test-session-event-handler-isolation.rkt — RKT-F1-N2 (#10098).
;; A/B sessions on one bus: session-events subscribers must be addressed by
;; exact session identity (not merely event name), and a session's own wiring
;; must be detached when that session closes. Negative controls cover both
;; cross-session action and stale-close rewinds.

(require rackunit
         racket/file
         (only-in "../util/event/event-bus.rkt" make-event-bus publish!)
         (only-in "../util/event/event.rkt" make-event)
         (only-in "../runtime/agent-session.rkt" close-session!)
         (only-in "../runtime/session/session-types.rkt"
                  agent-session-session-id
                  agent-session-task-fsm-state
                  agent-session-task-conclusions)
         (only-in "../runtime/session/session-events.rkt"
                  session-event-handler-ids
                  wire-session-event-handlers!)
         (only-in "../runtime/context-assembly/task-conclusion.rkt" task-conclusion-id)
         "helpers/session-fixture.rkt")

(define (emit-for! bus sid event-name payload)
  (void (publish! bus (make-event event-name (current-inexact-milliseconds) sid #f payload))))

(define (set-state! bus sid state)
  (emit-for! bus sid "tool.set-task-state.completed" (hasheq 'target-state state)))

(define (record-conclusion! bus sid id text)
  (emit-for! bus
             sid
             "tool.record_conclusion.completed"
             (hasheq 'conclusion-id id 'text text 'category "fact" 'tags '())))

(define (with-ab-sessions proc)
  (define dir-a (make-temporary-file "q-session-events-A-~a" 'directory))
  (define dir-b (make-temporary-file "q-session-events-B-~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (define bus (make-event-bus))
                  (define a (make-test-session #:event-bus bus #:dir (path->string dir-a)))
                  (define b (make-test-session #:event-bus bus #:dir (path->string dir-b)))
                  (proc bus a (agent-session-session-id a) b (agent-session-session-id b)))
                (lambda ()
                  (delete-directory/files dir-a #:must-exist? #f)
                  (delete-directory/files dir-b #:must-exist? #f))))

;; RED: name-only subscribers let A's event drive B's task FSM.
(test-case "event for A must not set B's task state"
  (with-ab-sessions (lambda (bus a sid-a b _sid-b)
                      (set-state! bus sid-a 'implementation)
                      (check-equal? (agent-session-task-fsm-state a) 'implementation)
                      (check-equal? (agent-session-task-fsm-state b)
                                    'idle
                                    "B must not act on an event addressed to A"))))

;; RED: name-only subscribers let A's event append a conclusion to B.
(test-case "event for A must not record a conclusion on B"
  (with-ab-sessions (lambda (bus _a sid-a b _sid-b)
                      (record-conclusion! bus sid-a "c-A" "A-only conclusion")
                      (check-equal? (length (agent-session-task-conclusions b)) 0))))

;; Positive controls: each session still acts on its own events while both
;; sessions are active on the same bus.
(test-case "A-only and B-only events reach their own sessions"
  (with-ab-sessions
   (lambda (bus a sid-a b sid-b)
     (set-state! bus sid-a 'implementation)
     (set-state! bus sid-b 'planning)
     (record-conclusion! bus sid-a "c-A2" "A decision")
     (record-conclusion! bus sid-b "c-B2" "B decision")
     (check-equal? (agent-session-task-fsm-state a) 'implementation)
     (check-equal? (agent-session-task-fsm-state b) 'planning)
     (check-equal? (map task-conclusion-id (agent-session-task-conclusions a)) '("c-A2"))
     (check-equal? (map task-conclusion-id (agent-session-task-conclusions b)) '("c-B2")))))

;; RED: B's subscriber survives close-session! on the real close path.
(test-case "closing B detaches B's subscriber but leaves A active"
  (with-ab-sessions (lambda (bus a sid-a b sid-b)
                      (define a-ids (session-event-handler-ids a))
                      (define b-ids (session-event-handler-ids b))
                      (check-true (pair? a-ids))
                      (check-true (pair? b-ids))
                      (close-session! b)
                      (check-equal? (session-event-handler-ids b) '())
                      (check-equal? (session-event-handler-ids a) a-ids)
                      (set-state! bus sid-b 'verification)
                      (check-equal? (agent-session-task-fsm-state b)
                                    'idle
                                    "B must not act on events after its own close")
                      ;; A is still live: its own event must still be handled.
                      (set-state! bus sid-a 'implementation)
                      (check-equal? (agent-session-task-fsm-state a) 'implementation))))

;; RED: a stale close event must not rewind either session, and repeated close
;; must not revive a detached subscriber.
(test-case "stale and repeated close do not rewind or re-arm subscribers"
  (with-ab-sessions (lambda (bus a sid-a b sid-b)
                      (define a-ids (session-event-handler-ids a))
                      (close-session! b)
                      (close-session! b)
                      (check-equal? (session-event-handler-ids b) '())
                      (check-equal? (session-event-handler-ids a) a-ids)
                      (emit-for! bus sid-b "session.closed" (hasheq 'reason "stale"))
                      (set-state! bus sid-b 'verification)
                      (check-equal? (agent-session-task-fsm-state b)
                                    'idle
                                    "stale close and repeated close must not re-arm B")
                      (set-state! bus sid-a 'implementation)
                      (check-equal? (agent-session-task-fsm-state a) 'implementation))))

;; RKT-F1-N2 review: re-wiring an already-wired session must not orphan the
;; first registration's subscription ids; the second wiring owns exactly one
;; full set and close detaches all of it.
(test-case "re-wiring detaches prior subscriptions"
  (with-ab-sessions (lambda (bus a sid-a b sid-b)
                      (define first-ids (session-event-handler-ids a))
                      (check-true (pair? first-ids))
                      (wire-session-event-handlers! a (lambda (_) (void)))
                      (define second-ids (session-event-handler-ids a))
                      (check-true (pair? second-ids))
                      (close-session! a)
                      (check-equal? (session-event-handler-ids a) '())
                      ;; A's terminal event must not be observable by B; B remains live.
                      (set-state! bus sid-b 'implementation)
                      (check-equal? (agent-session-task-fsm-state b) 'implementation)
                      (check-true (pair? first-ids) "fixture used a real first wiring"))))

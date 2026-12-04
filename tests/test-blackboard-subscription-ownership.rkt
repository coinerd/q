#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary unit
;; BOUNDARY: integration

;; tests/test-blackboard-subscription-ownership.rkt — RKT-F2 (#10073):
;; blackboard subscription teardown ownership. The subscriber must track
;; EVERY subscription it creates (explicit ownership), so multiple
;; subscriptions, independent buses and teardown ordering cannot orphan a
;; registration on an earlier bus.
;;
;; RED on 49ae004d5c: the singleton `current-subscription` box is overwritten
;; by each start-blackboard-subscriber!, so stop-blackboard-subscriber! only
;; ever unsubscribes the LATEST registration and orphans all earlier ones.

(require rackunit
         racket/list
         (only-in "../util/event/event-bus.rkt" make-event-bus publish!)
         (only-in "../util/event/event.rkt" make-event)
         (only-in "../agent/blackboard.rkt"
                  make-blackboard
                  read-blackboard
                  blackboard-state?
                  blackboard-state-wave-status)
         "../agent/blackboard-subscriber.rkt")

;; Publish a wave event through a bus (same shape as the integration test).
(define (emit! bus ev-name payload)
  (void (publish! bus (make-event ev-name (current-inexact-milliseconds) "test-session" #f payload)))
  #t)

;; Emit a wave event through a bus and return whether the blackboard saw it.
(define (wave-visible? bb label)
  (define state (read-blackboard bb))
  (and (blackboard-state? state) (hash-has-key? (blackboard-state-wave-status state) label)))

(test-case "control: single subscription lifecycle unchanged"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (define sub-id (start-blackboard-subscriber! bus bb))
  (check-true (exact-nonnegative-integer? sub-id) "sanity: subscription id")
  (check-equal? (emit! bus 'gsd.wave.started (hash 'wave "C0")) #t)
  (check-true (wave-visible? bb "C0") "sanity: subscription delivers")
  (stop-blackboard-subscriber! bus)
  (check-equal? (emit! bus 'gsd.wave.started (hash 'wave "C1")) #t)
  (check-false (wave-visible? bb "C1") "no delivery after stop")
  (check-equal? (blackboard-subscription-entries) '() "registry empty after stop")
  ;; Idempotent stop.
  (check-not-exn (lambda () (stop-blackboard-subscriber!))))

(test-case "RED: stop must not orphan subscriptions on earlier buses"
  (define bus1 (make-event-bus))
  (define bus2 (make-event-bus))
  (define bb1 (make-blackboard))
  (define bb2 (make-blackboard))
  (start-blackboard-subscriber! bus1 bb1)
  (start-blackboard-subscriber! bus2 bb2)
  ;; Global stop must tear down EVERY registration the subscriber owns.
  (stop-blackboard-subscriber!)
  (check-equal? (emit! bus1 'gsd.wave.started (hash 'wave "O1")) #t)
  (check-equal? (emit! bus2 'gsd.wave.started (hash 'wave "O2")) #t)
  ;; RED: bb1 still receives events through its orphaned registration.
  (check-false (wave-visible? bb1 "O1") "earlier bus subscription must not survive a global stop")
  (check-false (wave-visible? bb2 "O2") "latest bus subscription must not survive a global stop"))

(test-case "independent buses: isolated delivery while both active"
  (define bus1 (make-event-bus))
  (define bus2 (make-event-bus))
  (define bb1 (make-blackboard))
  (define bb2 (make-blackboard))
  (start-blackboard-subscriber! bus1 bb1)
  (start-blackboard-subscriber! bus2 bb2)
  (check-equal? (emit! bus1 'gsd.wave.started (hash 'wave "I1")) #t)
  (check-true (wave-visible? bb1 "I1") "bus1 delivers to bb1")
  (check-false (wave-visible? bb2 "I1") "bus1 must not leak into bb2")
  (check-equal? (emit! bus2 'gsd.wave.started (hash 'wave "I2")) #t)
  (check-true (wave-visible? bb2 "I2") "bus2 delivers to bb2")
  (check-false (wave-visible? bb1 "I2") "bus2 must not leak into bb1")
  (stop-blackboard-subscriber! bus1)
  (stop-blackboard-subscriber! bus2)
  (check-equal? (blackboard-subscription-entries) '() "both stops drain the registry"))

(test-case "teardown ordering: stopping one bus preserves the other"
  (define bus1 (make-event-bus))
  (define bus2 (make-event-bus))
  (define bb1 (make-blackboard))
  (define bb2 (make-blackboard))
  (start-blackboard-subscriber! bus1 bb1)
  (start-blackboard-subscriber! bus2 bb2)
  (stop-blackboard-subscriber! bus1)
  (check-equal? (emit! bus1 'gsd.wave.started (hash 'wave "T1")) #t)
  (check-false (wave-visible? bb1 "T1") "targeted stop detaches its bus only")
  (check-equal? (emit! bus2 'gsd.wave.started (hash 'wave "T2")) #t)
  (check-true (wave-visible? bb2 "T2") "targeted stop must not cross-runtime cleanup the other bus")
  (stop-blackboard-subscriber! bus2)
  (check-equal? (blackboard-subscription-entries) '()))

(test-case "same bus registered twice: both registrations are owned"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (start-blackboard-subscriber! bus bb)
  (start-blackboard-subscriber! bus bb)
  (stop-blackboard-subscriber! bus)
  (check-equal? (emit! bus 'gsd.wave.started (hash 'wave "D1")) #t)
  (check-false (wave-visible? bb "D1") "no orphan registration may survive on a twice-subscribed bus")
  (check-equal? (blackboard-subscription-entries) '()))

(test-case "exceptional unwind ordering: stop-first-then-restart is clean"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (start-blackboard-subscriber! bus bb)
  (stop-blackboard-subscriber! bus)
  (start-blackboard-subscriber! bus bb)
  (check-equal? (emit! bus 'gsd.wave.started (hash 'wave "R1")) #t)
  (check-true (wave-visible? bb "R1") "restart delivers")
  (stop-blackboard-subscriber! bus)
  (check-equal? (blackboard-subscription-entries) '() "restart + stop drains fully"))

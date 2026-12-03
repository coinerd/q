#lang racket/base

;; @speed fast  ;; @suite runtime
;; @boundary integration

;; tests/test-blackboard-session-teardown.rkt — RKT-F2-R1 (#10097).
;; A real session close must detach only the blackboard subscription owned by
;; that session. A global stop (or a bus-wide stop) either kills sibling
;; sessions or leaves no way to target one of several registrations on a
;; shared bus. These fixtures use the real close-session! path on a shared
;; event bus, including both fork/shared-bus teardown orders.

(require rackunit
         racket/file
         (only-in "../util/event/event-bus.rkt" make-event-bus publish! subscribe!)
         (only-in "../util/event/event.rkt" make-event)
         (only-in "../agent/blackboard.rkt"
                  current-blackboard
                  make-blackboard
                  read-blackboard
                  blackboard-state-wave-status)
         (only-in "../agent/blackboard-subscriber.rkt"
                  start-blackboard-subscriber!
                  stop-blackboard-subscriber!
                  current-subscription)
         (only-in "../runtime/agent-session.rkt" close-session!)
         (only-in "helpers/session-fixture.rkt" make-test-session))

(define (emit-wave! bus label)
  (void (publish! bus
                  (make-event 'gsd.wave.started
                              (current-inexact-milliseconds)
                              "blackboard-teardown-test"
                              #f
                              (hasheq 'wave label)))))

(define (wave-visible? bb label)
  (define state (read-blackboard bb))
  (and state (hash-has-key? (blackboard-state-wave-status state) label)))

(define (close-in-blackboard-context! sess bb)
  (parameterize ([current-blackboard bb])
    (close-session! sess)))

(define (owned-entry-count)
  (length (or (unbox current-subscription) '())))

(test-case "RPC secondary close on a shared bus preserves the primary subscription"
  (define tmpdir (make-temporary-file "q-bb-rpc-~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (define bus (make-event-bus))
                  (define bb-primary (make-blackboard))
                  (define bb-secondary (make-blackboard))
                  (define primary (make-test-session #:event-bus bus #:dir (path->string tmpdir)))
                  (define secondary (make-test-session #:event-bus bus #:dir (path->string tmpdir)))
                  (define runtime-events (box 0))
                  (subscribe! bus
                              (lambda (_evt) (set-box! runtime-events (add1 (unbox runtime-events)))))
                  (start-blackboard-subscriber! bus bb-primary)
                  (start-blackboard-subscriber! bus bb-secondary)
                  (emit-wave! bus "rpc-before")
                  (check-true (wave-visible? bb-primary "rpc-before"))
                  (check-true (wave-visible? bb-secondary "rpc-before"))
                  ;; Real session close: only the secondary session's registration may go.
                  (close-in-blackboard-context! secondary bb-secondary)
                  (emit-wave! bus "rpc-after")
                  (check-false (wave-visible? bb-secondary "rpc-after")
                               "secondary subscription must be detached by its own close")
                  (check-true (wave-visible? bb-primary "rpc-after")
                              "primary subscription must survive a secondary session close")
                  (check-true (> (unbox runtime-events) 0)
                              "unrelated runtime-owned subscriber must survive blackboard teardown")
                  (check-equal? (owned-entry-count) 1 "exactly one blackboard registration remains")
                  (close-in-blackboard-context! primary bb-primary)
                  (stop-blackboard-subscriber!))
                (lambda () (delete-directory/files tmpdir #:must-exist? #f))))

;; Fork/shared-bus order driver: `first` closes before `second`, and the
;; surviving subscription is checked after each close.
(define (run-shared-bus-teardown-order! first-bb second-bb label dir)
  (define bus (make-event-bus))
  (define runtime-events (box 0))
  (subscribe! bus (lambda (_evt) (set-box! runtime-events (add1 (unbox runtime-events)))))
  (define first-session (make-test-session #:event-bus bus #:dir (path->string dir)))
  (define second-session (make-test-session #:event-bus bus #:dir (path->string dir)))
  (start-blackboard-subscriber! bus first-bb)
  (start-blackboard-subscriber! bus second-bb)
  (emit-wave! bus (string-append label "-before"))
  (check-true (wave-visible? first-bb (string-append label "-before")))
  (check-true (wave-visible? second-bb (string-append label "-before")))
  (close-in-blackboard-context! first-session first-bb)
  (emit-wave! bus (string-append label "-mid"))
  (check-false (wave-visible? first-bb (string-append label "-mid"))
               "first registration must be detached")
  (check-true (wave-visible? second-bb (string-append label "-mid"))
              "second registration must survive the first close")
  (close-in-blackboard-context! second-session second-bb)
  (emit-wave! bus (string-append label "-after"))
  (check-false (wave-visible? second-bb (string-append label "-after"))
               "second registration must be detached by its own close")
  (check-true (> (unbox runtime-events) 0)
              "unrelated runtime-owned subscriber must survive both closes")
  (check-equal? (owned-entry-count) 0 "no blackboard registration may be orphaned"))

(test-case "fork/shared-bus teardown: parent closes before fork"
  (define tmpdir (make-temporary-file "q-bb-fork-a-~a" 'directory))
  (dynamic-wind
   void
   (lambda () (run-shared-bus-teardown-order! (make-blackboard) (make-blackboard) "fork-a" tmpdir))
   (lambda () (delete-directory/files tmpdir #:must-exist? #f))))

(test-case "fork/shared-bus teardown: fork closes before parent"
  (define tmpdir (make-temporary-file "q-bb-fork-b-~a" 'directory))
  (dynamic-wind
   void
   (lambda () (run-shared-bus-teardown-order! (make-blackboard) (make-blackboard) "fork-b" tmpdir))
   (lambda () (delete-directory/files tmpdir #:must-exist? #f))))

(test-case "control: ordinary single-session close still detaches its subscription"
  (define tmpdir (make-temporary-file "q-bb-single-~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (define bus (make-event-bus))
                  (define bb (make-blackboard))
                  (define sess (make-test-session #:event-bus bus #:dir (path->string tmpdir)))
                  (start-blackboard-subscriber! bus bb)
                  (close-in-blackboard-context! sess bb)
                  (emit-wave! bus "single-after")
                  (check-false (wave-visible? bb "single-after"))
                  (check-equal? (owned-entry-count) 0))
                (lambda () (delete-directory/files tmpdir #:must-exist? #f))))

;; R2 (#10097) consumer inventory (grep at base e9f664f53): `current-subscription`
;; is imported by tests/test-blackboard-{integration,lifecycle,deployment-gate,
;; subscription-ownership,session-teardown}.rkt only, all of which unbox or
;; set-box! it. No production module imports it; encapsulation is deferred.
(test-case "R2 characterization: raw subscription box stays mutable and pair-shaped"
  (stop-blackboard-subscriber!)
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (define sub-id (start-blackboard-subscriber! bus bb))
  (define entries (unbox current-subscription))
  (check-equal? (length entries) 1)
  (check-equal? (caar entries) sub-id)
  (check-eq? (cdar entries) bus)
  (set-box! current-subscription #f)
  (check-false (unbox current-subscription))
  (stop-blackboard-subscriber!))

#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary integration

;; RKT-F2-R1 (v1.01.04 follow-up): zero-argument global-stop compatibility.
;;
;; RED at baseline dfc248609: a zero-argument stop drains only unowned
;; registrations, so an owner-registered session subscription survives
;; (2 -> 1). This fixture uses real session objects and the real
;; close-session! owner path for the independent owner-local control.

(require rackunit
         racket/file
         (only-in "../util/event/event-bus.rkt" make-event-bus publish!)
         (only-in "../util/event/event.rkt" make-event)
         (only-in "../agent/blackboard.rkt"
                  make-blackboard
                  read-blackboard
                  blackboard-state-wave-status)
         (only-in "../agent/blackboard-subscriber.rkt"
                  start-blackboard-subscriber!
                  stop-blackboard-subscriber!
                  stop-blackboard-subscription!
                  stop-blackboard-session-subscription!
                  blackboard-subscription-entries
                  blackboard-subscription-owners)
         (only-in "../runtime/agent-session.rkt" close-session! session-id)
         (only-in "helpers/session-fixture.rkt" make-test-session))

(define (emit-wave! bus label)
  (void (publish! bus
                  (make-event 'gsd.wave.started
                              (current-inexact-milliseconds)
                              "blackboard-global-stop"
                              #f
                              (hasheq 'wave label)))))

(define (wave-visible? bb label)
  (define state (read-blackboard bb))
  (and state (hash-has-key? (blackboard-state-wave-status state) label)))

(define (entry-count)
  (length (or (blackboard-subscription-entries) '())))

;; Isolation works before and after the compatibility restore: release every
;; owner-scoped entry first, then drain any unowned entries.
(define (isolate-registry!)
  (for ([owner (in-list (blackboard-subscription-owners))])
    (stop-blackboard-session-subscription! owner))
  (stop-blackboard-subscriber!))

(define (with-temp-dir proc)
  (define dir (make-temporary-file "q-bb-global-~a" 'directory))
  (dynamic-wind void
                (lambda () (proc dir))
                (lambda () (delete-directory/files dir #:must-exist? #f))))

(test-case "zero-argument global stop drains owned and unowned registrations"
  (with-temp-dir
   (lambda (dir)
     (dynamic-wind
      isolate-registry!
      (lambda ()
        (define bus (make-event-bus))
        (define owned-bb (make-blackboard))
        (define other-owned-bb (make-blackboard))
        (define unowned-bb (make-blackboard))
        (define first (make-test-session #:event-bus bus #:dir (path->string dir)))
        (define second (make-test-session #:event-bus bus #:dir (path->string dir)))
        (start-blackboard-subscriber! bus owned-bb #:owner (session-id first) #:reset? #f)
        (start-blackboard-subscriber! bus other-owned-bb #:owner (session-id second) #:reset? #f)
        (start-blackboard-subscriber! bus unowned-bb #:reset? #f)
        (check-equal? (entry-count) 3 "fixture must create owned and unowned registrations")
        (emit-wave! bus "global-before")
        (check-true (wave-visible? owned-bb "global-before"))
        (stop-blackboard-subscriber!)
        (check-equal? (entry-count) 0 "global stop must drain every registration: 3 -> 0")
        (emit-wave! bus "global-after")
        (check-false (wave-visible? owned-bb "global-after")
                     "session-owned registration must be detached by global stop")
        (check-false (wave-visible? other-owned-bb "global-after"))
        (check-false (wave-visible? unowned-bb "global-after")))
      (lambda () (isolate-registry!))))))

(test-case "owner-local session close leaves a surviving session registration active"
  (with-temp-dir
   (lambda (dir)
     (dynamic-wind
      isolate-registry!
      (lambda ()
        (define bus (make-event-bus))
        (define first-bb (make-blackboard))
        (define second-bb (make-blackboard))
        (define first (make-test-session #:event-bus bus #:dir (path->string dir)))
        (define second (make-test-session #:event-bus bus #:dir (path->string dir)))
        (start-blackboard-subscriber! bus first-bb #:owner (session-id first) #:reset? #f)
        (start-blackboard-subscriber! bus second-bb #:owner (session-id second) #:reset? #f)
        (check-equal? (entry-count) 2)
        ;; Owner-local teardown: only the closed session's registration goes.
        (close-session! second)
        (check-equal? (entry-count) 1)
        (emit-wave! bus "owner-after-close")
        (check-false (wave-visible? second-bb "owner-after-close"))
        (check-true (wave-visible? first-bb "owner-after-close")
                    "surviving session must keep its owner-local registration")
        ;; A bus-targeted legacy stop must not bypass owner ownership.
        (stop-blackboard-subscriber! bus)
        (check-equal? (entry-count) 1 "bus-targeted stop must preserve the owner registration")
        (emit-wave! bus "owner-after-bus-stop")
        (check-true (wave-visible? first-bb "owner-after-bus-stop"))
        (close-session! first)
        (check-equal? (entry-count) 0))
      (lambda () (isolate-registry!))))))

(test-case "control: global stop is idempotent after owner teardown"
  (with-temp-dir (lambda (dir)
                   (isolate-registry!)
                   (define bus (make-event-bus))
                   (define bb (make-blackboard))
                   (define session (make-test-session #:event-bus bus #:dir (path->string dir)))
                   (start-blackboard-subscriber! bus bb #:owner (session-id session) #:reset? #f)
                   (close-session! session)
                   (check-equal? (entry-count) 0)
                   (check-not-exn (lambda () (stop-blackboard-subscriber!)))
                   (check-equal? (entry-count) 0))))

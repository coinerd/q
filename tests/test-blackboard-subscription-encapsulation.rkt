#lang racket/base

;; @suite extensions
;; @speed fast
;; @boundary integration
;; RKT-F2-R2 (#10131): the raw mutable subscription registry is not public.
;; Session-owned registrations cannot be detached through legacy teardown
;; APIs; only the matching owner operation may release them.

(require rackunit
         racket/runtime-path
         "../agent/blackboard-subscriber.rkt"
         "../agent/blackboard.rkt"
         "../util/event/event-bus.rkt")

(define-runtime-path subscriber-module "../agent/blackboard-subscriber.rkt")

(define (try-dynamic-require name)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (dynamic-require subscriber-module name)))

(define (entry-count)
  (define entries (try-dynamic-require 'blackboard-subscription-entries))
  (if entries
      (length (entries))
      -1))

(test-case "raw mutable subscription box is no longer exported"
  (check-false (try-dynamic-require 'current-subscription)
               "the mutable box must not be part of the public API"))

(test-case "read-only registry accessor emits an immutable snapshot"
  (define entries-provider (try-dynamic-require 'blackboard-subscription-entries))
  (check-true (procedure? entries-provider))
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (dynamic-wind void
                (lambda ()
                  (start-blackboard-subscriber! bus bb #:owner 'encap-snapshot #:reset? #f)
                  (define entries (entries-provider))
                  (check-true (list? entries))
                  (check-equal? (length entries) 1)
                  (check-false (eq? entries (entries-provider))
                               "each read returns a separate snapshot"))
                (lambda () (stop-blackboard-session-subscription! 'encap-snapshot))))

(test-case "owner-local legacy teardown cannot detach a session-owned registration"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (dynamic-wind void
                (lambda ()
                  (start-blackboard-subscriber! bus bb #:owner 'encap-owner #:reset? #f)
                  (check-equal? (entry-count) 1)
                  (stop-blackboard-subscription! bb)
                  (check-equal? (entry-count) 1 "exact-blackboard teardown bypassed owner")
                  (stop-blackboard-subscriber! bus)
                  (check-equal? (entry-count) 1 "bus teardown bypassed owner")
                  (stop-blackboard-session-subscription! 'encap-owner)
                  (check-equal? (entry-count) 0))
                (lambda ()
                  (stop-blackboard-session-subscription! 'encap-owner)
                  (stop-blackboard-subscriber!))))

(test-case "zero-argument global stop drains session-owned registrations"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (dynamic-wind void
                (lambda ()
                  (start-blackboard-subscriber! bus bb #:owner 'encap-global-owner #:reset? #f)
                  (check-equal? (entry-count) 1)
                  (stop-blackboard-subscriber!)
                  (check-equal? (entry-count) 0 "global stop must preserve baseline compatibility"))
                (lambda ()
                  (stop-blackboard-session-subscription! 'encap-global-owner)
                  (stop-blackboard-subscriber!))))

(test-case "legacy unowned registrations keep their bounded teardown contract"
  (define bus (make-event-bus))
  (define bb (make-blackboard))
  (start-blackboard-subscriber! bus bb)
  (check-equal? (entry-count) 1)
  (stop-blackboard-subscription! bb)
  (check-equal? (entry-count) 0)
  (start-blackboard-subscriber! bus bb)
  (check-equal? (entry-count) 1)
  (stop-blackboard-subscriber! bus)
  (check-equal? (entry-count) 0))

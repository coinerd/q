#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary unit

;; RKT-F2-R2 (v1.01.04 follow-up): the mutable blackboard container must not
;; be part of the public API. RED at baseline dfc248609: direct set-box! via
;; blackboard-container-box bypasses the owner operations and forges state.

(require rackunit
         racket/runtime-path
         "../agent/blackboard.rkt")

(define-runtime-path blackboard-module "../agent/blackboard.rkt")

(define (try-dynamic-require name)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (dynamic-require blackboard-module name)))

(test-case "raw mutable container exports are unavailable to external code"
  (check-false (try-dynamic-require 'blackboard-container-box) "raw mutable box must not be exported")
  (check-false (try-dynamic-require 'blackboard-container-semaphore)
               "raw semaphore must not be exported"))

(test-case "baseline direct set-box! bypass is rejected by the public surface"
  (define box-provider (try-dynamic-require 'blackboard-container-box))
  (when box-provider
    (define bb (make-blackboard))
    (set-box! (box-provider bb)
              (struct-copy blackboard-state (read-blackboard bb) [last-updated 999999]))
    (check-equal? (blackboard-state-last-updated (read-blackboard bb))
                  999999
                  "RED: external code bypassed the owner operations")))

(test-case "positive control: owner operations still read, update, touch and reset"
  (define bb (make-blackboard))
  (check-equal? (read-blackboard bb) empty-blackboard)
  (define updated
    (update-blackboard! (lambda (state)
                          (struct-copy blackboard-state state [wave-status (hash "W1" 'done)]))
                        bb))
  (check-equal? (hash-ref (blackboard-state-wave-status (read-blackboard bb)) "W1") 'done)
  (define touched (touch-blackboard updated))
  (check-true (<= 0 (blackboard-state-last-updated touched)))
  (reset-blackboard! bb)
  (check-equal? (blackboard-state-wave-status (read-blackboard bb)) (hash)))

#lang racket/base

;; @speed fast  ;; @suite runtime
;; @boundary unit

;; BOUNDARY: integration

;; tests/test-iteration-loop-state.rkt — Loop-state struct tests (v0.29.16 W0)

(require rackunit
         rackunit/text-ui
         "../agent/iteration/loop-state.rkt"
         "../util/event/event-bus.rkt"
         (only-in "../util/message/protocol-types.rkt" make-message make-text-part)
         racket/set)

(define (test-ctx id)
  (list (make-message id #f 'user 'text (list (make-text-part id)) #f #f)))

(define suite
  (test-suite "loop-state structs"

    (test-case "make-initial-counters produces correct defaults"
      (define c (make-initial-counters))
      (check-equal? (loop-counters-iteration c) 0)
      (check-equal? (loop-counters-consecutive-tool-count c) 0)
      (check-equal? (loop-counters-seen-paths c) '())
      (check-equal? (loop-counters-intent-retry-count c) 0)
      (check-equal? (loop-counters-consecutive-error-count c) 0)
      (check-equal? (loop-counters-recent-tool-names c) '())
      (check-equal? (loop-counters-explore-count c) 0)
      (check-equal? (loop-counters-implement-count c) 0)
      (check-equal? (loop-counters-stall-retry-count c) 0)
      (check-equal? (loop-counters-recent-error-classes c) '())
      (check-false (loop-counters-last-corrected-error-class c)))

    (test-case "loop-counters accessor round-trip"
      (define c
        (loop-counters 5
                       3
                       '("a" "b")
                       '("x.rkt")
                       2
                       1
                       '("read" "write")
                       4
                       7
                       6
                       '("file-not-found")
                       "file-not-found"))
      (check-equal? (loop-counters-iteration c) 5)
      (check-equal? (loop-counters-consecutive-tool-count c) 3)
      (check-equal? (loop-counters-seen-paths c) '("a" "b"))
      (check-equal? (loop-counters-edited-paths c) '("x.rkt"))
      (check-equal? (loop-counters-intent-retry-count c) 2)
      (check-equal? (loop-counters-consecutive-error-count c) 1)
      ;; W4 (current milestone): entries may be (name argument-digest) pairs; compare names.
      (check-equal? (map (lambda (e)
                           (if (pair? e)
                               (car e)
                               e))
                         (loop-counters-recent-tool-names c))
                    '("read" "write"))
      (check-equal? (loop-counters-explore-count c) 4)
      (check-equal? (loop-counters-implement-count c) 7)
      (check-equal? (loop-counters-stall-retry-count c) 6)
      (check-equal? (loop-counters-recent-error-classes c) '("file-not-found"))
      (check-equal? (loop-counters-last-corrected-error-class c) "file-not-found"))

    (test-case "loop-infra accessor round-trip"
      (define infra
        (loop-infra (test-ctx "ctx")
                    #f
                    #f
                    (make-event-bus)
                    "sid-1"
                    "/tmp/log"
                    #f))
      (check-equal? (loop-infra-ctx infra)
                    (test-ctx "ctx"))
      (check-false (loop-infra-ext-reg infra))
      (check-false (loop-infra-reg infra))
      (check-true (event-bus? (loop-infra-bus infra)))
      (check-equal? (loop-infra-session-id infra) "sid-1")
      (check-equal? (loop-infra-log-path infra) "/tmp/log")
      (check-false (loop-infra-token infra)))

    (test-case "loop-counters is transparent"
      (define c (loop-counters 1 2 '() '() 0 0 '() 0 0 0 '() #f))
      (check-true (loop-counters? c))
      (check-false (loop-counters? 42)))

    (test-case "loop-infra is transparent"
      (define infra
        (loop-infra (test-ctx "a")
                    #f
                    #f
                    (make-event-bus)
                    "s"
                    "/tmp"
                    #f))
      (check-true (loop-infra? infra))
      (check-false (loop-infra? 'not-infra)))

    (test-case "struct-copy loop-counters"
      (define c (make-initial-counters))
      (define c2 (struct-copy loop-counters c [iteration 10]))
      (check-equal? (loop-counters-iteration c2) 10)
      (check-equal? (loop-counters-consecutive-tool-count c2) 0))

    (test-case "struct-copy loop-infra"
      (define infra
        (loop-infra (test-ctx "ctx")
                    #f
                    #f
                    (make-event-bus)
                    "sid"
                    "/log"
                    #f))
      (define infra2 (struct-copy loop-infra infra [session-id "sid-2"]))
      (check-equal? (loop-infra-session-id infra2) "sid-2")
      (check-equal? (loop-infra-ctx infra2)
                    (test-ctx "ctx")))))

(module+ main
  (run-tests suite))

#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit
;; v1.03.06 W3 (#10308): seam-resolution probe tests.
;; The historical A3 defect is reconstructed here as a regression assertion:
;; flags written into a session-config STRUCT must resolve at the dict-aware
;; seams; a hash-only resolver would have left them Configured-but-not-Resolved.

(require rackunit
         rackunit/text-ui
         "../benchmarks/eval/activation-probe.rkt"
         "../runtime/session/session-config.rkt")

(define activation-suite
  (test-suite "activation seam-resolution probe"

    (test-case "probe covers C1-C9 with bounded records"
      (define records (probe-activation (hasheq)))
      (check-equal? (length records) 9)
      (check-equal? (map (lambda (r) (hash-ref r 'id)) records)
                    '("C1" "C2" "C3" "C4" "C5" "C6" "C7" "C8" "C9"))
      (for ([r (in-list records)])
        (check-true (hash-has-key? r 'configured?))
        (check-true (hash-has-key? r 'resolved?))
        (check-true (hash-has-key? r 'reached))
        (check-true (hash-has-key? r 'exercised))
        (check-true (hash-has-key? r 'benefit))
        (check-equal? (hash-ref r 'evidence-class) "observational")))

    (test-case "all v103 flags default off"
      (for ([k (in-list v103-activation-flag-keys)])
        (check-false (resolve-capability (hasheq)
                                         (for/first ([id (in-list capability-ids)]
                                                     #:when (eq? (hash-ref capability-flag-key id) k))
                                           id)))))

    (test-case "hash config: explicit key resolves"
      (check-true (resolve-capability (hasheq 'task-ledger-enabled? #t) 'C1)))

    (test-case "struct config: explicit key resolves (A3 reconstruction)"
      (define cfg (hash->session-config (hasheq 'task-ledger-enabled? #t)))
      (check-true (resolve-capability cfg 'C1)))

    (test-case "C6 records absent production installer regardless of flag"
      (define r (capability-exercise-record (hasheq 'contribution-acceptance-enabled? #t) 'C6))
      (check-true (hash-ref r 'resolved?))
      (check-false (hash-ref r 'reached))
      (check-equal? (hash-ref r 'observable) "none-reachable"))

    (test-case "demonstrated benefit stays missing/partial for C1-C4"
      (for ([id (in-list '(C1 C2 C3 C4))])
        (check-equal? (hash-ref (capability-exercise-record (hasheq) id) 'benefit) "missing")))))

(run-tests activation-suite)

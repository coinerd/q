#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit
;; v1.03.06 W2 (#10307): economy harness deterministic invariants.

(require rackunit
         rackunit/text-ui
         "../benchmarks/eval/working-set-economy.rkt")

(define economy-suite
  (test-suite "working-set economy harness"
    (test-case "harness emits deterministic-fixture evidence class"
      (check-equal? economy-evidence-class 'deterministic-fixture))
    (test-case "ceiling and re-derivation estimates are stable"
      (define a (run-economy-probe))
      (define b (run-economy-probe))
      (check-equal? (hash-ref a 'ceiling) (hash-ref b 'ceiling))
      (check-equal? (hash-ref a 'rederivation-50-files-estimate) 25000)
      (check-equal? (hash-ref a 'entries-after-reset) 0)
      (define cs (hash-ref a 'ceilings))
      (check-equal? (length cs) 3)
      (check-equal? (hash-ref (first cs) 'entries) 5)
      (check-equal? (hash-ref (second cs) 'entries) 16)
      (check-equal? (hash-ref (third cs) 'token-estimate) 8000))))

(run-tests economy-suite)

#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; W4/W5 qualification: invariants hold offline and blockers stay explicit.

(require rackunit
         rackunit/text-ui
         json
         (only-in "../util/version.rkt" q-version)
         "../benchmarks/eval/v10307-preflight.rkt")

(define gates-tests
  (test-suite "qualification gates"
    (test-case "blocking offline suites are declared"
      (check-equal? (length qualification-gates) 6)
      (for ([g (in-list qualification-gates)])
        (check-true (hash-ref g 'blocking?))
        (check-true (string? (hash-ref g 'command)))))
    (test-case "record contains no false success claims"
      (define record (qualification-record))
      (check-equal? (hash-ref record 'evidence-class) "deterministic-fixture")
      (check-equal? (hash-ref record 'baseline-commit) "545540b8a023fba7ffa6536da60b99801870b57b")
      (check-equal? (hash-ref record 'milestone) 924)
      (check-equal? (hash-ref record 'live-calls) 0)
      (check-false (hash-ref record 'defaults-promoted?))
      (check-false (hash-ref record 'capability-activated?))
      (check-false (hash-ref record 'published?))
      (check-equal? (hash-ref record 'campaign-runs) 24)
      (check-equal? (length (hash-ref record 'blockers)) 3))))

(define checks-tests
  (test-suite "offline invariant checks"
    (test-case "all protective invariants pass offline"
      (define checks (offline-qualification-checks))
      (for ([key '(activation-defaults-preserved? live-provider-closed?
                                                  evidence-classes-disjoint?
                                                  campaign-plan-caps-valid?
                                                  backend-verification-ok?
                                                  workload-matrix-frozen?)])
        (check-true (hash-ref checks key) (symbol->string key))))))

(run-tests (test-suite (format "v~a qualification" q-version)
             gates-tests
             checks-tests))

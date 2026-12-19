#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; W2 qualification of the frozen workload/exercise definitions. No provider.

(require rackunit
         rackunit/text-ui
         racket/file
         (only-in "../util/version.rkt" q-version)
         "../benchmarks/eval/v10307-workloads.rkt"
         "../benchmarks/eval/activation-probe.rkt")

(define structure-tests
  (test-suite "frozen workload matrix"
    (test-case "six workloads and six comparison kinds are frozen"
      (check-equal? (length workload-definitions) 6)
      (check-equal? (length comparison-workloads) 6)
      (check-equal? (map (lambda (w) (hash-ref w 'workload-id)) workload-definitions)
                    '(W-BF W-FI W-RF W-IR W-LC W-TS)))
    (test-case "every comparison names a workload, oracle and optional flag"
      (for ([c (in-list comparison-workloads)])
        (check-true (hash? (workload-by-id (hash-ref c 'workload-id))))
        (check-true (symbol? (hash-ref c 'oracle)))
        (check-true (or (symbol? (hash-ref c 'flag-key #f)) (not (hash-ref c 'flag-key #f))))))
    (test-case "C4 is only measured with C2 enabled"
      (define c4 (comparison-by-id 'C4C2))
      (check-eq? (hash-ref c4 'requires-capability) 'C2)
      (check-equal? (hash-ref c4 'flag-key) 'memory-staleness-filter-enabled?))
    (test-case "flag-less comparisons retain a feature-off baseline"
      (for ([id (in-list '(RWC NTG))])
        (define c (comparison-by-id id))
        (check-false (hash-ref c 'flag-key #f))
        (check-true (hash-ref (workload-by-id (hash-ref c 'workload-id)) 'feature-off-baseline?))))))

(define oracle-tests
  (test-suite "independent oracle and exercise evidence"
    (test-case "oracle rejects an empty workspace and unknown workload"
      (define d (make-temporary-file "q-oracle~a" 'directory))
      (dynamic-wind void
                    (lambda () (check-false (workload-oracle-pass? 'W-BF d)))
                    (lambda () (delete-directory/files d)))
      (check-exn exn:fail? (lambda () (workload-oracle-pass? 'W-NOPE d))))
    (test-case "flag-gated positive evidence requires resolution and exercise"
      (define config (hasheq 'task-ledger-enabled? #t))
      (define ev
        (workload-exercise-evidence (comparison-by-id 'C1) config (hasheq 'exercise-observed? #t)))
      (check-equal? (hash-ref ev 'evidence-class) 'deterministic-fixture)
      (check-true (hash-ref ev 'resolved?))
      (check-true (hash-ref ev 'positive-evidence?))
      (check-false (hash-ref (workload-exercise-evidence (comparison-by-id 'C1)
                                                         (hasheq 'task-ledger-enabled? #f)
                                                         (hasheq 'exercise-observed? #t))
                             'positive-evidence?))
      (check-false (hash-ref (workload-exercise-evidence (comparison-by-id 'C1)
                                                         config
                                                         (hasheq 'exercise-observed? #f))
                             'positive-evidence?)))
    (test-case "flag-less evidence needs only observed exercise"
      (define ev
        (workload-exercise-evidence (comparison-by-id 'NTG) (hash) (hasheq 'exercise-observed? #t)))
      (check-false (hash-ref ev 'resolved?))
      (check-true (hash-ref ev 'positive-evidence?)))
    (test-case "missing exercise field fails closed"
      (check-exn exn:fail?
                 (lambda () (workload-exercise-evidence (comparison-by-id 'C1) (hash) (hash)))))))

(run-tests (test-suite (format "v~a workloads" q-version)
             structure-tests
             oracle-tests))

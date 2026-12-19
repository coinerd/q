#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; W2/W3 qualification: frozen plan, caps, paired offline execution and
;; journal recovery. No live provider and no producer override on dispatch.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/list
         json
         (only-in "../benchmarks/mission/provider.rkt" make-scripted-provider scripted-provider-impl)
         (only-in "../benchmarks/mission/missions.rkt" mission-spec-script)
         (only-in "../benchmarks/eval/coding.rkt" current-coding-price-table behavioral-coding-task)
         (only-in "../benchmarks/eval/real-provider.rkt" run-controlled-coding-task)
         (only-in "../util/version.rkt" q-version)
         "../benchmarks/eval/v10307-campaign.rkt"
         "../benchmarks/eval/v10307-workloads.rkt")

(define plan-tests
  (test-suite "frozen campaign plan"
    (test-case "24 runs with A/B/C stages and AB/BA counterbalancing"
      (check-equal? (length campaign-plan) 24)
      (check-equal? (length (stage-runs 'A)) 4)
      (check-equal? (length (stage-runs 'B)) 4)
      (check-equal? (length (stage-runs 'C)) 16)
      (for ([r (in-list campaign-plan)])
        (check-equal? (hash-ref r 'thinking) "low")
        (check-true (string? (hash-ref r 'workspace-key)))
        (check-equal? (hash-ref r 'order) (if (= (hash-ref r 'replicate) 1) 'AB 'BA))))
    (test-case "Stage A is four C1-only interrupted-task runs B T T B; RWC is Stage B"
      (define a (stage-runs 'A))
      (check-equal? (length a) 4)
      (for ([r (in-list a)])
        (check-equal? (hash-ref r 'comparison-id) 'C1)
        (check-equal? (hash-ref r 'workload-id) 'W-BF))
      (check-equal? (map (lambda (r) (hash-ref r 'arm)) a) '(B T T B))
      (check-equal? (map (lambda (r) (hash-ref r 'replicate)) a) '(1 1 2 2))
      (check-false (for/or ([r (in-list a)])
                     (eq? (hash-ref r 'comparison-id) 'RWC)))
      (check-true (for/or ([r (in-list (stage-runs 'B))])
                    (eq? (hash-ref r 'comparison-id) 'RWC))))
    (test-case "plan caps accept the frozen plan"
      (check-not-exn (lambda () (check-plan-caps!))))
    (test-case "tampered plan fails closed on caps"
      (check-exn exn:fail? (lambda () (check-plan-caps! (take campaign-plan 23)))))
    (test-case "totals preserve subscription/token/request/time ceilings"
      (check-equal? (hash-ref plan-totals 'runs) 24)
      (check-equal? (hash-ref plan-totals 'tokens) 2400000)
      (check-equal? (hash-ref plan-totals 'requests) 360)
      (check-equal? (hash-ref plan-totals 'elapsed-ms) 10800000))))

(define here (path->directory-path (simple-form-path (current-directory))))
(define repo
  (if (directory-exists? (build-path here "benchmarks"))
      here
      (simplify-path (build-path here ".."))))

(define (scripted-builder name)
  (lambda (_arm-cfg)
    (lambda (spec project _sessions)
      (scripted-provider-impl (make-scripted-provider ((mission-spec-script spec) project)
                                                      #:name name)))))

(define paired-tests
  (test-suite "paired offline comparison"
    (test-case "both arms are accounted through the existing journal"
      (define root (make-temporary-file "q-v10307-pair~a" 'directory))
      (file-or-directory-permissions root #o700)
      (dynamic-wind
       void
       (lambda ()
         (parameterize ([current-coding-price-table (hash "glm-5.3-flash" (cons 1.0 2.0))])
           (define result
             (call-with-offline-comparison
              root
              (comparison-by-id 'C1)
              (lambda (arm cfg make-producer)
                (define rec
                  (run-controlled-coding-task (behavioral-coding-task 'bug-fix)
                                              0
                                              cfg
                                              (make-producer void)
                                              #:repo-dir repo))
                (hasheq 'arm
                        (symbol->string arm)
                        'verified
                        (hash-ref rec 'verified-completion?)
                        'economy
                        (hash-ref rec 'economy)))))
           (check-equal? (hash-ref result 'evidence-class) "deterministic-fixture")
           (check-true (hash-ref result 'paired?))
           (check-true (hash-ref result 'counterbalanced?))
           (check-equal? (map (lambda (r) (hash-ref r 'arm)) (hash-ref result 'arms)) '("B" "T"))
           (check-equal? (hash-ref result 'unresolved) 0)))
       (lambda () (delete-directory/files root))))))

(define recovery-tests
  (test-suite "journal recovery"
    (test-case "interruption, restart and partial results are recorded offline"
      (define r (offline-recovery-demo))
      (check-equal? (hash-ref r 'evidence-class) "deterministic-fixture")
      (for ([key '(interrupted? restarted? accounting-recovered? partial-results-preserved?)])
        (check-true (hash-ref r key) (symbol->string key))))))

(run-tests (test-suite (format "v~a campaign" q-version)
             plan-tests
             paired-tests
             recovery-tests))

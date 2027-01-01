#lang racket

;; @covers benchmarks/eval/real-provider.rkt
;; @covers benchmarks/eval/v10313-workloads.rkt
;; @covers benchmarks/eval/v10311-offline-evaluation.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require rackunit
         (only-in "../benchmarks/eval/campaign-sites.rkt" current-record-failure)
         (submod "../benchmarks/eval/campaign-sites.rkt" test-support)
         (only-in "../benchmarks/eval/coding.rkt" behavioral-coding-task)
         "../benchmarks/eval/real-provider.rkt"
         "../benchmarks/eval/v10313-workloads.rkt"
         "../benchmarks/eval/v10311-offline-evaluation.rkt")

;; Exercise the actual record builder without constructing a provider.
(require (only-in (submod "../benchmarks/eval/real-provider.rkt" test-support)
                  [build-controlled-record build-record]))

(define fixture
  (make-controlled-config #:authorized? #t
                          #:evidence-class 'deterministic-fixture
                          #:identity (make-controlled-identity #:requested-provider "fixture"
                                                               #:effective-provider "fixture"
                                                               #:requested-model "fixture"
                                                               #:effective-model "fixture"
                                                               #:requested-reasoning "fixed"
                                                               #:effective-reasoning "fixed")
                          #:ceilings (make-controlled-ceilings #:input-tokens 1
                                                               #:output-tokens 1
                                                               #:provider-quota 1
                                                               #:retries 0
                                                               #:wall-ms 1)))

(test-case "capture typed producer failure before secondary evidence assembly"
  (define e (exn:fail:controlled-run "fixture" (current-continuation-marks) 'accounting #f))
  (define captured (box #f))
  (parameterize ([current-record-failure captured]
                 [current-monetary-accounting? #f]
                 [current-site-hook (lambda (site)
                                      (when (eq? site 'evidence-assembly)
                                        (error 'fixture "assembly")))])
    (check-exn #rx"assembly"
               (lambda ()
                 (run-controlled-coding-task (behavioral-coding-task 'r13-recovery)
                                             0
                                             fixture
                                             (lambda (_a _b _c) (raise e)))))
    (check-eq? (unbox captured) e)))

(define (record id checks [infra? #f])
  (define dir (make-temporary-file "recovery~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (parameterize ([current-monetary-accounting? #f])
                    (build-record (behavioral-coding-task id)
                                  0
                                  fixture
                                  (hasheq 'status 'ok)
                                  dir
                                  '()
                                  (hasheq 'input-tokens
                                          (lambda () 0)
                                          'output-tokens
                                          (lambda () 0)
                                          'call-records
                                          (lambda () '())
                                          'retries
                                          (lambda () 0)
                                          'failure
                                          (lambda () infra?))
                                  checks
                                  #f)))
                (lambda () (delete-directory/files dir))))

(define (verdict label [result 'pass])
  (hasheq 'label label 'source 'behavior-v2 'result result 'ok? (eq? result 'pass)))
(define good (map verdict (v10313-subgoal-labels 'r13-recovery)))
(define first-check (car good))
(define partial (cdr good))
(define failed (cons (verdict 'r13-pr-clean-preserved 'fail) partial))

(define (check-record rec expected)
  (check-equal? (hash-ref rec 'recovery-success?) (equal? expected "success"))
  (check-equal? (hash-ref rec 'recovery-status #f) expected))

(test-case "the real interrupted-state oracle accepts alternatives and rejects partial or marker-only work"
  (define dir (make-temporary-file "oracle~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (for ([variant (append (v10313-valid-alternatives 'r13-recovery)
                                         (v10313-negative-controls 'r13-recovery))]
                        [expected '("success" "failure" "failure")])
                    (for ([turn (cdr variant)])
                      (define path (build-path dir (car turn)))
                      (make-parent-directory* path)
                      (display-to-file (cadr turn) path #:exists 'replace))
                    (check-record (record 'r13-recovery (v10313-behavioral-results 'r13-recovery dir))
                                  expected)))
                (lambda () (delete-directory/files dir))))

(test-case "every trusted recovery subgoal is required, independent of order and agent claim"
  (check-record (record 'r13-recovery (reverse good)) "success")
  (for ([row good])
    (check-record (record 'r13-recovery
                          (cons (verdict (hash-ref row 'label) 'fail) (remove row good)))
                  "failure")))

(test-case "invalid or incomplete evidence is unavailable, not a measured failure"
  (check-record (record 'r13-recovery good #t) "unavailable")
  (for ([rows (list '()
                    partial
                    (cons first-check good)
                    (cons (second good) partial)
                    (cons (verdict 'r13-recovery) partial)
                    (cons (verdict 'r13-pr-clean-preserved 'unavailable) partial)
                    (cons (hash-remove first-check 'result) partial)
                    (cons (hash-set first-check 'ok? #f) partial)
                    (cons (hash-set first-check 'source 'agent) partial)
                    (cons (hash-set first-check 'result 'unknown) partial))])
    (check-record (record 'r13-recovery rows) "unavailable")))

(test-case "other R13 completions do not measure recovery"
  (for ([id '(r13-debug r13-multi-file r13-tool-families)])
    (check-record (record id (map verdict (v10313-subgoal-labels id))) "not-applicable")))

(define (sealed status rows [task "r13-recovery"])
  (hasheq 'task
          task
          'recovery-status
          status
          'recovery-success?
          (equal? status "success")
          'infra-failure?
          #f
          'economy
          (hasheq 'checks
                  (for/list ([row rows])
                    (hasheq 'label
                            (symbol->string (hash-ref row 'label))
                            'result
                            (symbol->string (hash-ref row 'result)))))))
(define win (sealed "success" good))
(define loss (sealed "failure" failed))
(define unrelated
  (sealed "not-applicable" (map verdict (v10313-subgoal-labels 'r13-debug)) "r13-debug"))
(define (metrics . runs)
  (research-metrics-from-records runs))
(define (check-counts m successes failures status)
  (for ([k '(recovery-success-runs recovery-failure-runs)]
        [v (list successes failures)])
    (check-equal? (hash-ref m k 'missing) v)
    (check-equal? (hash-ref (hash-ref m 'research-metric-statuses) k #f) status)))

(test-case "sealed task recovery status survives run, pair and campaign reporting"
  (define run
    (run-evaluation #:entry (hasheq 'workload "r13-recovery") #:record win #:ledger-key "B"))
  (check-equal? (hash-ref run 'recovery-status #f) "success")
  (check-counts (metrics loss) 0 1 "directly-measured")
  (check-counts (metrics unrelated) #f #f "not-applicable")
  (check-counts (aggregate-research-metrics (list (metrics unrelated)) 1 0) #f #f "not-applicable")
  (check-counts (aggregate-research-metrics (list (metrics win loss) (metrics unrelated)) 2 0)
                1
                1
                "directly-measured"))

(test-case "no historical backfill or fabricated counts from missing, contradictory or invalid evidence"
  (for ([run (list
              (hash-remove win 'recovery-status)
              (hash-remove loss 'recovery-status)
              (hash-update win 'economy (lambda (h) (hash-set h 'verified-subgoals 0)))
              (hash-update loss 'economy (lambda (h) (hash-set h 'verified-subgoals (length good))))
              (hash-set win 'terminal-outcome "capability-failure")
              (hash-set win 'terminal-outcome "unverified-claim")
              (hash-set loss 'terminal-outcome "verified-completion")
              (hash-set win 'recovery-success? #f)
              (hash-set win 'infra-failure? #t)
              (sealed "unknown" good)
              (sealed "unavailable" good)
              (sealed "success" failed)
              (sealed "failure" good)
              (sealed "success" partial)
              (sealed "success" (cons first-check good))
              (sealed "success" good "r13-debug")
              (sealed "not-applicable" good))])
    (check-counts (metrics run) "unavailable" "unavailable" "unavailable")
    (check-counts (aggregate-research-metrics (list (metrics win) (metrics run)) 2 0)
                  "unavailable"
                  "unavailable"
                  "unavailable"))
  (check-counts (metrics) "unavailable" "unavailable" "unavailable")
  (check-counts (aggregate-research-metrics '() 0 0) "unavailable" "unavailable" "unavailable"))

(test-case "a legacy progress zero cannot establish a directly measured recovery count"
  (define old
    (hasheq 'recovery-success-runs
            0
            'research-metric-statuses
            (hasheq 'recovery-success-runs "directly-measured")))
  (check-counts (aggregate-research-metrics (list old) 1 0) "unavailable" "unavailable" "unavailable")
  (check-counts (metrics (hash-set win 'workload "r13-debug"))
                "unavailable"
                "unavailable"
                "unavailable")
  (check-counts (metrics (hash-set win 'economy (hasheq 'checks #t)))
                "unavailable"
                "unavailable"
                "unavailable")
  (check-counts (metrics (hash-set win 'verified #f)) "unavailable" "unavailable" "unavailable")
  (check-equal? (hash-ref (metrics (hash-remove win 'recovery-status)) 'defect-label-mismatch-runs)
                "unavailable")
  (check-equal? (hash-ref (hash-ref (metrics unrelated) 'research-metric-statuses)
                          'defect-label-mismatch-runs)
                "not-applicable"))

(test-case "earlier interrupted work requires the primary fix and both preservation checks"
  (define labels '(partial-recovery-slug partial-recovery-title-case partial-recovery-word-count))
  (check-record (record 'partial-recovery (map verdict labels)) "success")
  (check-record (record 'partial-recovery (map verdict (cdr labels))) "unavailable")
  (check-record (record 'partial-recovery
                        (cons (verdict (car labels) 'fail) (map verdict (cdr labels))))
                "failure"))

(test-case "binding audit checks every configured label exactly once on new task records"
  (for ([rows (list partial (cons first-check good) (cons (second good) partial))])
    (check-equal? (hash-ref (metrics (sealed "unavailable" rows)) 'defect-label-mismatch-runs) 1))
  (check-equal? (hash-ref (metrics loss) 'defect-label-mismatch-runs) 0))

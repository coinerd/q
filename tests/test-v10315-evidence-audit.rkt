#lang racket

;; @covers benchmarks/eval/v10315-evidence-audit.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @speed fast
;; @suite default
;; @boundary unit

(require json
         rackunit
         racket/file
         racket/runtime-path
         (only-in "../benchmarks/eval/v10315-evidence-audit.rkt"
                  reconcile-observed-usage
                  execution-status-audit
                  pair-quality-audit
                  trusted-gate-availability
                  exploratory-first-request
                  admission-rejection-audit)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  campaign-admission-rejections))

(define-runtime-path fixture-dir "fixtures/v10315-audit")
(define ledgers (build-path fixture-dir "LEDGERS"))
(define report (call-with-input-file (build-path fixture-dir "REPORT.json") read-json))
(define manifest (call-with-input-file (build-path fixture-dir "MANIFEST.json") read-json))
(define (tally v k) (hash-ref v k))

(test-case "reconcile all 109 requests and 573451 measured tokens by arm, workload and completion status"
  (define a (reconcile-observed-usage report ledgers manifest))
  (define g (hash-ref a 'grand))
  (check-equal? (tally g 'requests) 109)
  (check-equal? (tally g 'input-tokens) 563361)
  (check-equal? (tally g 'output-tokens) 10090)
  (check-equal? (tally g 'combined-tokens) 573451)
  (check-equal? (tally g 'model-time-ms) 184766)
  (check-equal? (tally (hash-ref (hash-ref a 'by-arm) "OFF") 'requests) 53)
  (check-equal? (tally (hash-ref (hash-ref a 'by-arm) "ON") 'requests) 56)
  (check-equal? (+ (tally (hash-ref (hash-ref a 'by-arm) "OFF") 'input-tokens)
                   (tally (hash-ref (hash-ref a 'by-arm) "ON") 'input-tokens))
                563361)
  (check-equal? (tally (hash-ref (hash-ref a 'by-completion-status) "complete") 'requests) 58)
  (check-equal? (tally (hash-ref (hash-ref a 'by-completion-status) "incomplete") 'requests) 51)
  (for ([v (in-hash-values (hash-ref a 'by-arm-workload-status))])
    (check-true (positive? (tally v 'requests)))))

(test-case "execution statuses distinguish scheduled, physically attempted, completed, interrupted and unexecuted arms"
  (define a (execution-status-audit report ledgers manifest))
  (check-equal? (hash-ref a 'scheduled-arms) 16)
  (check-equal? (hash-ref a 'physically-attempted-arms) 16)
  (check-equal? (hash-ref a 'completed-arms) 13)
  (check-equal? (hash-ref a 'interrupted-arms) 3)
  (check-equal? (hash-ref a 'genuinely-unexecuted-arms) 0)
  (define by-key (for/hash ([p (in-list (hash-ref a 'per-pair))])
                   (values (hash-ref p 'workspace-key) p)))
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-DEBUG-R1") 'affected-arm) "ON")
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R1") 'affected-arm) "OFF")
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R2") 'affected-arm) "ON")
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R2") 'unexecuted-arms) '()))

(test-case "pair quality reports wins, losses, ties, oracle subgoals and no unexplained regressions"
  (define a (pair-quality-audit report))
  (check-equal? (hash-ref a 'wins) 0)
  (check-equal? (hash-ref a 'losses) 0)
  (check-equal? (hash-ref a 'ties) 5)
  (check-equal? (hash-ref a 'unexplained-regressions) 0)
  (for ([p (in-list (hash-ref a 'per-pair))])
    (check-equal? (hash-ref p 'off-verified) (hash-ref p 'on-verified))
    (check-true (pair? (hash-ref p 'oracle-subgoals)))
    (for ([s (in-list (hash-ref p 'oracle-subgoals))])
      (check-not-false (member (hash-ref s 'off) '("pass" "fail")))
      (check-not-false (member (hash-ref s 'on) '("pass" "fail"))))))

(test-case "unavailable trusted-gate metrics are explained by bounded telemetry"
  (define a (trusted-gate-availability report))
  (check-equal? (hash-ref a 'telemetry-events) 48)
  (check-equal? (hash-ref a 'evidence-produced-events) 0)
  (check-equal? (hash-ref a 'gate-enabled-events) 48)
  (check-equal? (hash-ref a 'task-complete-call-events) 0)
  (check-equal? (hash-ref a 'status) "unavailable"))

(test-case "exploratory first-request comparisons from incomplete pairs stay separate"
  (define a (exploratory-first-request report ledgers manifest))
  (check-equal? (hash-ref a 'status) "exploratory-separate-from-preregistered")
  (check-true (hash-ref a 'no-pooling))
  (check-equal? (length (hash-ref a 'per-pair)) 3)
  (for ([p (in-list (hash-ref a 'per-pair))])
    (check-true (hash-ref p 'valid?))
    (check-true (>= (hash-ref p 'reduction-bp) 7000)))
  ;; Pre-registered evaluation and ABSTAIN verdict remain unchanged.
  (check-equal? (hash-ref (hash-ref report 'e3-attribution) 'complete-pairs) 5)
  (check-equal? (hash-ref report 'status) "partial"))

(test-case "admission rejection audit separates conservative authority from measured ceilings"
  (define a (admission-rejection-audit report ledgers manifest))
  (check-equal? (length (hash-ref a 'per-pair)) 3)
  (check-equal? (map (lambda (p) (hash-ref p 'affected-arm)) (hash-ref a 'per-pair))
                '("ON" "OFF" "ON"))
  (for ([p (in-list (hash-ref a 'per-pair))])
    (check-equal? (hash-ref p 'failure-stage) "budget-exhaustion")
    (check-equal? (hash-ref p 'exhausted-ceiling) "per-run-tokens (conservative serialized-byte admission)")
    (check-equal? (hash-ref p 'execution-stage) "outbound-admission-permit")
    (check-false (hash-ref p 'actual-token-ceiling-exhausted?))
    (check-false (hash-ref p 'physical-request-ceiling-exhausted?))
    (check-true (positive? (hash-ref p 'remaining-authority)))
    (check-true (integer? (hash-ref p 'last-observed-wire-bytes)))
    ;; Sealed r15 predates durable rejection rows; exact rejected size is honestly unavailable.
    (check-equal? (hash-ref p 'serialized-rejected-bytes) "unavailable")))

(test-case "durable admission-rejection rows are redacted and excluded from attempt totals"
  (define rows '(#hash((arm . "B") (purpose . "task") (reason . "admission-bound")
                       (wire-bytes . 41000) (bound . 33049) (offset-ms . 12345))))
  (check-equal? (campaign-admission-rejections (hasheq 'admission-rejections rows)) rows)
  (check-equal? (campaign-admission-rejections (hasheq)) '())
  (for ([r (in-list rows)])
    (check-equal? (hash-ref r 'wire-bytes) 41000)
    (check-equal? (hash-ref r 'bound) 33049)
    (check-false (hash-has-key? r 'body))
    (check-false (hash-has-key? r 'messages))))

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
                  admission-rejection-audit
                  candidate-admission-rule-replay)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" campaign-admission-rejections))

(define-runtime-path fixture-dir "fixtures/v10315-audit")
(define ledgers (build-path fixture-dir "LEDGERS"))
(define report (call-with-input-file (build-path fixture-dir "REPORT.json") read-json))
(define manifest (call-with-input-file (build-path fixture-dir "MANIFEST.json") read-json))
(define (tally v k)
  (hash-ref v k))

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
  (check-equal? (tally (hash-ref (hash-ref a 'by-completion-status) "incomplete") 'requests) 51))

(test-case "arm-local evidence classifies scheduled, attempted, completed, interrupted, unsettled and unexecuted arms"
  (define a (execution-status-audit report ledgers manifest))
  (check-equal? (hash-ref a 'scheduled-arms) 16)
  (check-equal? (hash-ref a 'physically-attempted-arms) 16)
  (check-equal? (hash-ref a 'completed-arms) 12)
  (check-equal? (hash-ref a 'interrupted-arms) 3)
  (check-equal? (hash-ref a 'attempted-unsettled-arms) 1)
  (check-equal? (hash-ref a 'genuinely-unexecuted-arms) 0)
  (define by-key
    (for/hash ([p (in-list (hash-ref a 'per-pair))])
      (values (hash-ref p 'workspace-key) p)))
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-DEBUG-R1") 'interrupted-arms) '("ON"))
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R1") 'interrupted-arms) '("OFF"))
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R2") 'interrupted-arms) '("OFF"))
  (check-equal? (hash-ref (hash-ref by-key "V10313-R13-RECOVERY-R2") 'attempted-unsettled-arms)
                '("ON")))

(test-case "pair quality reports wins, losses, ties, oracle subgoals and no unexplained regressions"
  (define a (pair-quality-audit report))
  (check-equal? (hash-ref a 'wins) 0)
  (check-equal? (hash-ref a 'losses) 0)
  (check-equal? (hash-ref a 'ties) 5)
  (check-equal? (hash-ref a 'unexplained-regressions) 0)
  (for ([p (in-list (hash-ref a 'per-pair))])
    (check-equal? (hash-ref p 'off-verified) (hash-ref p 'on-verified))
    (check-true (pair? (hash-ref p 'oracle-subgoals)))))

(test-case "trusted-gate availability is derived from telemetry non-exercise"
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
  (check-equal? (hash-ref (hash-ref report 'e3-attribution) 'complete-pairs) 5)
  (check-equal? (hash-ref report 'status) "partial"))

(test-case "verified arm-local rejection evidence replaces heuristic attribution"
  (define a (admission-rejection-audit report ledgers manifest))
  (check-equal? (length (hash-ref a 'per-pair)) 3)
  (check-equal? (map (lambda (p) (hash-ref p 'affected-arm)) (hash-ref a 'per-pair))
                '("ON" "OFF" "OFF"))
  (check-equal? (map (lambda (p) (hash-ref p 'serialized-rejected-bytes)) (hash-ref a 'per-pair))
                '(38530 40864 35731))
  (check-equal? (map (lambda (p) (hash-ref p 'remaining-authority)) (hash-ref a 'per-pair))
                '(37771 30603 34102))
  (for ([p (in-list (hash-ref a 'per-pair))])
    (check-equal? (hash-ref p 'attribution) "verified-arm-local")
    (check-equal? (hash-ref p 'exhausted-ceiling)
                  "per-run-tokens (conservative serialized-byte admission)")
    (check-equal? (hash-ref p 'execution-stage) "outbound-admission-permit")
    (check-false (hash-ref p 'actual-token-ceiling-exhausted?))
    (check-false (hash-ref p 'physical-request-ceiling-exhausted?)))
  (check-equal? (hash-ref a 'contaminated-arms)
                (list (hasheq 'workspace-key
                              "V10313-R13-RECOVERY-R2"
                              'arm
                              "ON"
                              'cause
                              "shared-pair-admission-log-contamination"
                              'attribution
                              "verified-structural"))))

(test-case "offline candidate replay rejects bytes/4 underreservation and retains conservative bytes"
  (define a (candidate-admission-rule-replay ledgers))
  (define rules (hash-ref a 'rules))
  (check-equal? (length rules) 2)
  (define conservative (first rules))
  (define bytes4 (second rules))
  (check-equal? (hash-ref conservative 'requests-evaluated) 109)
  (check-equal? (hash-ref conservative 'underreserve-count) 0)
  (check-equal? (hash-ref bytes4 'underreserve-count) 8)
  (check-equal? (hash-ref bytes4 'max-exceed-tokens) 3009.5)
  (check-equal? (hash-ref bytes4 'verdict) "reject-underreserve"))

(test-case "durable admission-rejection rows are redacted and excluded from attempt totals"
  (define rows
    '(#hash((arm . "B")
            (purpose . "task")
            (reason . "admission-bound")
            (wire-bytes . 41000)
            (bound . 33049)
            (offset-ms . 12345))))
  (check-equal? (campaign-admission-rejections (hasheq 'admission-rejections rows)) rows)
  (check-equal? (campaign-admission-rejections (hasheq)) '())
  (for ([r (in-list rows)])
    (check-false (hash-has-key? r 'body))
    (check-false (hash-has-key? r 'messages))))

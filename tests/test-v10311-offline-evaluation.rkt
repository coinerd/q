#lang racket

(require rackunit
         json
         "../benchmarks/eval/v10311-offline-evaluation.rkt")

(define (fixture-run #:checks [checks '(("test-fix-defect" "pass") ("test-fix-preserved" "pass"))]
                     #:independent-checks [independent-checks 2]
                     #:bash-starts [bash-starts 3]
                     #:terminal [terminal "verified-completion"]
                     #:completion-verification [cv #f])
  (define eco
    (hasheq 'checks
            (for/list ([c (in-list checks)])
              (hasheq 'label (car c) 'result (cadr c)))
            'independent-checks
            independent-checks
            'bash-starts
            bash-starts
            'product-changes
            1
            'repeated-operations
            0
            'reused-call-ids
            0
            'retry-classes
            '()
            'gate-exercised?
            #t
            'tool-outcomes
            (hasheq 'denied 0)))
  (define base
    (hasheq 'economy
            eco
            'terminal-outcome
            terminal
            'observed-input
            100
            'observed-output
            10
            'physical-requests
            4
            'completed-streams
            4
            'evidence-diagnostic
            (hasheq 'code "clean")
            'admission-outcome
            "complete"
            'local-rejections
            '()
            'recovery-success?
            #f))
  (if cv
      (hash-set base 'completion-verification cv)
      base))

(define (fixture-attempt start end #:in [in 30] #:out [out 3] #:arm [arm "B"])
  (hasheq 'start-ms start 'end-ms end 'actual (list in out) 'arm arm 'identity-disposition "match"))

(define fixture-manifest
  (hasheq
   'runs
   (list
    (hasheq 'seq 1 'workspace-key "W-R1" 'workload "test-fix" 'replicate 1 'arm "ON" 'order "B")
    (hasheq 'seq 2 'workspace-key "W-R1" 'workload "test-fix" 'replicate 1 'arm "OFF" 'order "T"))))

(test-case "schedule arms are reconstructed from immutable schedule, not ledger labels"
  (define arms (schedule-arms fixture-manifest))
  (check-equal? (map (lambda (a) (hash-ref a 'arm)) arms) '("ON" "OFF"))
  (check-equal? (map (lambda (a) (hash-ref a 'ledger-order)) arms) '("B" "T"))
  (check-true (verify-schedule fixture-manifest)))

(test-case "gate exercise is unavailable when only post-run oracle checks are retained"
  (define m (trusted-gate-exercise (fixture-run)))
  (check-equal? (hash-ref m 'status) "unavailable")
  (check-equal? (hash-ref m 'value) "unavailable"))

(test-case "gate exercise is derived from durable trusted completion evidence when present"
  (define m
    (trusted-gate-exercise (fixture-run #:completion-verification
                                        (hasheq 'result "pass" 'attempts 1))))
  (check-equal? (hash-ref m 'status) "directly-measured")
  (check-equal? (hash-ref m 'value) #t)
  (check-equal? (hash-ref (trusted-gate-attempts (fixture-run #:completion-verification
                                                              (hasheq 'result "pass" 'attempts 2)))
                          'value)
                2))

(test-case "oracle check counts are not gate attempts"
  (define m (trusted-gate-attempts (fixture-run #:independent-checks 9)))
  (check-equal? (hash-ref m 'status) "unavailable")
  (check-equal? (hash-ref m 'value) "unavailable"))

(test-case "bash starts are reported honestly, not as gate verification overhead"
  (define run (fixture-run #:bash-starts 4))
  (check-equal? (hash-ref (bash-tool-starts run) 'value) 4)
  (check-equal? (hash-ref (bash-tool-starts run) 'status) "directly-measured")
  (define overhead (gate-verification-overhead run))
  (check-equal? (hash-ref overhead 'status) "unavailable")
  (check-equal? (hash-ref overhead 'value) "unavailable"))

(test-case "defect label mismatch is a binding audit, not a passing subgoal label"
  (define run (fixture-run))
  (define audit (defect-label-audit run "test-fix-defect"))
  (check-equal? (hash-ref audit 'status) "reliably-derivable")
  (check-equal? (hash-ref (hash-ref audit 'value) 'mismatches) 0)
  (check-equal? (hash-ref (hash-ref audit 'value) 'primary-subgoal-passed) #t)
  (check-equal? (hash-ref (hash-ref audit 'value) 'w16-mismatches) 1))

(test-case "premature claims cannot be inferred from terminal outcome alone"
  (define m (premature-claim-audit (fixture-run)))
  (check-equal? (hash-ref m 'status) "unavailable")
  (check-equal? (hash-ref m 'value) "unavailable")
  (define observed (terminal-outcome-observation (fixture-run)))
  (check-equal? (hash-ref observed 'value) "verified-completion")
  (check-equal? (hash-ref observed 'status) "directly-measured"))

(test-case "paired evaluation uses schedule arm, verified completion and corrected metrics"
  (define entry-on (first (schedule-arms fixture-manifest)))
  (define entry-off (second (schedule-arms fixture-manifest)))
  (define campaign
    (hasheq 'start
            1000
            'end
            2000
            'attempts
            (list (fixture-attempt 0 40 #:arm "B") (fixture-attempt 0 20 #:arm "T"))
            'B
            (fixture-run)
            'T
            (fixture-run #:bash-starts 2)))
  (define result
    (paired-evaluation fixture-manifest
                       (hasheq "W-R1" campaign)
                       (hasheq "test-fix" "test-fix-defect")))
  (check-equal? (length result) 1)
  (define pair (first result))
  (check-equal? (hash-ref pair 'on-arm) "ON")
  (check-equal? (hash-ref pair 'off-arm) "OFF")
  (check-equal? (hash-ref (hash-ref pair 'completion) 'wins) 0)
  (check-equal? (hash-ref (hash-ref pair 'completion) 'losses) 0)
  (check-equal? (hash-ref (hash-ref pair 'completion) 'ties) 1)
  (check-equal? (hash-ref pair 'observed-input) 200)
  (check-equal? (hash-ref pair 'physical-requests) 8)
  (check-equal? (hash-ref pair 'model-time-ms) 60)
  (check-equal? (hash-ref pair 'wall-time-ms) 1000)
  (check-equal? (hash-ref (hash-ref pair 'gate-exercise) 'status) "unavailable"))

#lang racket/base

;; @speed fast
;; @suite fast
;; @boundary unit

(require rackunit
         rackunit/text-ui
         "../scripts/run-tests/full-regression-status.rkt")

(define (record name
                #:verdict [verdict "pass"]
                #:files [files 1]
                #:fail [fail 0]
                #:timeout [timeout 0]
                #:head-sha [head-sha "40aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"]
                #:omit-sha [omit-sha #f]
                #:with-per-file [with-per-file #t]
                #:per-file-duplicate [per-file-duplicate #f]
                #:shard-index [shard-index name])
  (define per-file
    (for/list ([i (in-range files)])
      (hasheq 'path
              (if (and per-file-duplicate (= i 1))
                  "tests/generated-duplicate.rkt"
                  (format "tests/generated-~a-~a.rkt" name i))
              'category
              (cond
                [(and (= i 0) (> fail 0)) "assertion_failure"]
                [(and (= i 0) (> timeout 0)) "timeout"]
                [else "pass"])
              'exit_code
              0
              'elapsed_ms
              1
              'passed
              1
              'failed
              0
              'total
              1
              'output
              "")))
  (define per-file-value
    (cond
      [with-per-file per-file]
      [else (hasheq)]))
  (define base
    (hasheq 'suite
            "all"
            'profile
            "ci"
            'verdict
            verdict
            'run_summary
            (hasheq 'shard
                    (hasheq 'index shard-index 'total 6)
                    'execution_mode
                    "subprocess"
                    'file_count
                    files
                    'pass
                    (if (equal? verdict "pass") files 0)
                    'fail
                    fail
                    'timeout
                    timeout
                    'skip
                    0
                    'wall_clock_seconds
                    1.0
                    ;; Audit-Fixture #10074: run_summary.run_sha is the same
                    ;; attestation field the release lanes enforce.
                    'run_sha
                    (if omit-sha #f head-sha))))
  (lane-record name (hash-set* base 'files per-file-value) #f))

(define (passing-records prefix count)
  (for/list ([index (in-range count)])
    (record (format "~a-~a" prefix index))))

;; Records carrying one shared expected head SHA (identity controls).
(define (matching-records count sha)
  (for/list ([i (in-range count)])
    (record (format "shard-~a" i) #:head-sha sha)))

(define (summary #:shards [shards (passing-records "shard" 6)]
                 #:workflows [workflows (list (record "workflows"))]
                 #:platform [platform (list (record "platform"))]
                 #:test-result [test-result "success"]
                 #:workflows-result [workflows-result "success"]
                 #:platform-result [platform-result "success"]
                 #:expected-sha [expected-sha #f])
  (evaluate-full-regression #:shard-records shards
                            #:workflows-records workflows
                            #:platform-records platform
                            #:test-result test-result
                            #:workflows-result workflows-result
                            #:platform-result platform-result
                            #:expected-sha expected-sha))

(define (status result)
  (json-ref result 'status))
(define (lane result key)
  (json-ref (json-ref result 'required_lanes) key))

(define suite
  (test-suite "Full-regression L4 status contract"

    (test-case "complete all-lane evidence is pass"
      (define result (summary))
      (check-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "pass")
      (check-equal? (json-ref (lane result 'workflows) 'status) "pass")
      (check-equal? (json-ref (lane result 'platform) 'status) "pass"))

    (test-case "one failed Linux shard is fail"
      (define shards (passing-records "shard" 5))
      (define failed-shard (record "shard-failed" #:verdict "fail" #:fail 1))
      (define result (summary #:shards (append shards (list failed-shard)) #:test-result "failure"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "one failed workflows suite is fail"
      (define result
        (summary #:workflows (list (record "workflows" #:verdict "fail" #:fail 1))
                 #:workflows-result "failure"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'workflows) 'status) "fail"))

    (test-case "one failed platform suite is fail even when Linux is green"
      (define result
        (summary #:platform (list (record "platform" #:verdict "fail" #:fail 1))
                 #:platform-result "failure"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'platform) 'status) "fail"))

    (test-case "missing platform artifact is timeout, never pass"
      (define result (summary #:platform '() #:platform-result "success"))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'platform) 'status) "timeout"))

    (test-case "malformed platform JSON is timeout, never pass"
      (define malformed (lane-record "platform.json" (hasheq 'verdict "pass") #f))
      (define result (summary #:platform (list malformed)))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'platform) 'status) "timeout"))

    (test-case "cancelled platform job is timeout, never pass"
      (define result (summary #:platform-result "cancelled"))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'platform) 'status) "timeout"))

    (test-case "unexpectedly skipped required platform job is fail"
      (define result (summary #:platform-result "skipped"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'platform) 'status) "fail"))

    (test-case "missing Linux shard is timeout, never pass"
      (define result (summary #:shards (passing-records "shard" 5)))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout"))

    ;; ── Audit-Fixture #10074 (TEST-F02): evidence identity contract ──
    ;; Pass verdicts used to be accepted without expected head-SHA identity,
    ;; unique shard/file reconciliation, or count reconciliation. These
    ;; fixtures pin the defined contract: L4 evidence must identify its
    ;; commit, reconcile its counts, carry unique per-file evidence, and
    ;; never repeat a shard identity. Timeout precedence and the upstream
    ;; job's authority are unchanged.

    (test-case "inconsistent totals are malformed, never pass"
      ;; pass=1 + fail=0 + timeout=0 + skip=0 != file_count=3
      (define shards (list (record "shard-inconsistent" #:files 3)))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout")
      (check-true (pair? (json-ref (lane result 'linux_shards) 'reasons))
                  "count reconciliation failure must be recorded as a reason"))

    (test-case "absent per-file evidence is malformed, never pass"
      (define shards (list (record "shard-nofiles" #:with-per-file #f)))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout"))

    (test-case "duplicate per-file paths are malformed, never pass"
      (define shards (list (record "shard-dupfile" #:files 2 #:per-file-duplicate #t)))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout"))

    (test-case "missing head sha identity is rejected"
      (define shards
        (append (matching-records 5 "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
                (list (record "shard-nosha" #:omit-sha #t))))
      (define result
        (summary #:shards shards #:expected-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "wrong head sha identity is rejected"
      (define shards
        (append (matching-records 5 "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
                (list (record "shard-wrongsha"
                              #:head-sha "40cccccccccccccccccccccccccccccccccccccccc"))))
      (define result
        (summary #:shards shards #:expected-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "duplicate shard identity across records is fail"
      (define shards
        (append (passing-records "shard" 4)
                (list (record "shard-dup" #:shard-index "shard-0")
                      (record "shard-last" #:shard-index "shard-4"))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "matching identity with consistent evidence is pass (control)"
      (define shards (matching-records 6 "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (define result
        (summary #:shards shards
                 #:workflows
                 (list (record "workflows" #:head-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
                 #:platform
                 (list (record "platform" #:head-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
                 #:expected-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (check-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "pass"))))

(module+ test
  (define failures (run-tests suite))
  (exit (if (zero? failures) 0 1)))

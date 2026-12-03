#lang racket/base

;; @speed fast
;; @suite fast
;; @boundary unit

(require racket/file
         racket/path
         racket/string
         json
         rackunit
         rackunit/text-ui
         (prefix-in reporting: (file "../scripts/run-tests/reporting.rkt"))
         "../scripts/run-tests/full-regression-status.rkt")

;; repo root anchor (tests/ -> checkout root), used by the workflow pin.
(define this-file
  (let ([src (syntax-source #'here)])
    (cond
      [(path? src) (simplify-path (path->complete-path src))]
      [else (simplify-path (find-system-path 'run-file))])))
(define repo-root (simplify-path (build-path (path-only this-file) 'up)))

(define (record name
                #:verdict [verdict "pass"]
                #:files [files 1]
                #:fail [fail 0]
                #:pass [pass #f]
                #:timeout [timeout 0]
                #:skip [skip 0]
                #:head-sha [head-sha "40aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"]
                #:omit-sha [omit-sha #f]
                #:with-per-file [with-per-file #t]
                #:per-file-duplicate [per-file-duplicate #f]
                #:failing-file [failing-file (or (> fail 0) (> timeout 0))]
                #:failing-exit-code [failing-exit-code 0]
                #:shard-index [shard-index name]
                #:shard-total [shard-total 6]
                #:path-prefix [path-prefix name])
  (define per-file
    (for/list ([i (in-range files)])
      (define failing-entry? (and (= i 0) failing-file))
      (define skip-entry? (and (> skip 0) (= i (sub1 files))))
      (hasheq 'path
              (if (and per-file-duplicate (= i 1))
                  ;; repeat record 0's path: a genuine duplicate
                  (format "tests/generated-~a-0.rkt" path-prefix)
                  (format "tests/generated-~a-~a.rkt" path-prefix i))
              'category
              (cond
                [failing-entry? (if (> timeout 0) "timeout" "assertion_failure")]
                [skip-entry? "skipped_by_profile"]
                [else "pass"])
              'exit_code
              (cond
                ;; producer-faithful codes: TIMEOUT exits 2 and
                ;; SKIPPED_BY_PROFILE exits 5 (reporting.rkt
                ;; skipped-result-exit-code); failing exit via override.
                [(and failing-entry? (> timeout 0)) 2]
                [failing-entry? failing-exit-code]
                [skip-entry? 5]
                [else 0])
              'elapsed_ms
              1
              'passed
              (if failing-entry? 0 1)
              'failed
              (if failing-entry? 1 0)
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
                    (hasheq 'index shard-index 'total shard-total)
                    'execution_mode
                    "subprocess"
                    'file_count
                    files
                    'pass
                    (if (equal? verdict "pass")
                        (or pass files)
                        0)
                    'fail
                    fail
                    'timeout
                    timeout
                    'skip
                    skip
                    'wall_clock_seconds
                    1.0
                    ;; Audit-Fixture #10074: run_summary.run_sha is the same
                    ;; attestation field the release lanes enforce.
                    'run_sha
                    (if omit-sha #f head-sha))))
  (lane-record name (hash-set* base 'files per-file-value) #f))

(define (passing-records prefix count)
  (for/list ([index (in-range count)])
    (record (format "~a-~a" prefix index) #:shard-index index)))

;; Records carrying one shared expected head SHA (identity controls).
(define (matching-records count sha)
  (for/list ([i (in-range count)])
    (record (format "shard-~a" i) #:head-sha sha #:shard-index i)))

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
      (define failed-shard
        (record "shard-failed" #:verdict "fail" #:fail 1 #:shard-index 5))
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
      ;; verdict pass -> pass=file_count=3, plus fail=1: 3+1 != 3.
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-inconsistent" #:files 3 #:fail 1 #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout")
      (check-not-false (member "malformed" (json-ref (lane result 'linux_shards) 'record_verdicts))
                       "the inconsistent record itself must classify as malformed")
      (check-true (pair? (json-ref (lane result 'linux_shards) 'reasons))
                  "count reconciliation failure must be recorded as a reason"))

    (test-case "absent per-file evidence is malformed, never pass"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-nofiles" #:with-per-file #f #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout")
      (check-not-false (member "malformed" (json-ref (lane result 'linux_shards) 'record_verdicts))
                       "the per-file-less record itself must classify as malformed"))

    (test-case "duplicate per-file paths are malformed, never pass"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-dupfile"
                              #:files 2 #:per-file-duplicate #t #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout")
      (check-not-false (member "malformed" (json-ref (lane result 'linux_shards) 'record_verdicts))
                       "the duplicate-path record itself must classify as malformed"))

    (test-case "missing head sha identity is rejected"
      (define shards
        (append (matching-records 5 "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
                (list (record "shard-nosha" #:omit-sha #t #:shard-index 5))))
      (define result
        (summary #:shards shards #:expected-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "wrong head sha identity is rejected"
      (define shards
        (append (matching-records 5 "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
                (list (record "shard-wrongsha"
                              #:head-sha "40cccccccccccccccccccccccccccccccccccccccc"
                              #:shard-index 5))))
      (define result
        (summary #:shards shards #:expected-sha "40bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "duplicate shard identity across records is fail"
      (define shards
        (append (passing-records "shard" 4)
                (list (record "shard-dup" #:shard-index 0)
                      (record "shard-last" #:shard-index 4))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "fail")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    ;; ── Audit-Fixture #10104 (TEST-F02-R2): exact shard partition ──
    ;; Locally valid evidence (reconciled counts, unique per-file paths, pass
    ;; verdicts) is not enough: the six Linux records must cover indexes 0..5
    ;; exactly, each must declare total=6, and a file path may appear in only
    ;; one shard. The mutants below are otherwise valid records.

    (test-case "wrong shard total is rejected"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-wrong-total" #:shard-index 5 #:shard-total 7))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail")
      (check-true (pair? (filter (lambda (reason) (string-contains? reason "partition"))
                                 (json-ref (lane result 'linux_shards) 'reasons)))
                  "the invalid partition must be recorded as an explicit reason"))

    (test-case "shard index outside 0..5 leaves a partition gap"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-gap" #:shard-index 6))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail")
      (check-true (pair? (filter (lambda (reason) (string-contains? reason "partition"))
                                 (json-ref (lane result 'linux_shards) 'reasons)))
                  "the missing partition index must be recorded as an explicit reason"))

    (test-case "repeated shard index leaves a partition gap"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-repeat" #:shard-index 4))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "same file path in two shards is rejected"
      ;; The mutant's one path equals shard-0's first path; both records
      ;; remain internally unique on their own.
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-cross-dup"
                              #:shard-index 5
                              #:path-prefix "shard-0"))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail")
      (check-true (pair? (filter (lambda (reason)
                                   (string-contains? reason "cross-shard duplicate"))
                                 (json-ref (lane result 'linux_shards) 'reasons)))
                  "the cross-shard duplicate path must be recorded as an explicit reason"))

    ;; ── Audit-Fixture #10095 (TEST-F02-R1): verdict/outcome reconciliation ──
    ;; A declared "pass" verdict must reconcile with the outcome the record's
    ;; own evidence derives. Sum-consistent counts and well-formed per-file
    ;; evidence are not sufficient when the summary or a file entry records a
    ;; failure: neither mutant may pass. Timeout contradictions keep the
    ;; stronger timeout class; legitimate profile skips stay passing.

    (test-case "sum-consistent fail=1 with pass verdict never passes (R1 A)"
      ;; verdict pass, counts reconcile (5+1=6), all per-file entries
      ;; passing: the only contradiction is the verdict vs the summary fail.
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-r1a"
                              #:files 6 #:fail 1 #:pass 5 #:failing-file #f #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail")
      (check-true (pair? (filter (lambda (reason) (string-contains? reason "contradicted"))
                                 (json-ref (lane result 'linux_shards) 'reasons)))
                  "the reconciled outcome must be recorded as an explicit reason"))

    (test-case "pass totals with failing per-file evidence never passes (R1 B)"
      ;; verdict pass, summary all-pass (fail=0), but per-file entry 0
      ;; records exit_code=1 / failed=1 / assertion_failure.
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-r1b"
                              #:files 6 #:failing-file #t #:failing-exit-code 1 #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-not-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "fail"))

    (test-case "pass verdict with summary timeout keeps timeout class (R1 control)"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-r1t" #:files 6 #:timeout 1 #:pass 5 #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "timeout")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "timeout"))

    (test-case "profile skip evidence stays legitimate pass (R1 control)"
      (define shards
        (append (passing-records "shard" 5)
                (list (record "shard-r1s" #:files 6 #:skip 1 #:pass 5 #:shard-index 5))))
      (define result (summary #:shards shards))
      (check-equal? (status result) "pass")
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "pass"))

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
      (check-equal? (json-ref (lane result 'linux_shards) 'status) "pass"))

    ;; Audit-Fixture #10074 (TEST-F02 review): the aggregator default is
    ;; fail-open (identity check skipped without --expected-sha), so the
    ;; workflow wiring IS the enforcement — pin it like the other CI
    ;; drift contracts.
    (test-case "full-regression workflow passes --expected-sha github.sha"
      (define workflow-text
        (file->string (build-path repo-root ".github" "workflows" "full-regression.yml")))
      (check-true (string-contains? workflow-text "--expected-sha \"${{ github.sha }}\"")
                  "full-regression.yml must pin the aggregator to the run's head SHA"))

    ;; Audit-Fixture #10074 (TEST-F02 review): producer-side attestation —
    ;; write-json-results! injects run_summary.run_sha from #:head-sha,
    ;; defaulting to "unknown" outside a git identity.
    (test-case "producer attests run_summary.run_sha from #:head-sha"
      (define out (make-temporary-file "q-l4-sha-~a.json"))
      (dynamic-wind void
                    (lambda ()
                      (reporting:write-json-results! out
                                                     (list)
                                                     #:head-sha
                                                     "40dddddddddddddddddddddddddddddddddddddddd")
                      (define payload (call-with-input-file out read-json))
                      (check-equal? (json-ref (json-ref payload 'run_summary) 'run_sha #f)
                                    "40dddddddddddddddddddddddddddddddddddddddd"))
                    (lambda ()
                      (with-handlers ([exn:fail? void])
                        (delete-directory/files out)))))

    (test-case "producer without git identity attests unknown"
      (define out (make-temporary-file "q-l4-sha-~a.json"))
      (dynamic-wind void
                    (lambda ()
                      (reporting:write-json-results! out (list) #:head-sha #f)
                      (define payload (call-with-input-file out read-json))
                      (check-equal? (json-ref (json-ref payload 'run_summary) 'run_sha #f) "unknown"))
                    (lambda ()
                      (with-handlers ([exn:fail? void])
                        (delete-directory/files out)))))))

(module+ test
  (define failures (run-tests suite))
  (exit (if (zero? failures) 0 1)))

#lang racket/base

;; q/scripts/run-tests/full-regression-status.rkt — L4 full-regression evidence
;; aggregation. The summary is deliberately more conservative than individual
;; job conclusions: every required lane must have complete, parseable, passing
;; evidence before the top-level status can be "pass".
;; STABILITY: internal

(require json
         racket/cmdline
         racket/file
         racket/list
         racket/string)

(provide (struct-out lane-record)
         json-ref
         make-lane-records
         evaluate-full-regression
         write-summary!
         main)

(struct lane-record (source payload problem) #:transparent)

(define required-shard-count 6)
(define summary-schema-version "1.00.09")

;; JSON readers normally produce symbol keys, but supporting string keys makes
;; fixture construction and future external producers unambiguous.
(define (json-ref h key [default #f])
  (cond
    [(and (hash? h) (hash-has-key? h key)) (hash-ref h key)]
    [(and (hash? h) (symbol? key) (hash-has-key? h (symbol->string key)))
     (hash-ref h (symbol->string key))]
    [(and (hash? h) (string? key) (hash-has-key? h (string->symbol key)))
     (hash-ref h (string->symbol key))]
    [else default]))

(define (nonnegative-number? v)
  (and (number? v) (>= v 0)))

;; Audit-Fixture #10074 (TEST-F02): a summary's outcome counts must
;; reconcile with its declared file count — pass/fail/timeout/skip that
;; do not sum to file_count mean the evidence is internally inconsistent
;; and cannot back a pass verdict.
(define (counts-reconcile? summary)
  (= (json-ref summary 'file_count 0)
     (+ (or (json-ref summary 'pass 0) 0)
        (or (json-ref summary 'fail 0) 0)
        (or (json-ref summary 'timeout 0) 0)
        (or (json-ref summary 'skip 0) 0))))

;; Audit-Fixture #10074 (TEST-F02): per-file evidence must be present,
;; reconcile with the declared file count, and carry unique paths —
;; re-presented files (duplicate paths) are the "selective verification"
;; shape this contract exists to reject.
(define (file-evidence-valid? payload file-count)
  (define files (json-ref payload 'files #f))
  (and
   (list? files)
   (pair? files)
   (= (length files) file-count)
   (let ([paths (map (lambda (f) (json-ref f 'path #f)) files)])
     (and (andmap string? paths) (andmap non-empty-string? paths) (not (check-duplicates paths))))))

(define (valid-run-record? payload)
  (define summary (json-ref payload 'run_summary #f))
  (define file-count (json-ref summary 'file_count 0))
  (and (hash? payload)
       (string? (json-ref payload 'verdict #f))
       (hash? summary)
       (positive? file-count)
       (andmap nonnegative-number?
               (list (json-ref summary 'pass #f)
                     (json-ref summary 'fail #f)
                     (json-ref summary 'timeout #f)
                     (json-ref summary 'skip #f)
                     (json-ref summary 'wall_clock_seconds #f)))
       (counts-reconcile? summary)
       (file-evidence-valid? payload file-count)))

(define (record-verdict record)
  (cond
    [(lane-record-problem record) "malformed"]
    [(not (valid-run-record? (lane-record-payload record))) "malformed"]
    [else (json-ref (lane-record-payload record) 'verdict "malformed")]))

;; Audit-Fixture #10095 (TEST-F02-R1): a declared verdict must reconcile
;; with the outcome its own evidence derives. A "pass" claim is consistent
;; only when the summary records zero fails and zero timeouts and no
;; per-file entry contradicts a passing outcome (nonzero exit code,
;; recorded failures, or a category that is neither pass nor a legitimate
;; profile skip). Timeout contradictions keep the stronger timeout class;
;; profile skips stay legitimate pass evidence; malformed/incomplete
;; timeout precedence is unchanged.
(define (file-entry-category entry)
  (define category (json-ref entry 'category #f))
  (and (string? category) (string-downcase category)))

(define (file-entry-contradicts-pass? entry)
  (define category (file-entry-category entry))
  (define exit-code (json-ref entry 'exit_code 0))
  (define failures (json-ref entry 'failed 0))
  ;; Audit-Fixture #10095 review: the real producer emits exit_code 5 for
  ;; SKIPPED_BY_PROFILE entries (reporting.rkt skipped-result-exit-code),
  ;; so the skip exemption must cover the exit-code disjunct — a nonzero
  ;; exit alone must not contradict a pass claim for legitimate skips.
  (or (and (number? failures) (> failures 0))
      (and category (not (member category '("pass" "skipped_by_profile"))))
      (and (number? exit-code) (not (= exit-code 0)) (not (equal? category "skipped_by_profile")))))

(define (pass-claim-outcome payload)
  (define summary (json-ref payload 'run_summary (hasheq)))
  (define files (json-ref payload 'files '()))
  (cond
    [(or (> (json-ref summary 'timeout 0) 0)
         (ormap (lambda (entry) (equal? (file-entry-category entry) "timeout")) files))
     "timeout"]
    [(or (> (json-ref summary 'fail 0) 0) (ormap file-entry-contradicts-pass? files)) "fail"]
    [else "pass"]))

(define (record-status record)
  (define verdict (record-verdict record))
  (cond
    ;; Audit-Fixture #10095 (TEST-F02-R1): a "pass" verdict is only
    ;; accepted when the record's own evidence reconciles with it.
    [(equal? verdict "pass") (pass-claim-outcome (lane-record-payload record))]
    ;; Malformed or unreadable evidence is operationally incomplete, not a
    ;; test failure: it must retain the stronger timeout classification.
    [(member verdict '("incomplete" "timeout" "malformed")) "timeout"]
    [else "fail"]))

(define (status-precedence statuses)
  (cond
    [(member "timeout" statuses) "timeout"]
    [(member "fail" statuses) "fail"]
    [else "pass"]))

(define (lane-summary name expected records upstream-result
                      #:expected-sha [expected-sha #f]
                      #:partition-count [partition-count #f])
  (define collected (length records))
  (define record-statuses (map record-status records))
  (define reasons '())
  (define (add-reason! reason)
    (set! reasons (cons reason reasons)))
  (when (not (= collected expected))
    (add-reason! (format "expected ~a evidence record(s), collected ~a" expected collected)))
  (when (member upstream-result '("cancelled" "timed_out"))
    (add-reason! (format "upstream job was ~a" upstream-result)))
  (when (not (member upstream-result '("success" "failure" "cancelled" "timed_out" "skipped")))
    (add-reason! (format "upstream job result is unknown: ~a" upstream-result)))
  ;; Audit-Fixture #10074 (TEST-F02): evidence must attest the commit it
  ;; was produced at (run_summary.run_sha — the field the release lanes
  ;; already enforce). When an expected head SHA is declared, every record
  ;; must attest it — missing or mismatched identity makes the evidence
  ;; unattributable to this run and fails the lane (structurally distinct
  ;; from "incomplete", which stays in the timeout class).
  (define identity-violated? #f)
  (when expected-sha
    (for ([record (in-list records)])
      (define sha
        (json-ref (json-ref (lane-record-payload record) 'run_summary (hasheq)) 'run_sha #f))
      (unless (and (string? sha) (string=? sha expected-sha))
        (set! identity-violated? #t)
        (add-reason! (format "evidence head sha ~a: ~a"
                             (if (string? sha) "mismatch" "missing")
                             (lane-record-source record))))))
  ;; Audit-Fixture #10074 (TEST-F02): the same shard identity must never
  ;; appear on two records — duplicated evidence re-presents one run as two.
  (define duplicate-shard? #f)
  (define shard-identities
    (map (lambda (record)
           (json-ref (json-ref (lane-record-payload record) 'run_summary (hasheq))
                     'shard
                     (lane-record-source record)))
         records))
  (when (check-duplicates shard-identities)
    (set! duplicate-shard? #t)
    (add-reason! "duplicate evidence record for at least one shard identity"))
  ;; Audit-Fixture #10104 (TEST-F02-R2): locally valid Linux records can still
  ;; describe an incomplete partition. Every shard must declare total=expected
  ;; and the records must cover indexes 0..expected-1 exactly — no gaps, no
  ;; out-of-range indexes. This is an evidence-identity (fail) violation; the
  ;; timeout class above keeps precedence for missing or malformed evidence.
  (define partition-violated? #f)
  (when (exact-positive-integer? partition-count)
    (define shards
      (map (lambda (record)
             (json-ref (json-ref (lane-record-payload record) 'run_summary (hasheq))
                       'shard
                       #f))
           records))
    (define indexes
      (for/list ([shard (in-list shards)])
        (and (hash? shard) (json-ref shard 'index #f))))
    (define totals-valid?
      (andmap (lambda (shard)
                (and (hash? shard)
                     (equal? (json-ref shard 'total #f) partition-count)))
              shards))
    (define indexes-valid?
      (and (= (length indexes) partition-count)
           (andmap exact-nonnegative-integer? indexes)
           (equal? (sort indexes <) (build-list partition-count values))))
    (unless (and totals-valid? indexes-valid?)
      (set! partition-violated? #t)
      (add-reason! (format "linux shard partition indexes ~a do not cover 0..~a with total ~a"
                           indexes
                           (sub1 partition-count)
                           partition-count))))
  ;; Audit-Fixture #10104 (TEST-F02-R2): per-record path uniqueness is not
  ;; enough — the same file must not be re-presented by two different shards.
  (define cross-shard-duplicate? #f)
  (when partition-count
    (define seen-paths (make-hash))
    (for ([record (in-list records)])
      (define files (json-ref (lane-record-payload record) 'files '()))
      (when (list? files)
        (for ([path (in-list (filter string? (map (lambda (f) (json-ref f 'path #f)) files)))])
          (define prior (hash-ref seen-paths path #f))
          (when (and prior (not (eq? prior record)))
            (set! cross-shard-duplicate? #t)
            (add-reason! (format "cross-shard duplicate file path: ~a" path)))
          (hash-set! seen-paths path record)))))
  (for ([record (in-list records)]
        [status (in-list record-statuses)])
    (when (and (equal? (record-verdict record) "pass") (not (equal? status "pass")))
      (add-reason! (format "pass verdict contradicted by derived outcome (~a): ~a"
                           status
                           (lane-record-source record))))
    (when (equal? status "timeout")
      (add-reason! (format "unreadable, malformed, or incomplete evidence: ~a"
                           (lane-record-source record))))
    (when (and (equal? status "fail") (not (equal? (record-verdict record) "fail")))
      (add-reason! (format "unexpected record verdict ~a: ~a"
                           (record-verdict record)
                           (lane-record-source record)))))
  (define evidence-status
    (cond
      [(or (not (= collected expected))
           (member upstream-result '("cancelled" "timed_out"))
           (member "timeout" record-statuses))
       "timeout"]
      [(or (not (equal? upstream-result "success"))
           (member "fail" record-statuses)
           identity-violated?
           duplicate-shard?
           partition-violated?
           cross-shard-duplicate?)
       "fail"]
      [else "pass"]))
  (when (and (equal? evidence-status "fail") (not (equal? upstream-result "success")))
    (add-reason! (format "upstream job result is ~a" upstream-result)))
  (when (and (equal? evidence-status "fail") (member "fail" record-statuses))
    (add-reason! "at least one evidence record has verdict fail"))
  (hasheq 'name
          name
          'expected_records
          expected
          'collected_records
          collected
          'upstream_job_result
          upstream-result
          'record_verdicts
          (map record-verdict records)
          'record_sources
          (map lane-record-source records)
          'evidence_classification
          evidence-status
          'status
          evidence-status
          'reasons
          (reverse reasons)))

(define (record-number record key)
  (define summary (json-ref (lane-record-payload record) 'run_summary (hasheq)))
  (define v (json-ref summary key 0))
  (if (nonnegative-number? v) v 0))

(define (unique-strings values)
  (sort (remove-duplicates (filter string? values)) string<?))

(define (matrix-summary shard-records)
  (define valid-shards
    (filter (lambda (record) (valid-run-record? (lane-record-payload record))) shard-records))
  (define (sum key)
    (for/sum ([record (in-list valid-shards)]) (record-number record key)))
  (define (summary-field record key)
    (json-ref (json-ref (lane-record-payload record) 'run_summary (hasheq)) key #f))
  (hasheq
   'shards
   (for/list ([record (in-list valid-shards)])
     (define payload (lane-record-payload record))
     (define summary (json-ref payload 'run_summary (hasheq)))
     (hasheq 'shard
             (json-ref summary 'shard 'null)
             'suite
             (json-ref payload 'suite "unknown")
             'profile
             (json-ref payload 'profile "unknown")
             'runner_mode
             (json-ref summary 'execution_mode "unknown")
             'verdict
             (json-ref payload 'verdict "malformed")
             'pass
             (record-number record 'pass)
             'fail
             (record-number record 'fail)
             'timeout
             (record-number record 'timeout)
             'skip
             (record-number record 'skip)
             'wall_clock_seconds
             (record-number record 'wall_clock_seconds)))
   'totals
   (hasheq 'files
           (sum 'file_count)
           'pass
           (sum 'pass)
           'fail
           (sum 'fail)
           'timeout
           (sum 'timeout)
           'skip
           (sum 'skip)
           'wall_clock_seconds
           (sum 'wall_clock_seconds))
   'suite
   (string-join (unique-strings (map (lambda (r) (json-ref (lane-record-payload r) 'suite #f))
                                     valid-shards))
                ",")
   'profile
   (string-join (unique-strings (map (lambda (r) (json-ref (lane-record-payload r) 'profile #f))
                                     valid-shards))
                ",")
   'runner_mode
   (string-join (unique-strings (map (lambda (r) (summary-field r 'execution_mode)) valid-shards))
                ",")))

(define (evaluate-full-regression #:shard-records shard-records
                                  #:workflows-records workflows-records
                                  #:platform-records platform-records
                                  #:test-result [test-result "unknown"]
                                  #:workflows-result [workflows-result "unknown"]
                                  #:platform-result [platform-result "unknown"]
                                  #:expected-shards [expected-shards required-shard-count]
                                  #:run-url [run-url #f]
                                  #:expected-sha [expected-sha #f])
  (define linux-lane
    (lane-summary "linux-shards"
                  expected-shards
                  shard-records
                  test-result
                  #:expected-sha expected-sha
                  #:partition-count expected-shards))
  (define workflows-lane
    (lane-summary "workflows" 1 workflows-records workflows-result #:expected-sha expected-sha))
  (define platform-lane
    (lane-summary "platform" 1 platform-records platform-result #:expected-sha expected-sha))
  (define required-lanes
    (hasheq 'linux_shards linux-lane 'workflows workflows-lane 'platform platform-lane))
  (define status
    (status-precedence (list (json-ref linux-lane 'status)
                             (json-ref workflows-lane 'status)
                             (json-ref platform-lane 'status))))
  (hash-set* (matrix-summary shard-records)
             'schema_version
             summary-schema-version
             'status
             status
             'generated_at_epoch
             (current-seconds)
             'run_url
             (or run-url 'null)
             'required_lanes
             required-lanes))

(define (read-json-record path)
  (with-handlers ([exn:fail? (lambda (e) (lane-record (path->string path) #f (exn-message e)))])
    (call-with-input-file path (lambda (in) (lane-record (path->string path) (read-json in) #f)))))

(define (json-files-in directory)
  (if (directory-exists? directory)
      (sort (filter (lambda (path) (regexp-match? #px"\\.json$" (path->string path)))
                    (find-files file-exists? directory))
            path<?)
      '()))

(define (make-lane-records directory)
  (map read-json-record (json-files-in directory)))

(define (write-json-file! path payload)
  (call-with-output-file path
                         (lambda (out)
                           (write-json payload out)
                           (newline out))
                         #:exists 'truncate/replace))

(define (write-summary! summary #:out out-path #:matrix-out matrix-path)
  (write-json-file! out-path summary)
  (write-json-file! matrix-path
                    (hasheq 'schema_version
                            (json-ref summary 'schema_version)
                            'status
                            (json-ref summary 'status)
                            'generated_at_epoch
                            (json-ref summary 'generated_at_epoch)
                            'matrix
                            (for/hash ([key '(shards totals suite profile runner_mode)])
                              (values key (json-ref summary key)))))
  summary)

(define (main)
  (define shards-dir #f)
  (define workflows-dir #f)
  (define platform-dir #f)
  (define out-path #f)
  (define matrix-out-path #f)
  (define test-result "unknown")
  (define workflows-result "unknown")
  (define platform-result "unknown")
  (define run-url #f)
  (define expected-shards required-shard-count)
  (define expected-sha #f)
  (command-line
   #:program "full-regression-status.rkt"
   #:once-each [("--shards-dir")
                directory
                "Directory containing Linux-shard JSON evidence"
                (set! shards-dir directory)]
   [("--workflows-dir")
    directory
    "Directory containing workflows-suite JSON evidence"
    (set! workflows-dir directory)]
   [("--platform-dir")
    directory
    "Directory containing macOS-platform JSON evidence"
    (set! platform-dir directory)]
   [("--out") path "Output path for run-summary JSON" (set! out-path path)]
   [("--matrix-out") path "Output path for matrix-summary JSON" (set! matrix-out-path path)]
   [("--test-result") result "GitHub matrix job result" (set! test-result result)]
   [("--workflows-result") result "GitHub workflows-suite job result" (set! workflows-result result)]
   [("--platform-result") result "GitHub macOS platform job result" (set! platform-result result)]
   [("--expected-shards")
    count
    "Expected Linux shard record count"
    (set! expected-shards (string->number count))]
   [("--expected-sha")
    sha
    "Expected commit SHA every evidence record must identify"
    (set! expected-sha sha)]
   [("--run-url") url "GitHub Actions run URL" (set! run-url url)])
  (unless (and shards-dir
               workflows-dir
               platform-dir
               out-path
               matrix-out-path
               (exact-positive-integer? expected-shards))
    (raise-user-error
     'full-regression-status
     "--shards-dir, --workflows-dir, --platform-dir, --out, --matrix-out, and a positive --expected-shards are required"))
  (define summary
    (evaluate-full-regression #:shard-records (make-lane-records shards-dir)
                              #:workflows-records (make-lane-records workflows-dir)
                              #:platform-records (make-lane-records platform-dir)
                              #:test-result test-result
                              #:workflows-result workflows-result
                              #:platform-result platform-result
                              #:expected-shards expected-shards
                              #:run-url run-url
                              #:expected-sha expected-sha))
  (write-summary! summary #:out out-path #:matrix-out matrix-out-path)
  (displayln (json-ref summary 'status)))

(module+ main
  (main))

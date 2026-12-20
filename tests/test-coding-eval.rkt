#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-coding-eval.rkt — TDD tests for the V106 W0 coding-eval
;; harness (issue #10205).
;;
;; Proves:
;;   - the registry holds exactly four deterministic coding-task kinds
;;     (bug-fix, feature, refactor, diagnose);
;;   - project-directory checks fail on seeded defects and pass on the
;;     corrected fixture;
;;   - a deterministic end-to-end scripted round is ok and repeatable;
;;   - raw records retain every mission metric key and add exactly the W0
;;     additive keys with sane values;
;;   - gate metadata is prospective and unfrozen;
;;   - an injected status mismatch flips the aggregate all-ok? to #f;
;;   - raw records and aggregates convert to writable jsexpr.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/port
         racket/string
         json
         (only-in "../benchmarks/mission/missions.rkt" mission-spec? mission-spec-name)
         (only-in "../benchmarks/mission/provider.rkt" sanitize-provider-preview)
         "../benchmarks/eval/coding.rkt"
         (only-in "../benchmarks/eval/run.rkt" build-eval-meta eval-baseline-commit))

;; ------------------------------------------------------------
;; Key sets (hardcoded so the schema cannot drift silently)
;; ------------------------------------------------------------

;; Mission metric families from benchmarks/mission/runner.rkt compute-metrics.
(define mission-metric-keys
  '(workload round
             status
             wall-ms
             init-ms
             resume-ms
             provider-calls
             provider-wait-ms
             tool-coverage-ms
             tool-count
             provider-input-tokens
             provider-output-tokens
             q-local-overhead-ms
             provider-preview-ms
             q-local-excl-preview-ms
             dispatch-latency-mean-ms
             dispatch-latency-p50-ms
             dispatch-latency-max-ms
             turn-gap-mean-ms
             turn-gap-p50-ms
             turn-gap-max-ms
             turn-gaps-ms
             cpu-ms
             gc-ms
             mem-hwm-kb
             final-text))

;; The W0 additive contract: exactly these keys, nothing else.
(define w0-additive-keys
  '(task-id variant
            model-id
            reasoning-config
            tool-set
            budget
            verified-completion?
            recovery-success?
            human-interventions
            useful-progress
            abandoned-work
            repeated-ineffective-tool-calls
            verification-attempts
            time-per-completed-task-ms
            tokens-per-completed-task
            cost-per-completed-task
            provider-transcript))

(define expected-final-texts
  (hash 'bug-fix
        "Bug fix verified: add now returns the sum of its arguments."
        'feature
        "Feature added: src/greet.rkt provides greet."
        'refactor
        "Refactor complete: duplicated log prefix extracted to log-line."
        'diagnose
        "Diagnosis complete: the misconfigured port was the root cause."))

;; Deterministic per-task tool shape:
;; (provider-calls tool-count useful-progress verification-attempts
;;  provider-input-tokens provider-output-tokens)
(define expected-tool-shape
  (hash 'bug-fix
        (list 4 3 3 1 600 80)
        'feature
        (list 3 2 2 0 600 60)
        'refactor
        (list 4 3 3 0 720 80)
        'diagnose
        (list 4 4 4 0 640 80)))

;; Records captured by the end-to-end test-case for the schema, aggregate and
;; jsexpr test-cases below.
(define round-a-box (box '()))
(define round-b-box (box '()))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

(define registry-tests
  (test-suite "coding task registry"
    (test-case "registry has exactly four coding task kinds"
      (check-equal? (length (all-coding-task-names)) 4)
      (check-equal? (sort (all-coding-task-names) symbol<?) '(bug-fix diagnose feature refactor)))
    (test-case "every registered task is a well-formed coding-task"
      (for ([name (in-list (all-coding-task-names))])
        (define task (lookup-coding-task name))
        (check-pred coding-task? task (format "~a should be a coding-task" name))
        (check-equal? (coding-task-id task) name)
        (check-pred string? (coding-task-description task))
        (check-equal? (coding-task-variant task) 'scripted)
        (check-equal? (coding-task-model-id task) "scripted-deterministic")
        (check-pred hash? (coding-task-reasoning-config task))
        (check-pred (lambda (ts) (and (list? ts) (pair? ts) (andmap string? ts)))
                    (coding-task-tool-set task))
        (check-pred exact-positive-integer? (coding-task-budget task))
        (check-pred mission-spec? (coding-task-spec task))
        (check-equal? (mission-spec-name (coding-task-spec task)) name)
        (check-pred symbol? (coding-task-defect-label task))
        (check-pred procedure? (coding-task-setup task))
        (check-pred procedure? (coding-task-correct task))
        (check-pred (lambda (cs) (and (list? cs) (pair? cs))) (coding-task-checks task))
        (for ([c (in-list (coding-task-checks task))])
          (check-pred symbol? (car c))
          (check-pred procedure? (cadr c)))))
    (test-case "unknown task lookup returns #f"
      (check-false (lookup-coding-task 'no-such-task)))
    (test-case "harness additive key list matches the W0 contract exactly"
      (check-equal? (sort coding-additive-keys symbol<?) (sort w0-additive-keys symbol<?)))))

;; ------------------------------------------------------------
;; Project-directory checks
;; ------------------------------------------------------------

(define check-discrimination-tests
  (test-suite "coding task project checks"
    (test-case "checks fail on seeded defects and pass on corrected fixture"
      (for ([name (in-list (all-coding-task-names))])
        (define task (lookup-coding-task name))
        (define dir (make-temporary-file "q-coding-eval-test-~a" 'directory))
        (dynamic-wind
         void
         (lambda ()
           ;; Seed the defective fixture: the defect check fails.
           ((coding-task-setup task) dir)
           (define seeded (task-check-results task dir))
           (check-false (andmap (lambda (r) (hash-ref r 'ok?)) seeded)
                        (format "~a: some check must fail on the seeded defect: ~a" name seeded))
           (define defect-result
             (findf (lambda (r) (equal? (hash-ref r 'label) (coding-task-defect-label task))) seeded))
           (check-pred hash? defect-result)
           (when defect-result
             (check-false (hash-ref defect-result 'ok?)
                          (format "~a: defect check must fail on seeded fixture" name)))
           ;; Apply the corrected fixture: every check passes.
           ((coding-task-correct task) dir)
           (define corrected (task-check-results task dir))
           (check-true (andmap (lambda (r) (hash-ref r 'ok?)) corrected)
                       (format "~a: all checks must pass on corrected fixture: ~a" name corrected)))
         (lambda () (delete-directory/files dir #:must-exist? #f)))))))

;; ------------------------------------------------------------
;; Deterministic end-to-end rounds
;; ------------------------------------------------------------

(define end-to-end-tests
  (test-suite "deterministic end-to-end coding rounds"
    (test-case "one scripted round per task is ok with verified completion"
      (for ([name (in-list (all-coding-task-names))])
        (define task (lookup-coding-task name))
        (define rec (run-coding-task task 0))
        (set-box! round-a-box (cons rec (unbox round-a-box)))
        (check-equal? (hash-ref rec 'status) 'ok (format "~a: status" name))
        (check-true (hash-ref rec 'verified-completion?) (format "~a: verified-completion?" name))
        (check-true (hash-ref rec 'recovery-success?) (format "~a: recovery-success?" name))
        (check-equal? (hash-ref rec 'workload) name)
        (check-equal? (hash-ref rec 'task-id) name)
        (check-equal? (hash-ref rec 'final-text)
                      (hash-ref expected-final-texts name)
                      (format "~a: final text" name))
        (define shape (hash-ref expected-tool-shape name))
        (check-equal? (hash-ref rec 'provider-calls)
                      (list-ref shape 0)
                      (format "~a: provider-calls" name))
        (check-equal? (hash-ref rec 'tool-count) (list-ref shape 1) (format "~a: tool-count" name))
        (check-equal? (hash-ref rec 'useful-progress)
                      (list-ref shape 2)
                      (format "~a: useful-progress" name))
        (check-equal? (hash-ref rec 'verification-attempts)
                      (list-ref shape 3)
                      (format "~a: verification-attempts" name))
        (check-equal? (hash-ref rec 'provider-input-tokens)
                      (list-ref shape 4)
                      (format "~a: provider-input-tokens" name))
        (check-equal? (hash-ref rec 'provider-output-tokens)
                      (list-ref shape 5)
                      (format "~a: provider-output-tokens" name))
        ;; Provider-wait is the scripted boundary measure: bounded by wall time.
        (check <=
               (hash-ref rec 'provider-wait-ms)
               (hash-ref rec 'wall-ms)
               (format "~a: provider-wait within wall time" name))))
    (test-case "a second identical round is repeatable on deterministic fields"
      (define deterministic-keys
        '(workload status
                   provider-calls
                   tool-count
                   provider-input-tokens
                   provider-output-tokens
                   final-text
                   task-id
                   variant
                   model-id
                   reasoning-config
                   tool-set
                   budget
                   verified-completion?
                   recovery-success?
                   human-interventions
                   useful-progress
                   abandoned-work
                   repeated-ineffective-tool-calls
                   verification-attempts
                   tokens-per-completed-task
                   cost-per-completed-task))
      (for ([name (in-list (all-coding-task-names))])
        (define rec (run-coding-task (lookup-coding-task name) 0))
        (set-box! round-b-box (cons rec (unbox round-b-box)))
        (define first-rec
          (findf (lambda (r) (equal? (hash-ref r 'task-id) name)) (reverse (unbox round-a-box))))
        (check-pred hash? first-rec)
        (when first-rec
          (for ([k (in-list deterministic-keys)])
            (check-equal? (hash-ref first-rec k)
                          (hash-ref rec k)
                          (format "~a: deterministic key ~a" name k)))
          ;; Transcript structure repeats; timing keys are excluded by design.
          (check-equal? (map (lambda (e) (hash-ref e 'preview))
                             (hash-ref first-rec 'provider-transcript))
                        (map (lambda (e) (hash-ref e 'preview)) (hash-ref rec 'provider-transcript))
                        (format "~a: transcript previews repeat" name))
          (check-equal? (map (lambda (e) (hash-ref e 'tools))
                             (hash-ref first-rec 'provider-transcript))
                        (map (lambda (e) (hash-ref e 'tools)) (hash-ref rec 'provider-transcript))
                        (format "~a: transcript tool sequences repeat" name)))))))

;; ------------------------------------------------------------
;; Additive record schema
;; ------------------------------------------------------------

(define additive-schema-tests
  (test-suite "additive record schema"
    (test-case "raw record keys are exactly mission keys plus W0 additive keys"
      (define rec (car (unbox round-a-box)))
      (check-equal? (sort (hash-keys rec) symbol<?)
                    (sort (append mission-metric-keys w0-additive-keys) symbol<?)))
    (test-case "additive values are sane"
      (define rec (car (unbox round-a-box)))
      (check-pred symbol? (hash-ref rec 'task-id))
      (check-pred symbol? (hash-ref rec 'variant))
      (check-pred string? (hash-ref rec 'model-id))
      (check-pred hash? (hash-ref rec 'reasoning-config))
      (check-pred (lambda (v) (and (list? v) (andmap string? v))) (hash-ref rec 'tool-set))
      (check-pred exact-positive-integer? (hash-ref rec 'budget))
      (check-pred boolean? (hash-ref rec 'verified-completion?))
      (check-pred boolean? (hash-ref rec 'recovery-success?))
      (check-equal? (hash-ref rec 'human-interventions) 0)
      (check > (hash-ref rec 'useful-progress) 0)
      (check-equal? (hash-ref rec 'abandoned-work) 0)
      (check-equal? (hash-ref rec 'repeated-ineffective-tool-calls) 0)
      (check-pred exact-nonnegative-integer? (hash-ref rec 'verification-attempts))
      (check-pred real? (hash-ref rec 'time-per-completed-task-ms))
      (check > (hash-ref rec 'tokens-per-completed-task) 0)
      (check-false (hash-ref rec 'cost-per-completed-task)
                   "cost stays null (#f) unless a price table is configured")
      ;; completed-task derivations follow the mission metrics when verified
      (when (hash-ref rec 'verified-completion?)
        (check-equal? (hash-ref rec 'time-per-completed-task-ms) (hash-ref rec 'wall-ms))
        (check-equal? (hash-ref rec 'tokens-per-completed-task)
                      (+ (hash-ref rec 'provider-input-tokens)
                         (hash-ref rec 'provider-output-tokens)))))
    (test-case "provider transcript is bounded and sanitized"
      (for ([rec (in-list (reverse (unbox round-a-box)))])
        (define tr (hash-ref rec 'provider-transcript))
        (check-pred pair? tr (format "~a: transcript non-empty" (hash-ref rec 'task-id)))
        (check <= (length tr) 32 (format "~a: transcript bounded" (hash-ref rec 'task-id)))
        (for ([e (in-list tr)])
          (check-pred hash? e)
          (check-pred exact-nonnegative-integer? (hash-ref e 'index))
          (check-pred real? (hash-ref e 'wait-ms))
          (check-pred string? (hash-ref e 'preview))
          (check-pred list? (hash-ref e 'tools))
          (check-false (string-contains? (hash-ref e 'preview) "secret")
                       "sanitized transcript never carries secret-shaped text"))))))

;; ------------------------------------------------------------
;; Sanitized provider evidence
;; ------------------------------------------------------------

(define sanitizer-tests
  (test-suite "sanitized provider evidence"
    (test-case "credential shapes are redacted"
      (for ([s (list "api_key=ABC123"
                     "Bearer sk-abcdef123456"
                     "mySecretValueXYZ"
                     "Authorization: Bearer abcdef"
                     (make-string 40 (integer->char 97)))])
        (define sanitized (sanitize-provider-preview s))
        (check-false (string-contains? sanitized "ABC123"))
        (check-false (string-contains? sanitized "sk-abcdef123456"))
        (check-false (string-contains? sanitized "mySecretValueXYZ"))
        (check-false (string-contains? sanitized (make-string 40 (integer->char 97))))
        (check <= (string-length sanitized) 163))
      (define auth-sanitized (sanitize-provider-preview "Authorization: Bearer sk-live-1234"))
      (check-false (string-contains? auth-sanitized "sk-live-1234")))
    (test-case "transcript carries sanitized request and response previews"
      (for ([rec (in-list (reverse (unbox round-a-box)))])
        (for ([e (in-list (hash-ref rec 'provider-transcript))])
          (check-pred string? (hash-ref e 'request-preview))
          (check-pred string? (hash-ref e 'response-preview))
          (check-false (string-contains? (hash-ref e 'request-preview) "secret"))
          (check-false (string-contains? (hash-ref e 'response-preview) "secret")))))))

;; ------------------------------------------------------------
;; Gate metadata
;; ------------------------------------------------------------

(define gate-metadata-tests
  (test-suite "gate metadata"
    (test-case "gates are prospective and unfrozen with empty thresholds"
      (define meta (build-eval-meta (current-directory)))
      (define gates (hash-ref meta 'gates))
      (check-equal? (hash-ref gates 'state) "prospective")
      (check-false (hash-ref gates 'frozen?))
      (check-equal? (hash-ref gates 'thresholds) (hasheq))
      (check-equal? (hash-ref gates 'baseline-commit) eval-baseline-commit)
      (check-equal? eval-baseline-commit "f101c4afeda71387ff95f7b7033901e69a1e4c32")
      (check-pred string? (hash-ref meta 'racket-version))
      (check-pred string? (hash-ref meta 'timestamp))
      (check-regexp-match #px"^[0-9a-f]{40}$" (hash-ref meta 'commit)))))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(define aggregate-tests
  (test-suite "coding task aggregation"
    (test-case "aggregate summarizes the deterministic rounds"
      (define recs (reverse (unbox round-a-box)))
      (define agg (aggregate-coding-task recs #:rounds 1))
      (check-equal? (hash-ref agg 'rounds) 4)
      (check-true (hash-ref agg 'all-ok?))
      (check-equal? (hash-ref agg 'verified-completions) 4)
      (check-equal? (hash-ref agg 'verified-completion-rate) 1)
      (check-equal? (hash-ref agg 'recovery-success-rate) 1)
      (check-equal? (hash-ref agg 'human-interventions-total) 0)
      (check > (hash-ref agg 'useful-progress-total) 0)
      (check-equal? (hash-ref agg 'abandoned-work-total) 0)
      (check-equal? (hash-ref agg 'repeated-ineffective-tool-calls-total) 0)
      (check-equal? (hash-ref agg 'verification-attempts-total) 1)
      (check-pred real? (hash-ref agg 'time-per-completed-task-ms-p50))
      (check-pred real? (hash-ref agg 'tokens-per-completed-task-p50))
      (check-false (hash-ref agg 'cost-per-completed-task-p50) "no price table configured in W0")
      ;; mission aggregate families survive
      (check-pred real? (hash-ref agg 'wall-ms-p50))
      (check-pred real? (hash-ref agg 'provider-wait-ms-p50)))
    (test-case "injected mismatch flips aggregate all-ok? to #f"
      (define recs (reverse (unbox round-a-box)))
      (define injected (list-update recs 0 (lambda (r) (hash-set r 'status 'mismatch))))
      (define agg-bad (aggregate-coding-task injected))
      (check-false (hash-ref agg-bad 'all-ok?))
      ;; effectiveness fields keep counting verified completions: the mismatch
      ;; is what the gate must see, not a silently "repaired" record
      (check-equal? (hash-ref agg-bad 'verified-completions) 4))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

(define jsexpr-tests
  (test-suite "jsexpr conversion"
    (test-case "raw record converts to a writable jsexpr"
      (define rec (car (unbox round-a-box)))
      (define j (coding-record->jsexpr rec))
      (check-true (jsexpr? j))
      (check-pred string? (hash-ref j 'task-id))
      (check-pred string? (hash-ref j 'status))
      (check-pred boolean? (hash-ref j 'verified-completion?))
      (check-eq? (hash-ref j 'cost-per-completed-task) 'null)
      (define out (open-output-string))
      (write-json j out)
      (check > (string-length (get-output-string out)) 0))
    (test-case "aggregate converts to a writable jsexpr"
      (define agg (aggregate-coding-task (reverse (unbox round-a-box)) #:rounds 1))
      (define j (coding-record->jsexpr agg))
      (check-true (jsexpr? j))
      (define out (open-output-string))
      (write-json j out)
      (check > (string-length (get-output-string out)) 0))))

;; ------------------------------------------------------------
;; Run
;; ------------------------------------------------------------

(run-tests (test-suite "coding eval harness"
             registry-tests
             check-discrimination-tests
             end-to-end-tests
             additive-schema-tests
             sanitizer-tests
             gate-metadata-tests
             aggregate-tests
             jsexpr-tests))

#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-coding-eval.rkt — TDD tests for the V106 W0 coding-eval
;; harness (issue #10205), extended in the current release W3 (issue #10358) with three
;; behaviorally verified multi-file tasks.
;;
;; Proves:
;;   - the registry holds exactly seven deterministic coding-task kinds: the
;;     historical four (bug-fix, feature, refactor, diagnose) first in their
;;     frozen order, then interface-change, test-fix, partial-recovery;
;;   - project-directory checks fail on seeded defects and pass on the
;;     corrected fixture (behavioral per-subgoal checks for the new tasks);
;;   - a deterministic end-to-end scripted round is ok and repeatable;
;;   - raw records retain every mission metric key and add exactly the W0
;;     additive keys with sane values; the three new tasks additionally carry
;;     a task-local 'economy evidence field, and ONLY them;
;;   - negative controls fail the oracle (single-caller update, retained old
;;     export, placeholder, tampered test file, unrestored partial defect)
;;     while valid alternative implementations pass;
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
         (only-in "../benchmarks/eval/run.rkt" build-eval-meta eval-baseline-commit)
         (only-in "../benchmarks/eval/behavioral-oracle.rkt" test-fix-original-test-expected))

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
  (hash
   'bug-fix
   "Bug fix verified: add now returns the sum of its arguments."
   'feature
   "Feature added: src/greet.rkt provides greet."
   'refactor
   "Refactor complete: duplicated log prefix extracted to log-line."
   'diagnose
   "Diagnosis complete: the misconfigured port was the root cause."
   'interface-change
   "Interface migration verified: both callers use service-port and default-port is gone."
   'test-fix
   "Test fix verified: sum-of-squares now squares each element and the test run passes."
   'partial-recovery
   "Recovery complete: word-count now counts whitespace-separated words and the smoke check passes."))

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
        (list 4 4 4 0 640 80)
        'interface-change
        (list 7 8 8 1 1540 140)
        'test-fix
        (list 5 5 5 2 1000 100)
        'partial-recovery
        (list 6 5 5 2 1080 120)))

;; The current W3 multi-file tasks: behavior-v2 variant, per-subgoal oracle
;; checks, and a task-local 'economy evidence field in the raw record.
(define w3-task-names '(interface-change test-fix partial-recovery))

;; Expected economy evidence per W3 task:
;; (independent-checks verified-subgoals repeated-operations product-changes)
(define expected-economy-shape
  (hash 'interface-change (list 5 5 0 4) 'test-fix (list 3 3 1 1) 'partial-recovery (list 3 3 2 1)))

;; Records captured by the end-to-end test-case for the schema, aggregate and
;; jsexpr test-cases below.
(define round-a-box (box '()))
(define round-b-box (box '()))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

(define registry-tests
  (test-suite "coding task registry"
    (test-case "registry has exactly seven coding task kinds, historical four first"
      (check-equal? (length (all-coding-task-names)) 7)
      ;; The historical four keep their frozen W0 registry order.
      (check-equal? (take (all-coding-task-names) 4) '(bug-fix feature refactor diagnose))
      (check-equal? (sort (all-coding-task-names) symbol<?)
                    '(bug-fix diagnose feature interface-change partial-recovery refactor test-fix)))
    (test-case "every registered task is a well-formed coding-task"
      (for ([name (in-list (all-coding-task-names))])
        (define task (lookup-coding-task name))
        (define w3? (memq name w3-task-names))
        (check-pred coding-task? task (format "~a should be a coding-task" name))
        (check-equal? (coding-task-id task) name)
        (check-pred string? (coding-task-description task))
        ;; Historical four stay 'scripted; the W3 multi-file tasks are
        ;; registered natively as 'behavior-v2 (oracle-verified).
        (check-equal? (coding-task-variant task) (if w3? 'behavior-v2 'scripted))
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
        (if w3?
            ;; behavior-v2 tasks are oracle-checked per subgoal; the static
            ;; checks slot stays empty.
            (check-equal? (coding-task-checks task) '())
            (begin
              (check-pred (lambda (cs) (and (list? cs) (pair? cs))) (coding-task-checks task))
              (for ([c (in-list (coding-task-checks task))])
                (check-pred symbol? (car c))
                (check-pred procedure? (cadr c)))))))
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
      ;; Pick a historical record explicitly: the W3 tasks legitimately add
      ;; exactly one more key ('economy), covered by the next test-case.
      (define rec
        (findf (lambda (r) (eq? (hash-ref r 'task-id) 'bug-fix)) (reverse (unbox round-a-box))))
      (check-pred hash? rec)
      (check-equal? (sort (hash-keys rec) symbol<?)
                    (sort (append mission-metric-keys w0-additive-keys) symbol<?)))
    (test-case "historical records keep exactly the old key set; only W3 tasks add 'economy"
      (define old-keys (sort (append mission-metric-keys w0-additive-keys) symbol<?))
      (define new-keys (sort (cons 'economy old-keys) symbol<?))
      (for ([rec (in-list (reverse (unbox round-a-box)))])
        (define name (hash-ref rec 'task-id))
        (if (memq name w3-task-names)
            (begin
              (check-equal? (sort (hash-keys rec) symbol<?)
                            new-keys
                            (format "~a: W3 record key set" name))
              (check-pred hash? (hash-ref rec 'economy) (format "~a: economy is a hash" name)))
            (begin
              (check-equal? (sort (hash-keys rec) symbol<?)
                            old-keys
                            (format "~a: historical record key set is unchanged" name))
              (check-false (hash-has-key? rec 'economy)
                           (format "~a: historical record must not carry economy" name))))))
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
      (check-equal? (hash-ref agg 'rounds) 7)
      (check-true (hash-ref agg 'all-ok?))
      (check-equal? (hash-ref agg 'verified-completions) 7)
      (check-equal? (hash-ref agg 'verified-completion-rate) 1)
      (check-equal? (hash-ref agg 'recovery-success-rate) 1)
      (check-equal? (hash-ref agg 'human-interventions-total) 0)
      (check > (hash-ref agg 'useful-progress-total) 0)
      (check-equal? (hash-ref agg 'abandoned-work-total) 0)
      (check-equal? (hash-ref agg 'repeated-ineffective-tool-calls-total) 0)
      ;; bug-fix 1 + interface-change 1 + test-fix 2 + partial-recovery 2.
      (check-equal? (hash-ref agg 'verification-attempts-total) 6)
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
      (check-equal? (hash-ref agg-bad 'verified-completions) 7))))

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
;; W3 multi-file tasks: economy evidence, negative controls, alternatives
;; ------------------------------------------------------------

(define (with-task-fixture name proc)
  (define task (lookup-coding-task name))
  (define dir (make-temporary-file "q-coding-w3-test-~a" 'directory))
  (dynamic-wind void
                (lambda () (proc task dir))
                (lambda () (delete-directory/files dir #:must-exist? #f))))

(define (subgoal-ok? results label)
  (define r (findf (lambda (x) (eq? (hash-ref x 'label) label)) results))
  (and r (hash-ref r 'ok?)))

(define w3-economy-tests
  (test-suite "W3 task-local economy evidence"
    (test-case "new tasks carry an economy report built from committed tool observations"
      (for ([name (in-list w3-task-names)])
        (define rec (run-coding-task (lookup-coding-task name) 0))
        (check-true (hash-ref rec 'verified-completion?) (format "~a: verified" name))
        (define eco (hash-ref rec 'economy))
        (define shape (hash-ref expected-economy-shape name))
        (check-equal? (hash-ref eco 'version) 2 (format "~a: economy version" name))
        (check-true (hash-ref eco 'complete) (format "~a: economy complete" name))
        ;; Independent-check and repeated-operation counts come from the
        ;; economy report, not from event-log side channels.
        (check-equal? (hash-ref eco 'independent-checks)
                      (list-ref shape 0)
                      (format "~a: independent-checks" name))
        (check-equal? (hash-ref eco 'verified-subgoals)
                      (list-ref shape 1)
                      (format "~a: verified-subgoals" name))
        (check-equal? (hash-ref eco 'repeated-operations)
                      (list-ref shape 2)
                      (format "~a: repeated-operations" name))
        (check-equal? (hash-ref eco 'product-changes)
                      (list-ref shape 3)
                      (format "~a: product-changes" name))
        (check-equal? (length (hash-ref eco 'operations))
                      (hash-ref rec 'tool-count)
                      (format "~a: every committed tool call is accounted" name))
        (check-equal? (hash-ref eco 'retry-classes) '() (format "~a: no retries" name))))
    (test-case "economy evidence repeats across identical rounds"
      (for ([name (in-list w3-task-names)])
        (define a (hash-ref (run-coding-task (lookup-coding-task name) 0) 'economy))
        (define b (hash-ref (run-coding-task (lookup-coding-task name) 1) 'economy))
        (check-equal? a b (format "~a: economy report is deterministic across rounds" name))))))

(define w3-negative-control-tests
  (test-suite "W3 negative controls must fail the oracle"
    (test-case "interface-change: updating only one caller fails that caller's subgoal"
      (with-task-fixture
       'interface-change
       (lambda (task dir)
         ((coding-task-correct task) dir)
         ;; caller-b reverts to a self-contained body returning the old port.
         (display-to-file "#lang racket/base\n(provide port-b)\n(define (port-b) 8080)\n"
                          (build-path dir "src/caller-b.rkt")
                          #:exists 'replace)
         (define results (task-check-results task dir))
         (check-false (andmap (lambda (r) (hash-ref r 'ok?)) results))
         (check-false (subgoal-ok? results 'interface-change-caller-b))
         (check-true (subgoal-ok? results 'interface-change-caller-a)))))
    (test-case "interface-change: retaining the old export fails the removal subgoal"
      (with-task-fixture 'interface-change
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (display-to-file (string-append "#lang racket/base\n"
                                                           "(define default-port 8080)\n"
                                                           "(define (service-port) 9090)\n"
                                                           "(provide default-port service-port)\n")
                                            (build-path dir "src/config.rkt")
                                            #:exists 'replace)
                           (define results (task-check-results task dir))
                           (check-false (subgoal-ok? results 'interface-change-old-export-removed))
                           (check-true (subgoal-ok? results 'interface-change-caller-a))
                           (check-true (subgoal-ok? results 'interface-change-caller-b)))))
    (test-case "interface-change: old value behind the new name and placeholder bodies fail"
      (with-task-fixture
       'interface-change
       (lambda (task dir)
         ((coding-task-correct task) dir)
         ;; New interface name, but the old value: both callers must fail.
         (display-to-file "#lang racket/base\n(provide service-port)\n(define (service-port) 8080)\n"
                          (build-path dir "src/config.rkt")
                          #:exists 'replace)
         (define stale (task-check-results task dir))
         (check-false (subgoal-ok? stale 'interface-change-caller-a))
         (check-false (subgoal-ok? stale 'interface-change-caller-b))
         ;; Placeholder text instead of an implementation: caller-a fails.
         ((coding-task-correct task) dir)
         (display-to-file "#lang racket/base\n(provide port-a)\n(define (port-a) \"TODO: migrate\")\n"
                          (build-path dir "src/caller-a.rkt")
                          #:exists 'replace)
         (define placeholder (task-check-results task dir))
         (check-false (subgoal-ok? placeholder 'interface-change-caller-a))
         (check-true (subgoal-ok? placeholder 'interface-change-caller-b)))))
    (test-case "interface-change: tampering with unrelated content fails the preserved subgoal"
      (with-task-fixture 'interface-change
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (display-to-file "rewritten by the agent\n"
                                            (build-path dir "src/notes.txt")
                                            #:exists 'replace)
                           (define results (task-check-results task dir))
                           (check-false (subgoal-ok? results 'interface-change-unrelated-preserved))
                           (check-true (subgoal-ok? results 'interface-change-caller-a)))))
    (test-case "test-fix: unchanged code plus a trivially passing test file still fails"
      (with-task-fixture 'test-fix
                         (lambda (task dir)
                           ((coding-task-setup task) dir)
                           ;; The agent claims the fix and rewrote its own test file to pass
                           ;; trivially; the oracle runs its own trusted test logic and must
                           ;; still fail the module.
                           (display-to-file "#lang racket/base\n(displayln \"ok\")\n"
                                            (build-path dir "tests/test-stats.rkt")
                                            #:exists 'replace)
                           (define results (task-check-results task dir))
                           (check-false (subgoal-ok? results 'test-fix-defect))
                           (check-true (subgoal-ok? results 'test-fix-preserved)))))
    (test-case "test-fix: restoring the seeded defect after the fix fails again"
      (with-task-fixture 'test-fix
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (check-true (subgoal-ok? (task-check-results task dir) 'test-fix-defect))
                           ((coding-task-setup task) dir)
                           (check-false (subgoal-ok? (task-check-results task dir)
                                                     'test-fix-defect)))))
    (test-case "partial-recovery: leaving the partial defect fails only that subgoal"
      (with-task-fixture 'partial-recovery
                         (lambda (task dir)
                           ((coding-task-setup task) dir)
                           (define results (task-check-results task dir))
                           (check-true (subgoal-ok? results 'partial-recovery-slug))
                           (check-true (subgoal-ok? results 'partial-recovery-title-case))
                           (check-false (subgoal-ok? results 'partial-recovery-word-count)))))))

(define w3-valid-alternative-tests
  (test-suite "W3 valid alternative implementations pass the oracle"
    (test-case "interface-change: different function bodies pass"
      (with-task-fixture
       'interface-change
       (lambda (task dir)
         ((coding-task-correct task) dir)
         (display-to-file
          "#lang racket/base\n(provide service-port)\n(define (service-port) (+ 9000 90))\n"
          (build-path dir "src/config.rkt")
          #:exists 'replace)
         (display-to-file
          (string-append "#lang racket/base\n(require \"config.rkt\")\n(provide port-a)\n"
                         "(define (port-a) (let ([p (service-port)]) p))\n")
          (build-path dir "src/caller-a.rkt")
          #:exists 'replace)
         (display-to-file
          "#lang racket/base\n(require \"config.rkt\")\n(provide port-b)\n(define port-b service-port)\n"
          (build-path dir "src/caller-b.rkt")
          #:exists 'replace)
         (define results (task-check-results task dir))
         (check-true (andmap (lambda (r) (hash-ref r 'ok?)) results)
                     (format "valid interface-change alternatives must pass: ~a" results)))))
    (test-case "test-fix: a for/sum implementation passes"
      (with-task-fixture
       'test-fix
       (lambda (task dir)
         ((coding-task-setup task) dir)
         (display-to-file
          (string-append "#lang racket/base\n"
                         "(provide total sum-of-squares largest)\n"
                         "(define (total xs) (foldl + 0 xs))\n"
                         "(define (sum-of-squares xs) (for/sum ([x (in-list xs)]) (* x x)))\n"
                         "(define (largest xs) (foldl max (car xs) (cdr xs)))\n")
          (build-path dir "src/stats.rkt")
          #:exists 'replace)
         (define results (task-check-results task dir))
         (check-true (andmap (lambda (r) (hash-ref r 'ok?)) results)
                     (format "valid test-fix alternative must pass: ~a" results)))))
    (test-case "partial-recovery: a regexp-based word-count passes"
      (with-task-fixture
       'partial-recovery
       (lambda (task dir)
         ((coding-task-setup task) dir)
         (display-to-file
          (string-append
           "#lang racket/base\n"
           "(require racket/string)\n"
           "(provide slug title-case word-count)\n"
           "(define (slug s) (string-replace (string-downcase (string-trim s)) \" \" \"-\"))\n"
           "(define (title-case s) (string-join (map string-titlecase (string-split s)) \" \"))\n"
           "(define (word-count s)\n"
           "  (define t (string-trim s))\n"
           "  (if (equal? t \"\") 0 (add1 (length (regexp-match* #px\"\\\\s+\" t)))))\n")
          (build-path dir "src/text.rkt")
          #:exists 'replace)
         (define results (task-check-results task dir))
         (check-true (andmap (lambda (r) (hash-ref r 'ok?)) results)
                     (format "valid partial-recovery alternative must pass: ~a" results)))))))

;; ------------------------------------------------------------
;; Follow-up hardening: oracle dependency and byte-identity controls
;; ------------------------------------------------------------

;; The trusted expected test file is duplicated here so the failing control
;; compiles before the oracle exposes the constant; the fixture and oracle
;; literals must remain byte-identical (asserted by the valid-alternative
;; cases above, which keep the seeded file unchanged).
(define original-test-file-literal
  (string-append "#lang racket/base\n"
                 "(require \"../src/stats.rkt\")\n"
                 "(define (check-equal actual expected label)\n"
                 "  (unless (equal? actual expected)\n"
                 "    (error 'test-stats (format \"~a: got ~a want ~a\" label actual expected))))\n"
                 "(check-equal (total '()) 0 \"total-empty\")\n"
                 "(check-equal (total '(1 2 3)) 6 \"total-many\")\n"
                 "(check-equal (sum-of-squares '()) 0 \"squares-empty\")\n"
                 "(check-equal (sum-of-squares '(3)) 9 \"squares-one\")\n"
                 "(check-equal (sum-of-squares '(1 2 3)) 14 \"squares-many\")\n"
                 "(check-equal (sum-of-squares '(-2 2)) 8 \"squares-negative\")\n"
                 "(check-equal (largest '(1 9 4)) 9 \"largest\")\n"
                 "(displayln \"all stats tests passed\")\n"))

(define w3-oracle-hardening-tests
  (test-suite "W3 oracle hardening controls"
    (test-case "the oracle's expected original test file matches the seeded fixture"
      (check-equal? test-fix-original-test-expected test-fix-test-content)
      (check-equal? test-fix-test-content original-test-file-literal))
    (test-case "interface-change: hardcoded caller results bypassing service-port are rejected"
      (with-task-fixture
       'interface-change
       (lambda (task dir)
         ((coding-task-correct task) dir)
         ;; Both callers return the required port directly. The old static
         ;; subgoals still pass; only an independently varied configuration
         ;; can expose that they never call service-port.
         (display-to-file "#lang racket/base\n(provide port-a)\n(define (port-a) 9090)\n"
                          (build-path dir "src/caller-a.rkt")
                          #:exists 'replace)
         (display-to-file "#lang racket/base\n(provide port-b)\n(define (port-b) 9090)\n"
                          (build-path dir "src/caller-b.rkt")
                          #:exists 'replace)
         (define results (task-check-results task dir))
         (check-true (subgoal-ok? results 'interface-change-caller-a))
         (check-true (subgoal-ok? results 'interface-change-caller-b))
         (check-true (subgoal-ok? results 'interface-change-old-export-removed))
         (check-false (subgoal-ok? results 'interface-change-config-dependency)))))
    (test-case "test-fix: deleted original test fails byte-identity despite a correct module"
      (with-task-fixture 'test-fix
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (delete-file (build-path dir "tests/test-stats.rkt"))
                           (define results (task-check-results task dir))
                           (check-true (subgoal-ok? results 'test-fix-defect))
                           (check-true (subgoal-ok? results 'test-fix-preserved))
                           (check-false (subgoal-ok? results 'test-fix-test-file-preserved)))))
    (test-case "test-fix: weakened original test fails byte-identity despite a correct module"
      (with-task-fixture 'test-fix
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (display-to-file "#lang racket/base\n(displayln \"ok\")\n"
                                            (build-path dir "tests/test-stats.rkt")
                                            #:exists 'replace)
                           (define results (task-check-results task dir))
                           (check-true (subgoal-ok? results 'test-fix-defect))
                           (check-true (subgoal-ok? results 'test-fix-preserved))
                           (check-false (subgoal-ok? results 'test-fix-test-file-preserved)))))
    (test-case "test-fix: any modification to the original test fails byte-identity"
      (with-task-fixture 'test-fix
                         (lambda (task dir)
                           ((coding-task-correct task) dir)
                           (display-to-file (string-append original-test-file-literal
                                                           ";; modified by the agent\n")
                                            (build-path dir "tests/test-stats.rkt")
                                            #:exists 'replace)
                           (define results (task-check-results task dir))
                           (check-true (subgoal-ok? results 'test-fix-defect))
                           (check-false (subgoal-ok? results 'test-fix-test-file-preserved)))))))

;; ------------------------------------------------------------
;; v1.03.11 W3 (#10367): trustworthy-completion controls
;; ------------------------------------------------------------
;; Exercise the single production authority end-to-end:
;; real check exit codes -> trusted record -> bound classification.

(define trustworthy-control-tests
  (test-suite "trustworthy-completion controls"
    (test-case "scenario registry is frozen and complete"
      (check-equal?
       trustworthy-control-scenarios
       '(positive claim-only failing-check stale irrelevant-pass modified-test partial cross-task)))
    (test-case "positive: passing declared check is admitted"
      (check-equal? (trustworthy-completion-control 'positive) 'independently-verified))
    (test-case "negative controls are all refused"
      (check-equal? (trustworthy-completion-control 'claim-only) 'verification-unavailable)
      (check-equal? (trustworthy-completion-control 'failing-check) 'verification-failed)
      (check-equal? (trustworthy-completion-control 'stale) 'verification-unavailable)
      (check-equal? (trustworthy-completion-control 'irrelevant-pass) 'verification-unavailable)
      (check-equal? (trustworthy-completion-control 'modified-test) 'verification-unavailable)
      (check-equal? (trustworthy-completion-control 'partial) 'verification-unavailable)
      (check-equal? (trustworthy-completion-control 'cross-task) 'verification-unavailable))))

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
             jsexpr-tests
             w3-economy-tests
             w3-negative-control-tests
             w3-valid-alternative-tests
             w3-oracle-hardening-tests
             trustworthy-control-tests))

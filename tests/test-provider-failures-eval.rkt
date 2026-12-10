#lang racket

;; @speed fast  ;; @suite default

;; tests/test-provider-failures-eval.rkt — TDD tests for the v1.02.06 W3
;; provider-failure harness schema, CLI/JSON envelope, and the
;; behavior-preserving direct-run of the legacy mission benchmark
;; (issue #10208).
;;
;; Proves:
;;   - the registry holds exactly the five planned deterministic
;;     provider-failure scenarios (two controls, quota budget, partial
;;     recovery, compound cancel);
;;   - every raw scenario record carries exactly the W3 additive schema with
;;     typed values and structural invariants (spawn-count 0, no human
;;     interventions, terminated rounds);
;;   - gate metadata is prospective and unfrozen (the exact W0 state);
;;   - aggregation counts red/inconclusive rounds per scenario and converts
;;     to writable jsexpr through the W0 projector;
;;   - the CLI (--list, one round with --out) emits the W0 JSON envelope;
;;   - benchmarks/mission/provider-failures.rkt is requirable without side
;;     effects and its direct-run JSON output (five legacy scenarios) is
;;     unchanged by the W3 module+ main refactor.

(require rackunit
         racket/file
         racket/list
         racket/runtime-path
         racket/string
         json
         (only-in "../benchmarks/eval/run.rkt" build-eval-meta eval-baseline-commit)
         (only-in "../benchmarks/eval/provider-failures.rkt"
                  provider-failure-scenario?
                  provider-failure-scenario-id
                  provider-failure-scenario-kind
                  provider-failure-scenario-expected
                  provider-failure-scenario-description
                  provider-failure-scenario-run
                  provider-failure-record-keys
                  all-provider-failure-scenario-ids
                  all-provider-failure-scenario-names
                  lookup-provider-failure-scenario
                  run-provider-failure-scenario
                  provider-failure-record-red-reasons
                  aggregate-provider-failures
                  provider-failure-record->jsexpr)
         (only-in "../benchmarks/mission/provider-failures.rkt" run-scenario)
         (only-in "../llm/provider-errors.rkt" raise-provider-error)
         (only-in "../util/version.rkt" q-version))

(define-runtime-path here ".")
(define repo-root (simplify-path (build-path here "..")))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario-record id [round 0])
  (run-provider-failure-scenario (lookup-provider-failure-scenario id) round))

(define (nat? v)
  (and (exact-nonnegative-integer? v) #t))

;; The W3 additive contract, hardcoded so the schema cannot drift silently
;; (mirrors PLAN-V1.02.06-W3.md exactly).
(define w3-additive-keys
  '(scenario-id kind
                variant
                round
                status
                reason
                budget
                max-retries
                stall-max-consecutive
                ceiling-secs
                sleep-scale
                random-source
                attempts
                retry-count
                retry-error-types
                retry-delays
                final-outcome
                final-condition
                error-category
                error-status-code
                error-context-keys
                retry-exhausted?
                retry-cancelled?
                cancellation-caught?
                cancel-event?
                cancel-event-attempt
                cancel-at-adaptation?
                partial-recovery?
                partial-chars
                partial-recovery-chars
                continuation-injections
                partial-messages-final?
                adaptive-events
                adapted?
                adaptation-attempts
                overflow-events
                overflow-recovery-calls
                overflow-compact-calls
                request-fingerprints
                request-bytes-stable?
                identity-stable?
                health-tracker?
                health-failures
                health-successes
                provider-healthy?
                provider-calls
                provider-wait-ms
                provider-input-tokens
                provider-output-tokens
                no-replay-after-cancel?
                no-unattributed-retry?
                spawn-count
                human-interventions
                terminated?
                invariant-violation?
                red-reason))

(define planned-scenario-ids
  '(control-transient-5xx-recovers persistent-quota-campaign-budget
                                   transient-5xx-partial-recovery
                                   cancel-during-adaptive-overflow
                                   auth-not-retried-control))

;; Records captured by the end-to-end test-case for the schema, aggregate,
;; jsexpr and red-predicate test-cases below.
(define records-box (box '()))

;; git-head-sha: run `git -C <dir> rev-parse HEAD`; the trimmed sha string,
;; or #f when <dir> is not a repository / git is unavailable. Mirrors the
;; shape of W0's internal git-head-safe probe without importing it.
(define (git-head-sha dir)
  (define git (find-executable-path "git"))
  (if (not git)
      #f
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (define-values (p stdout stdin stderr)
          (subprocess #f #f #f git "-C" (path->string dir) "rev-parse" "HEAD"))
        (define line (read-line stdout))
        (close-output-port stdin)
        (close-input-port stdout)
        (close-input-port stderr)
        (subprocess-wait p)
        (and (string? line)
             (regexp-match #px"^[0-9a-f]{40}$" (string-trim line))
             (string-trim line)))))

(define (repo-dir-for-meta)
  repo-root)

;; Run a CLI module as a real subprocess. Returns (values exit-code stdout).
;; #:quiet? suppresses the failure diagnostic (for expected-failure cases).
(define (run-cli! module-path args #:quiet? [quiet? #f])
  (define so (open-output-string))
  (define se (open-output-string))
  (define code
    (parameterize ([current-output-port so]
                   [current-error-port se])
      (apply system*/exit-code (find-system-path 'exec-file) (path->string module-path) args)))
  (unless (or quiet? (zero? code))
    (eprintf "CLI ~a failed (~a): ~a\n" module-path code (get-output-string se)))
  (values code (get-output-string so)))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

(test-case "registry holds exactly the five planned provider-failure scenarios"
  (define ids (all-provider-failure-scenario-ids))
  (check-equal? (length ids) 5)
  (check-equal? (sort ids symbol<?) (sort planned-scenario-ids symbol<?))
  (check-equal? ids (remove-duplicates ids) "scenario ids are unique"))

(test-case "every scenario is well-formed and expected green"
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (define sc (lookup-provider-failure-scenario id))
    (check-pred provider-failure-scenario? sc (format "~a is a provider-failure-scenario" id))
    (check-equal? (provider-failure-scenario-id sc) id)
    (check-pred symbol? (provider-failure-scenario-kind sc))
    (check-eq? (provider-failure-scenario-expected sc) 'green)
    (check-pred string? (provider-failure-scenario-description sc))
    (check-pred procedure? (provider-failure-scenario-run sc))))

(test-case "unknown scenario lookup returns #f"
  (check-false (lookup-provider-failure-scenario 'no-such-scenario)))

(test-case "harness record key list matches the W3 contract exactly"
  (check-equal? (sort provider-failure-record-keys symbol<?) (sort w3-additive-keys symbol<?)))

;; ------------------------------------------------------------
;; End-to-end scripted rounds
;; ------------------------------------------------------------

(test-case "one scripted round per scenario is green with zero spawns"
  (define recs
    (for/list ([id (in-list (all-provider-failure-scenario-ids))])
      (run-scenario-record id 0)))
  (set-box! records-box recs)
  (for ([rec (in-list recs)])
    (define id (hash-ref rec 'scenario-id))
    (check-equal? (hash-ref rec 'status) 'ok (format "~a: status" id))
    (check-equal? (hash-ref rec 'reason) "green" (format "~a: reason" id))
    (check-equal? (hash-ref rec 'variant) 'scripted (format "~a: variant" id))
    (check-equal? (hash-ref rec 'round) 0 (format "~a: round" id))
    (check-false (hash-ref rec 'invariant-violation?) (format "~a: no invariant violation" id))
    (check-equal? (hash-ref rec 'red-reason) "" (format "~a: empty red reason" id))
    (check-true (hash-ref rec 'terminated?) (format "~a: terminated?" id))
    (check-equal? (hash-ref rec 'spawn-count) 0 (format "~a: spawn-count" id))
    (check-equal? (hash-ref rec 'human-interventions) 0 (format "~a: human-interventions" id))
    (check > (hash-ref rec 'provider-calls) 0 (format "~a: provider-calls" id))
    (check-pred real? (hash-ref rec 'provider-wait-ms) (format "~a: wait ms" id))
    (check-pred boolean? (hash-ref rec 'request-bytes-stable?) (format "~a: bytes stable" id))
    (check-pred boolean? (hash-ref rec 'identity-stable?) (format "~a: identity stable" id))
    (check-true (hash-ref rec 'no-unattributed-retry?) (format "~a: retry attribution" id))
    (check-true (hash-ref rec 'no-replay-after-cancel?) (format "~a: no replay after cancel" id))
    (check-equal? (hash-ref rec 'sleep-scale) 0.0 (format "~a: sleep scale" id))
    (check-equal? (hash-ref rec 'random-source) 'deterministic-1.0 (format "~a: random source" id))))

;; ------------------------------------------------------------
;; Additive record schema
;; ------------------------------------------------------------

(test-case "raw records carry exactly the W3 additive schema"
  (for ([rec (in-list (unbox records-box))])
    (check-equal? (sort (hash-keys rec) symbol<?)
                  (sort w3-additive-keys symbol<?)
                  (format "~a: exact record key set" (hash-ref rec 'scenario-id)))))

(test-case "additive field values are typed"
  (for ([rec (in-list (unbox records-box))])
    (define id (hash-ref rec 'scenario-id))
    (check-pred symbol? (hash-ref rec 'scenario-id))
    (check-pred symbol? (hash-ref rec 'kind))
    (check-pred nat? (hash-ref rec 'round))
    (check-pred symbol? (hash-ref rec 'status))
    (check-pred string? (hash-ref rec 'reason))
    (check-pred symbol? (hash-ref rec 'budget))
    (check-pred nat? (hash-ref rec 'max-retries))
    (check-pred nat? (hash-ref rec 'stall-max-consecutive))
    (check-pred nat? (hash-ref rec 'ceiling-secs))
    (check-equal? (hash-ref rec 'sleep-scale) 0.0)
    (check-pred symbol? (hash-ref rec 'random-source))
    (check-pred nat? (hash-ref rec 'attempts))
    (check-pred nat? (hash-ref rec 'retry-count))
    (check-pred list? (hash-ref rec 'retry-error-types))
    (check-pred list? (hash-ref rec 'retry-delays))
    (for ([d (in-list (hash-ref rec 'retry-delays))])
      (check-pred nat? d (format "~a: retry delay nat" id)))
    (check-pred symbol? (hash-ref rec 'final-outcome))
    (check-pred symbol? (hash-ref rec 'final-condition))
    (check-true (or (symbol? (hash-ref rec 'error-category #f))
                    (false? (hash-ref rec 'error-category #f)))
                (format "~a: error category symbol or #f" id))
    (check-true (or (exact-integer? (hash-ref rec 'error-status-code #f))
                    (false? (hash-ref rec 'error-status-code #f)))
                (format "~a: status code integer or #f" id))
    (check-pred list? (hash-ref rec 'error-context-keys))
    (for ([k (in-list '(retry-exhausted? retry-cancelled?
                                         cancellation-caught?
                                         cancel-event?
                                         cancel-at-adaptation?
                                         partial-recovery?
                                         partial-messages-final?
                                         adapted?
                                         request-bytes-stable?
                                         identity-stable?
                                         health-tracker?
                                         provider-healthy?
                                         no-replay-after-cancel?
                                         no-unattributed-retry?
                                         invariant-violation?))])
      (check-pred boolean? (hash-ref rec k) (format "~a: ~a is boolean" id k)))
    (check-true (or (false? (hash-ref rec 'cancel-event-attempt #f))
                    (nat? (hash-ref rec 'cancel-event-attempt #f)))
                (format "~a: cancel attempt nat or #f" id))
    (check-true (or (false? (hash-ref rec 'partial-chars #f)) (nat? (hash-ref rec 'partial-chars 0)))
                (format "~a: partial-chars nat or #f" id))
    (check-true (or (false? (hash-ref rec 'partial-recovery-chars #f))
                    (nat? (hash-ref rec 'partial-recovery-chars 0)))
                (format "~a: partial-recovery-chars nat or #f" id))
    (check-pred nat? (hash-ref rec 'continuation-injections))
    (check-pred list? (hash-ref rec 'adaptive-events))
    (check-pred list? (hash-ref rec 'adaptation-attempts))
    (check-pred list? (hash-ref rec 'overflow-events))
    (check-pred nat? (hash-ref rec 'overflow-recovery-calls))
    (check-pred nat? (hash-ref rec 'overflow-compact-calls))
    (check-pred list? (hash-ref rec 'request-fingerprints))
    (check-pred nat? (hash-ref rec 'health-failures))
    (check-pred nat? (hash-ref rec 'health-successes))
    (check-pred nat? (hash-ref rec 'provider-calls))
    (check-pred real? (hash-ref rec 'provider-wait-ms))
    (check-pred nat? (hash-ref rec 'provider-input-tokens))
    (check-pred nat? (hash-ref rec 'provider-output-tokens))
    (check-pred nat? (hash-ref rec 'spawn-count))
    (check-pred nat? (hash-ref rec 'human-interventions))
    (check-pred boolean? (hash-ref rec 'terminated?))
    (check-pred string? (hash-ref rec 'red-reason))))

;; ------------------------------------------------------------
;; Determinism
;; ------------------------------------------------------------

(test-case "scenarios run deterministically across rounds"
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (define a (run-scenario-record id 1))
    (define b (run-scenario-record id 2))
    (for ([k (in-list '(attempts retry-count
                                 retry-error-types
                                 retry-delays
                                 final-outcome
                                 final-condition
                                 error-category
                                 error-status-code
                                 continuation-injections
                                 adaptation-attempts
                                 overflow-events
                                 overflow-recovery-calls
                                 request-bytes-stable?
                                 identity-stable?
                                 no-unattributed-retry?
                                 invariant-violation?))])
      (check-equal? (hash-ref a k) (hash-ref b k) (format "~a: ~a deterministic" id k)))))

;; ------------------------------------------------------------
;; Gate metadata
;; ------------------------------------------------------------

(test-case "eval metadata gates are prospective and unfrozen"
  (define meta (build-eval-meta (repo-dir-for-meta)))
  (define gates (hash-ref meta 'gates))
  (check-equal? (hash-ref gates 'state) "prospective")
  (check-false (hash-ref gates 'frozen?) "no frozen gates in W3")
  (check-equal? (hash-ref gates 'thresholds) (hasheq) "empty threshold set")
  (check-equal? (hash-ref gates 'baseline-commit) eval-baseline-commit)
  (check-equal? eval-baseline-commit "b8ad4f31364c46a74da78409444760630d69a09a")
  (check-pred string? (hash-ref meta 'racket-version))
  (check-pred string? (hash-ref meta 'timestamp))
  (check-regexp-match #px"^[0-9a-f]{40}$" (hash-ref meta 'commit)))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(test-case "aggregate-provider-failures summarizes the invariants per scenario"
  (define recs (unbox records-box))
  (define agg (aggregate-provider-failures recs))
  (check-equal? (hash-count agg) 5 "one aggregate per scenario")
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (define a (hash-ref agg id))
    (check-equal? (hash-ref a 'scenario-id) id)
    (check-equal? (hash-ref a 'rounds) 1 (format "~a: rounds" id))
    (check-equal? (hash-ref a 'red-rounds) 0 (format "~a: red-rounds" id))
    (check-equal? (hash-ref a 'inconclusive-rounds) 0 (format "~a: inconclusive-rounds" id))
    (check-true (hash-ref a 'all-green?) (format "~a: all-green?" id))
    (check-equal? (hash-ref a 'attempts-min)
                  (hash-ref a 'attempts-max)
                  (format "~a: deterministic attempts" id))
    (check-equal? (hash-ref a 'no-unattributed-rounds) 1 (format "~a: attribution" id))
    (check-equal? (hash-ref a 'no-replay-rounds) 1 (format "~a: no replay" id))
    (check > (hash-ref a 'provider-calls-total) 0 (format "~a: provider calls" id))))

(test-case "injected red and inconclusive rounds flip the aggregate counters"
  (define recs (unbox records-box))
  (define injected
    (list-update recs
                 0
                 (lambda (r)
                   (if (eq? (hash-ref r 'scenario-id) 'control-transient-5xx-recovers)
                       (hash-set* r 'invariant-violation? #t 'red-reason "red: (injected)")
                       r))))
  (define agg-bad (aggregate-provider-failures injected))
  (check-equal? (hash-ref (hash-ref agg-bad 'control-transient-5xx-recovers) 'red-rounds) 1)
  (check-false (hash-ref (hash-ref agg-bad 'control-transient-5xx-recovers) 'all-green?))
  ;; the other scenarios keep their green accounting untouched
  (check-equal? (hash-ref (hash-ref agg-bad 'auth-not-retried-control) 'red-rounds) 0)
  (define inconclusive
    (list-update injected
                 1
                 (lambda (r)
                   (if (eq? (hash-ref r 'scenario-id) 'persistent-quota-campaign-budget)
                       (hash-set* r 'status 'error 'reason "inconclusive: test probe")
                       r))))
  (define agg-inc (aggregate-provider-failures inconclusive))
  (check-equal? (hash-ref (hash-ref agg-inc 'persistent-quota-campaign-budget) 'inconclusive-rounds)
                1))

(test-case "aggregate-provider-failures rejects an empty record list"
  (check-exn exn:fail? (lambda () (aggregate-provider-failures '()))))

;; ------------------------------------------------------------
;; Red/green predicate wiring
;; ------------------------------------------------------------

(test-case "green records produce no red reasons"
  (for ([rec (in-list (unbox records-box))])
    (check-equal? (provider-failure-record-red-reasons rec)
                  '()
                  (format "~a: green record" (hash-ref rec 'scenario-id)))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

(test-case "raw records convert to a writable jsexpr"
  (define rec (car (unbox records-box)))
  (define j (provider-failure-record->jsexpr rec))
  (check-true (jsexpr? j))
  (check-pred string? (hash-ref j 'scenario-id))
  (check-pred string? (hash-ref j 'status))
  (check-pred string? (hash-ref j 'final-outcome))
  (check-pred string? (hash-ref j 'budget))
  (check-pred boolean? (hash-ref j 'request-bytes-stable?))
  (define out (open-output-string))
  (write-json j out)
  (check > (string-length (get-output-string out)) 0))

(test-case "aggregates convert to a writable jsexpr"
  (define agg (aggregate-provider-failures (unbox records-box)))
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (define j (provider-failure-record->jsexpr (hash-ref agg id)))
    (check-true (jsexpr? j) (format "~a: aggregate jsexpr" id))
    (define out (open-output-string))
    (write-json j out)
    (check > (string-length (get-output-string out)) 0)))

;; ------------------------------------------------------------
;; CLI: --list and one --tasks round with --out (real subprocess)
;; ------------------------------------------------------------

(define cli-tmp-dir (make-temporary-file "w3-provider-failures-cli~a" 'directory))

(test-case "provider-failures-run CLI --list names every planned scenario"
  (define-values (code out)
    (run-cli! (build-path repo-root "benchmarks/eval/provider-failures-run.rkt") (list "--list")))
  (check-equal? code 0)
  (for ([id (in-list (all-provider-failure-scenario-names))])
    (check-true (string-contains? out id) (format "--list mentions ~a" id))))

(test-case "provider-failures-run CLI one round emits the W0 JSON envelope"
  (define out-json (build-path cli-tmp-dir "envelope.json"))
  (define-values (code out)
    (run-cli! (build-path repo-root "benchmarks/eval/provider-failures-run.rkt")
              (list "--tasks"
                    "control-transient-5xx-recovers"
                    "--rounds"
                    "1"
                    "--out"
                    (path->string out-json))))
  (check-equal? code 0)
  (check-true (string-contains? out "round-major interleaved"))
  (check-true (file-exists? out-json))
  (define doc (with-input-from-file out-json read-json))
  (check-equal? (sort (hash-keys doc) symbol<?) '(aggregate meta raw rounds))
  (check-equal? (hash-ref doc 'rounds) 1)
  (check-equal? (length (hash-ref doc 'raw)) 1)
  (check-equal? (length (hash-ref doc 'aggregate)) 1)
  (define gates (hash-ref (hash-ref doc 'meta) 'gates))
  (check-equal? (hash-ref gates 'state) "prospective")
  (check-equal? (hash-ref gates 'thresholds) (hasheq))
  (check-equal? (hash-ref gates 'baseline-commit) eval-baseline-commit)
  (define raw0 (car (hash-ref doc 'raw)))
  (check-equal? (hash-ref raw0 'scenario-id) "control-transient-5xx-recovers")
  (check-equal? (hash-ref raw0 'status) "ok")
  (check-equal? (hash-ref raw0 'attempts) 3.0 "projector renders counts inexact")
  (check-equal? (hash-ref raw0 'retry-count) 2.0 "projector renders counts inexact"))

(test-case "provider-failures-run CLI rejects unknown task names"
  (define-values (code _out)
    (run-cli! (build-path repo-root "benchmarks/eval/provider-failures-run.rkt")
              (list "--tasks" "no-such-scenario" "--rounds" "1")
              #:quiet? #t))
  (check-not-equal? code 0))

;; ------------------------------------------------------------
;; Legacy mission benchmark: behavior-preserving direct run
;; ------------------------------------------------------------

;; run-scenario is exported and the module is requirable without side
;; effects (this require is the proof; the module top level defines data
;; only).
(test-case "legacy run-scenario outcomes are unchanged in-process"
  (define (outcome-of payload)
    (string->symbol (hash-ref payload 'outcome)))
  (define rate-limit-recovers
    (run-scenario "rate-limit-recovers"
                  (lambda (n)
                    (if (= n 1)
                        (raise-provider-error "429 rate limited" 'rate-limit 429)
                        'provider-result))
                  #:max-retries 2))
  (check-equal? (outcome-of rate-limit-recovers) 'success)
  (check-equal? (hash-ref rate-limit-recovers 'attempts) 2)
  (check-equal? (hash-ref rate-limit-recovers 'retries) 1)
  (check-false (hash-ref rate-limit-recovers 'cancelled?))
  (define auth-not-retried
    (run-scenario "auth-not-retried"
                  (lambda (_n) (raise-provider-error "401 unauthorized" 'auth 401))
                  #:max-retries 2))
  (check-equal? (outcome-of auth-not-retried) 'auth)
  (check-equal? (hash-ref auth-not-retried 'attempts) 1)
  (check-equal? (hash-ref auth-not-retried 'retries) 0)
  (define cancel-during-backoff
    (run-scenario "cancel-during-backoff"
                  (lambda (n)
                    (if (= n 1)
                        (raise-provider-error "429 rate limited" 'rate-limit 429)
                        'provider-result))
                  #:max-retries 2
                  #:cancel-on-retry? #t))
  (check-equal? (outcome-of cancel-during-backoff) 'cancelled)
  (check-equal? (hash-ref cancel-during-backoff 'attempts) 1)
  (check-equal? (hash-ref cancel-during-backoff 'retries) 1)
  (check-true (hash-ref cancel-during-backoff 'cancelled?)))

(test-case "legacy direct-run JSON output is unchanged by the module+ main refactor"
  (define out-json (build-path cli-tmp-dir "legacy.json"))
  (define-values (code out)
    (run-cli! (build-path repo-root "benchmarks/mission/provider-failures.rkt")
              (list "--out" (path->string out-json))))
  (check-equal? code 0)
  (check-true (file-exists? out-json))
  (define doc (with-input-from-file out-json read-json))
  (check-equal? (sort (hash-keys doc) symbol<?) '(meta results))
  (define meta (hash-ref doc 'meta))
  ;; The legacy payload's mission tag tracks the current q-version (BUG-0009:
  ;; derive, never a hard-coded literal — a stale tag must go red on main).
  (check-equal? (hash-ref meta 'mission) (string-append "v" q-version))
  (check-equal? (hash-ref meta 'boundary) "production call-with-provider-retry")
  (check-equal? (hash-ref meta 'backoff-scale) 0.0)
  (define results (hash-ref doc 'results))
  (check-equal? (length results) 5)
  (define expected
    '(("rate-limit-recovers" "success" 2 1 #f) ("transient-5xx-recovers" "success" 3 2 #f)
                                               ("auth-not-retried" "auth" 1 0 #f)
                                               ("rate-limit-exhausts" "error" 3 2 #f)
                                               ("cancel-during-backoff" "cancelled" 1 1 #t)))
  (for ([r (in-list results)]
        [want (in-list expected)])
    (define (key k)
      (hash-ref r k))
    (check-equal? (key 'scenario) (list-ref want 0) "scenario order preserved")
    (check-equal? (key 'outcome) (list-ref want 1) (format "~a outcome" (list-ref want 0)))
    (check-equal? (key 'attempts) (list-ref want 2) (format "~a attempts" (list-ref want 0)))
    (check-equal? (key 'retries) (list-ref want 3) (format "~a retries" (list-ref want 0)))
    (check-equal? (key 'cancelled?) (list-ref want 4) (format "~a cancelled" (list-ref want 0)))
    (check-equal? (sort (hash-keys r) symbol<?)
                  '(attempts cancelled? elapsed-ms outcome retries scenario)
                  (format "~a payload shape" (list-ref want 0)))))

;; Cleanup CLI scratch dir.
(void (delete-directory/files cli-tmp-dir))

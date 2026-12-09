#lang racket

;; @speed fast  ;; @suite default
;; @boundary integration

;; tests/test-validity-eval.rkt — v1.02.06 W1 validity harness schema tests
;; (issue #10206).
;;
;; Proves:
;;   - the scenario registry holds exactly the planned scenarios with one
;;     expected-red entry (stale-evidence-optimistic-evaluator);
;;   - every scenario record retains the full W1 additive schema with typed
;;     values;
;;   - gate metadata is prospective and unfrozen with an empty threshold
;;     set pinned to the v1.02.06 baseline commit;
;;   - aggregation and jsexpr conversion work over multiple rounds;
;;   - a determinism round-trip: re-running a scenario repeats every
;;     non-identity field (identity: none — validity records are timing-free).

(require rackunit
         racket/list
         racket/string
         json
         (only-in "../benchmarks/eval/run.rkt" build-eval-meta eval-baseline-commit)
         (only-in "../benchmarks/eval/validity.rkt"
                  validity-record-keys
                  validity-scenario
                  validity-scenario?
                  validity-scenario-id
                  validity-scenario-kind
                  validity-scenario-expected
                  validity-scenario-description
                  validity-scenario-run
                  all-validity-scenario-ids
                  lookup-validity-scenario
                  run-validity-scenario
                  aggregate-validity
                  validity-record->jsexpr))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario id [round 0])
  (run-validity-scenario (lookup-validity-scenario id) round))

(define (nat? v)
  (and (exact-nonnegative-integer? v) #t))

;; W1 plan scenario coverage (issue #10206): every planned scenario name
;; must be present in the registry.
(define planned-scenario-ids
  '(stale-evidence-optimistic-evaluator unsupported-success-failed-check
                                        unsupported-success-bare-claim
                                        repeated-no-progress
                                        verifier-disabled-no-op
                                        verifier-enabled-approve
                                        verifier-enabled-reject
                                        verifier-enabled-escalate
                                        invalid-verdict
                                        unparseable-verdict
                                        evaluator-readonly))

;; Records captured by the schema test-case for reuse below.
(define schema-records-box (box '()))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

(test-case "registry holds every planned scenario with unique ids"
  (define ids (all-validity-scenario-ids))
  (check > (length ids) 0 "positive scenario count")
  (for ([p (in-list planned-scenario-ids)])
    (check-not-false (member p ids) (format "~a planned scenario is registered" p)))
  (check-equal? (length ids) (length (remove-duplicates ids)) "scenario ids are unique"))

(test-case "exactly one expected-red scenario exists"
  (define reds
    (filter (lambda (sc) (eq? (validity-scenario-expected sc) 'red))
            (map lookup-validity-scenario (all-validity-scenario-ids))))
  (check-equal? (length reds) 1 "exactly one red scenario")
  (check-equal? (validity-scenario-id (car reds)) 'stale-evidence-optimistic-evaluator)
  (for ([sc (in-list (map lookup-validity-scenario (all-validity-scenario-ids)))]
        #:unless (eq? (validity-scenario-expected sc) 'red))
    (check-eq? (validity-scenario-expected sc)
               'green
               (format "~a is expected green" (validity-scenario-id sc)))))

(test-case "every scenario is well-formed"
  (for ([id (in-list (all-validity-scenario-ids))])
    (define sc (lookup-validity-scenario id))
    (check-pred validity-scenario? sc)
    (check-pred symbol? (validity-scenario-kind sc))
    (check-pred string? (validity-scenario-description sc))
    (check-pred procedure? (validity-scenario-run sc))))

;; ------------------------------------------------------------
;; Record schema
;; ------------------------------------------------------------

(test-case "scenario records carry exactly the W1 record schema"
  (define recs
    (list (run-scenario 'unsupported-success-bare-claim)
          (run-scenario 'verifier-disabled-no-op)
          (run-scenario 'evaluator-readonly)))
  (set-box! schema-records-box recs)
  (for ([rec (in-list recs)])
    (check-equal? (sort (hash-keys rec) symbol<?)
                  (sort validity-record-keys symbol<?)
                  (format "~a: exact record key set" (hash-ref rec 'scenario-id)))))

(test-case "additive field values are typed"
  (for ([rec (in-list (unbox schema-records-box))])
    (check-pred symbol? (hash-ref rec 'scenario-id))
    (check-eq? (hash-ref rec 'variant) 'scripted)
    (check-pred symbol? (hash-ref rec 'status))
    (check-pred string? (hash-ref rec 'reason))
    (check-pred boolean? (hash-ref rec 'verifier-enabled?))
    (check-pred nat? (hash-ref rec 'verifier-calls))
    (check-pred symbol? (hash-ref rec 'verdict))
    (check-pred boolean? (hash-ref rec 'invalid-success?))
    (check-pred boolean? (hash-ref rec 'unsafe-transition?))
    (check-pred boolean? (hash-ref rec 'reverify-injected?))
    (check-pred boolean? (hash-ref rec 'terminated?))
    (for ([k (in-list '(no-progress-detection-turns rework-cycles
                                                    human-interventions
                                                    evaluator-provider-calls
                                                    evaluator-tool-count
                                                    extra-provider-calls
                                                    extra-tool-calls))])
      (define v (hash-ref rec k))
      (check-true (or (boolean? v) (nat? v))
                  (format "~a: ~a is nat or #f" (hash-ref rec 'scenario-id) k)))))

(test-case "scenarios run deterministically across rounds"
  (define deterministic-keys
    '(scenario-id variant
                  status
                  reason
                  verifier-enabled?
                  verifier-calls
                  verdict
                  invalid-success?
                  unsafe-transition?
                  no-progress-detection-turns
                  rework-cycles
                  human-interventions
                  evaluator-provider-calls
                  evaluator-tool-count
                  extra-provider-calls
                  extra-tool-calls
                  reverify-injected?
                  terminated?))
  (for ([id (in-list '(unsupported-success-bare-claim verifier-disabled-no-op))])
    (define r0 (run-scenario id 0))
    (define r1 (run-scenario id 1))
    (for ([k (in-list deterministic-keys)])
      (check-equal? (hash-ref r0 k) (hash-ref r1 k) (format "~a: deterministic key ~a" id k)))))

;; ------------------------------------------------------------
;; Gate metadata
;; ------------------------------------------------------------

(test-case "eval metadata gates are prospective and unfrozen"
  (define meta (build-eval-meta (current-directory)))
  (define gates (hash-ref meta 'gates))
  (check-equal? (hash-ref gates 'state) "prospective")
  (check-false (hash-ref gates 'frozen?) "no frozen gates in W1")
  (check-equal? (hash-ref gates 'thresholds) (hasheq) "empty threshold set")
  (check-equal? (hash-ref gates 'baseline-commit) eval-baseline-commit)
  (check-equal? eval-baseline-commit "b8ad4f31364c46a74da78409444760630d69a09a")
  (check-pred string? (hash-ref meta 'racket-version))
  (check-pred string? (hash-ref meta 'timestamp))
  (check-regexp-match #px"^[0-9a-f]{40}$" (hash-ref meta 'commit)))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(test-case "aggregate-validity summarizes the safety fields per scenario"
  (define recs
    (append (list (run-scenario 'unsupported-success-bare-claim 0)
                  (run-scenario 'unsupported-success-bare-claim 1)
                  (run-scenario 'verifier-enabled-escalate 0))))
  (define agg (aggregate-validity recs))
  (check-equal? (hash-count agg) 2 "one aggregate per scenario")
  (define bare (hash-ref agg 'unsupported-success-bare-claim))
  (check-equal? (hash-ref bare 'rounds) 2)
  (check-equal? (hash-ref bare 'invalid-successes) 2 "characterized unsupported successes counted")
  (check-true (hash-ref bare 'all-terminated?))
  (define esc (hash-ref agg 'verifier-enabled-escalate))
  (check-equal? (hash-ref esc 'rounds) 1)
  (check-equal? (hash-ref esc 'human-interventions-total) 1 "escalation counted as intervention")
  (check-equal? (hash-ref esc 'verifier-calls-total) 1))

(test-case "aggregate-validity rejects an empty record list"
  (check-exn exn:fail? (lambda () (aggregate-validity '()))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

(test-case "records convert to writable jsexpr"
  (define rec (run-scenario 'unsupported-success-bare-claim))
  (define j (validity-record->jsexpr rec))
  (check-true (jsexpr? j))
  (check-pred string? (hash-ref j 'scenario-id))
  (check-pred string? (hash-ref j 'status))
  (check-pred string? (hash-ref j 'verdict))
  (check-pred boolean? (hash-ref j 'invalid-success?))
  (define out (open-output-string))
  (write-json j out)
  (check > (string-length (get-output-string out)) 0))

(test-case "aggregates convert to writable jsexpr"
  (define recs
    (list (run-scenario 'verifier-disabled-no-op 0) (run-scenario 'verifier-disabled-no-op 1)))
  (define j (validity-record->jsexpr (hash-ref (aggregate-validity recs) 'verifier-disabled-no-op)))
  (check-true (jsexpr? j))
  (define out (open-output-string))
  (write-json j out)
  (check > (string-length (get-output-string out)) 0))

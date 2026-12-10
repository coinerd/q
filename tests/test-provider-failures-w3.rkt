#lang racket

;; @speed fast  ;; @suite default

;; tests/test-provider-failures-w3.rkt — named scenario behavior and red
;; predicates for the v1.02.06 W3 provider-failure harness (issue #10208).
;;
;; Proves:
;;   - each named scenario's expected characterization at the production
;;     retry boundary (control green, quota budget exhaustion with intact
;;     attribution, single partial-recovery injection with preserved
;;     'server category, compound cancel surfacing retry-cancelled with no
;;     replay, auth never retried);
;;   - the red predicates fire on every named structural invariant violation
;;     (synthetic record mutations) and stay silent on green records;
;;   - no-replay-after-cancel and retry-attribution invariants hold on the
;;     live cancel scenario evidence;
;;   - quota retry accounting is attribution evidence, not a defect: the
;;     health window never accumulates same-turn retries (BUG-0022).

(require rackunit
         racket/list
         (only-in "../benchmarks/eval/provider-failures.rkt"
                  all-provider-failure-scenario-ids
                  lookup-provider-failure-scenario
                  run-provider-failure-scenario
                  run-provider-failure-scenario/evidence
                  provider-failure-record-red-reasons
                  aggregate-provider-failures))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (record-of id [round 0])
  (run-provider-failure-scenario (lookup-provider-failure-scenario id) round))

(define (evidence-of id [round 0])
  (define-values (_rec ev)
    (run-provider-failure-scenario/evidence (lookup-provider-failure-scenario id) round))
  ev)

(define (reasons-of rec)
  (provider-failure-record-red-reasons rec))

;; Records captured for the red-predicate and aggregate test-cases.
(define records-box (box '()))

;; ------------------------------------------------------------
;; Named scenario behavior
;; ------------------------------------------------------------

(test-case "control-transient-5xx-recovers is a green control"
  (define rec (record-of 'control-transient-5xx-recovers))
  (set-box! records-box (cons rec (unbox records-box)))
  (check-equal? (hash-ref rec 'status) 'ok)
  (check-equal? (hash-ref rec 'reason) "green")
  (check-equal? (hash-ref rec 'kind) 'control)
  (check-equal? (hash-ref rec 'budget) 'legacy-default)
  (check-equal? (hash-ref rec 'max-retries) 2)
  (check-equal? (hash-ref rec 'attempts) 3)
  (check-equal? (hash-ref rec 'retry-count) 2)
  (check-equal? (hash-ref rec 'retry-error-types) '(server server))
  (check-equal? (hash-ref rec 'retry-delays) '(1000 2000))
  (check-equal? (hash-ref rec 'final-outcome) 'success)
  (check-equal? (hash-ref rec 'final-condition) 'success)
  (check-equal? (hash-ref rec 'error-category) #f)
  (check-equal? (hash-ref rec 'error-status-code) #f)
  (check-false (hash-ref rec 'retry-exhausted?))
  (check-false (hash-ref rec 'retry-cancelled?))
  (check-false (hash-ref rec 'cancel-event?))
  ;; no health / partial / adaptive / overflow events on the control
  (check-false (hash-ref rec 'health-tracker?))
  (check-equal? (hash-ref rec 'continuation-injections) 0)
  (check-equal? (hash-ref rec 'partial-messages-final?) #f)
  (check-equal? (hash-ref rec 'adaptive-events) '())
  (check-equal? (hash-ref rec 'overflow-recovery-calls) 0)
  (check-true (hash-ref rec 'request-bytes-stable?))
  (check-true (hash-ref rec 'identity-stable?))
  (check-equal? (hash-ref rec 'provider-input-tokens) 100)
  (check-equal? (hash-ref rec 'provider-output-tokens) 20))

(test-case "persistent-quota-campaign-budget characterizes the campaign budget"
  (define rec (record-of 'persistent-quota-campaign-budget))
  (set-box! records-box (cons rec (unbox records-box)))
  (check-equal? (hash-ref rec 'status) 'ok)
  (check-equal? (hash-ref rec 'reason) "green")
  ;; observed configuration: the campaign parameterization 5/4/900
  (check-equal? (hash-ref rec 'budget) 'campaign-scaled)
  (check-equal? (hash-ref rec 'max-retries) 5)
  (check-equal? (hash-ref rec 'stall-max-consecutive) 4)
  (check-equal? (hash-ref rec 'ceiling-secs) 900)
  ;; all configured rate-limit retries occur
  (check-equal? (hash-ref rec 'attempts) 6)
  (check-equal? (hash-ref rec 'retry-count) 5)
  (check-equal? (hash-ref rec 'retry-error-types)
                '(rate-limit rate-limit rate-limit rate-limit rate-limit))
  ;; deterministic full-jitter delays from the fixed random source
  (check-equal? (hash-ref rec 'retry-delays) '(10000 20000 40000 60000 60000))
  ;; final outcome is retry-exhausted with the category intact
  (check-equal? (hash-ref rec 'final-outcome) 'retry-exhausted)
  (check-true (hash-ref rec 'retry-exhausted?))
  (check-false (hash-ref rec 'retry-cancelled?))
  (check-equal? (hash-ref rec 'error-category) 'rate-limit)
  (check-equal? (hash-ref rec 'error-status-code) 429)
  ;; no structured retry-after is invented for a context-less quota failure
  (check-equal? (hash-ref rec 'error-context-keys) '())
  ;; health accounting: one seeded failure + the turn-initial boundary
  ;; record; same-turn retries never feed the window (BUG-0022)
  (check-true (hash-ref rec 'health-tracker?))
  (check-equal? (hash-ref rec 'health-failures) 2)
  (check-equal? (hash-ref rec 'health-successes) 0)
  (check-true (hash-ref rec 'provider-healthy?))
  ;; request bytes and identity never change
  (check-true (hash-ref rec 'request-bytes-stable?))
  (check-true (hash-ref rec 'identity-stable?))
  (check-equal? (hash-ref rec 'provider-input-tokens) 0)
  (check-equal? (hash-ref rec 'provider-output-tokens) 0))

(test-case "transient-5xx-partial-recovery injects the continuation exactly once"
  (define rec (record-of 'transient-5xx-partial-recovery))
  (define ev (evidence-of 'transient-5xx-partial-recovery))
  (set-box! records-box (cons rec (unbox records-box)))
  (check-equal? (hash-ref rec 'status) 'ok)
  (check-equal? (hash-ref rec 'reason) "green")
  (check-equal? (hash-ref rec 'partial-recovery?) #t)
  ;; threshold: 240 scripted chars qualify above the 200-char minimum
  (check-equal? (hash-ref rec 'partial-chars) 240)
  (check-equal? (hash-ref rec 'partial-recovery-chars) 240)
  ;; one retry, one partial-recovery event, continuation present exactly
  ;; once in the retry context
  (check-equal? (hash-ref rec 'attempts) 2)
  (check-equal? (hash-ref rec 'retry-count) 1)
  (check-equal? (hash-ref rec 'retry-error-types) '(server))
  (check-equal? (hash-ref rec 'retry-delays) '(1000))
  (check-equal? (hash-ref rec 'continuation-injections) 1)
  (define attempt-details (hash-ref ev 'attempt-details))
  (check-equal? (length attempt-details) 2)
  (check-equal? (hash-ref (second attempt-details) 'continuation-copies) 1)
  (check-equal? (hash-ref (second attempt-details) 'ctx-messages) 1)
  (check-true (hash-ref (second attempt-details) 'result-ok?))
  ;; the wrapper must not change the failure category: 'server preserved
  ;; through the unwrap
  (check-equal? (hash-ref rec 'retry-error-types) '(server))
  ;; success clears partial messages
  (check-equal? (hash-ref rec 'final-outcome) 'success)
  (check-false (hash-ref rec 'partial-messages-final?))
  ;; the ctx change is explained by the recorded production event
  (check-true (hash-ref rec 'request-bytes-stable?))
  (check-true (hash-ref rec 'identity-stable?)))

(test-case "cancel-during-adaptive-overflow surfaces retry-cancelled with no replay"
  (define rec (record-of 'cancel-during-adaptive-overflow))
  (define ev (evidence-of 'cancel-during-adaptive-overflow))
  (set-box! records-box (cons rec (unbox records-box)))
  (check-equal? (hash-ref rec 'status) 'ok)
  (check-equal? (hash-ref rec 'reason) "green")
  ;; overflow detected/compacted events observed exactly once
  (check-equal? (hash-ref rec 'overflow-events)
                '(context.overflow.detected context.overflow.compacted))
  (check-equal? (hash-ref rec 'overflow-compact-calls) 1)
  ;; the overflow thunk was invoked exactly twice: initial + one recovery
  (check-equal? (hash-ref rec 'overflow-recovery-calls) 2)
  (check-equal? (hash-ref ev 'overflow-thunk-calls) 2)
  ;; one adaptation event, fired at retry 2, floor respected
  (check-equal? (length (hash-ref rec 'adaptive-events)) 1)
  (check-false (hash-ref rec 'adapted?) "empty scripted context reaches the pair floor")
  (check-equal? (hash-ref rec 'adaptation-attempts) '(2))
  (check-true (hash-ref (car (hash-ref rec 'adaptive-events)) 'floorReached))
  ;; retry-cancelled surfaces — never reclassified as exhaustion or a
  ;; provider error
  (check-equal? (hash-ref rec 'final-outcome) 'retry-cancelled)
  (check-equal? (hash-ref rec 'final-condition) 'cancelled)
  (check-true (hash-ref rec 'retry-cancelled?))
  (check-false (hash-ref rec 'retry-exhausted?))
  (check-true (hash-ref rec 'cancellation-caught?))
  ;; the cancel tap fired at the adaptation event during backoff
  (check-true (hash-ref rec 'cancel-event?))
  (check-true (hash-ref rec 'cancel-at-adaptation?))
  (check-equal? (hash-ref rec 'cancel-event-attempt) 3 "session-wide attempt ordinal at cancel")
  ;; zero attempts and zero retries after cancellation
  (check-true (hash-ref rec 'no-replay-after-cancel?))
  (check-equal? (hash-ref ev 'attempts-after-cancel) 0)
  (check-equal? (hash-ref ev 'retry-events-after-cancel) 0)
  ;; two scripted timeout failures before the cancel; deterministic delays
  (check-equal? (hash-ref rec 'attempts) 3)
  (check-equal? (hash-ref rec 'retry-count) 2)
  (check-equal? (hash-ref rec 'retry-error-types) '(timeout timeout))
  (check-equal? (hash-ref rec 'retry-delays) '(1000 2000))
  ;; identity stable, request bytes stable
  (check-true (hash-ref rec 'identity-stable?))
  (check-true (hash-ref rec 'request-bytes-stable?)))

(test-case "auth-not-retried-control never retries under campaign parameters"
  (define rec (record-of 'auth-not-retried-control))
  (set-box! records-box (cons rec (unbox records-box)))
  (check-equal? (hash-ref rec 'status) 'ok)
  (check-equal? (hash-ref rec 'reason) "green")
  (check-equal? (hash-ref rec 'budget) 'campaign-scaled)
  (check-equal? (hash-ref rec 'max-retries) 5)
  ;; one attempt, no retry events, no partial/adaptive/overflow/health
  (check-equal? (hash-ref rec 'attempts) 1)
  (check-equal? (hash-ref rec 'retry-count) 0)
  (check-equal? (hash-ref rec 'retry-error-types) '())
  (check-equal? (hash-ref rec 'final-outcome) 'provider-error)
  (check-equal? (hash-ref rec 'final-condition) 'auth)
  (check-equal? (hash-ref rec 'error-category) 'auth)
  (check-equal? (hash-ref rec 'error-status-code) 401)
  (check-false (hash-ref rec 'health-tracker?))
  (check-equal? (hash-ref rec 'continuation-injections) 0)
  (check-equal? (hash-ref rec 'adaptive-events) '())
  (check-equal? (hash-ref rec 'overflow-recovery-calls) 0))

(test-case "all named scenarios are green"
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (check-equal? (hash-ref (record-of id) 'invariant-violation?) #f (format "~a green" id))))

;; ------------------------------------------------------------
;; Red predicates: named structural invariants
;; ------------------------------------------------------------

(test-case "control red predicates fire on every named violation"
  (define base (record-of 'control-transient-5xx-recovers))
  (check-equal? (reasons-of base) '())
  (check-equal? (reasons-of (hash-set* base 'final-outcome 'retry-exhausted)) '(control-not-success))
  (check-equal? (reasons-of (hash-set* base 'attempts 4)) '(control-attempt-count-mismatch))
  (check-equal? (reasons-of (hash-set* base 'retry-count 1)) '(control-retry-count-mismatch))
  (check-equal? (reasons-of (hash-set* base 'retry-error-types '(timeout server)))
                '(category-mutated))
  (check-equal? (reasons-of (hash-set* base 'request-bytes-stable? #f)) '(request-bytes-unstable))
  (check-equal? (reasons-of (hash-set* base 'identity-stable? #f)) '(identity-unstable))
  (check-equal? (reasons-of (hash-set* base 'health-tracker? #t))
                '(control-unexpected-health-tracker))
  (check-equal? (reasons-of (hash-set* base 'continuation-injections 1))
                '(control-unexpected-partial-recovery))
  (check-equal? (reasons-of (hash-set* base 'adaptive-events (list (hasheq))))
                '(control-unexpected-adaptation))
  (check-equal? (reasons-of (hash-set* base 'overflow-recovery-calls 1))
                '(control-unexpected-overflow)))

(test-case "global structural invariants fire on any scenario"
  (define base (record-of 'control-transient-5xx-recovers))
  (check-equal? (reasons-of (hash-set* base 'spawn-count 1)) '(spawn-count-nonzero))
  (check-equal? (reasons-of (hash-set* base 'human-interventions 1)) '(human-interventions-nonzero))
  (check-equal? (reasons-of (hash-set* base 'no-unattributed-retry? #f)) '(unattributed-retry-event))
  (check-equal? (reasons-of (hash-set* base 'terminated? #f)) '(boundary-not-terminated)))

(test-case "quota budget and attribution red predicates fire"
  (define base (record-of 'persistent-quota-campaign-budget))
  (check-equal? (reasons-of base) '())
  ;; attempt/retry accounting must agree with the configured budget
  (check-equal? (reasons-of (hash-set* base 'attempts 5)) '(budget-attempt-accounting-mismatch))
  (check-equal? (reasons-of (hash-set* base 'retry-count 4)) '(budget-retry-accounting-mismatch))
  ;; the error category must not mutate
  (check-equal? (reasons-of (hash-set* base 'retry-error-types '(rate-limit server)))
                '(category-mutated))
  (check-equal? (reasons-of (hash-set* base 'error-category 'timeout)) '(category-mutated))
  ;; a structured retry-after must not be invented for a context-less quota
  (check-equal? (reasons-of (hash-set* base 'error-context-keys '(retry-after-ms)))
                '(structured-retry-after-invented))
  (check-equal? (reasons-of (hash-set* base 'identity-stable? #f)) '(identity-unstable))
  ;; health accounting misattribution (every same-turn retry recorded)
  (check-equal? (reasons-of (hash-set* base 'health-failures 6))
                '(health-misattributes-same-turn-retries)))

(test-case "partial-recovery red predicates fire"
  (define base (record-of 'transient-5xx-partial-recovery))
  (check-equal? (reasons-of base) '())
  ;; duplicated continuation injection
  (check-equal? (reasons-of (hash-set* base 'continuation-injections 2))
                '(partial-continuation-injection-count))
  ;; missing injection despite the qualifying threshold
  (check-equal? (reasons-of (hash-set* base 'continuation-injections 0))
                '(partial-continuation-injection-count))
  (check-equal? (reasons-of (hash-set* base 'partial-recovery-chars 239))
                '(partial-event-chars-mismatch))
  ;; partial messages persisting on success
  (check-equal? (reasons-of (hash-set* base 'partial-messages-final? #t))
                '(partial-messages-persist-on-success))
  ;; the wrapper changed the failure category
  (check-equal? (reasons-of (hash-set* base 'retry-error-types '(provider-error)))
                '(category-mutated))
  (check-equal? (reasons-of (hash-set* base 'attempts 3)) '(partial-attempt-count-mismatch)))

(test-case "compound cancel red predicates fire"
  (define base (record-of 'cancel-during-adaptive-overflow))
  (check-equal? (reasons-of base) '())
  ;; an attempt or retry after cancellation
  (check-equal? (reasons-of (hash-set* base 'no-replay-after-cancel? #f))
                '(attempt-after-cancellation))
  ;; cancellation reclassified as exhaustion / provider error
  (check-equal? (reasons-of (hash-set* base 'final-outcome 'retry-exhausted))
                '(cancellation-misclassified))
  (check-equal? (reasons-of (hash-set* base 'retry-cancelled? #f)) '(cancellation-misclassified))
  (check-equal? (reasons-of (hash-set* base 'cancellation-caught? #f)) '(cancellation-misclassified))
  ;; adaptation event count mismatch / cancel not at the adaptation point
  (check-equal? (reasons-of (hash-set* base 'adaptive-events (list (hasheq) (hasheq))))
                '(adaptation-event-count-mismatch))
  (check-equal? (reasons-of (hash-set* base 'cancel-at-adaptation? #f)) '(cancel-not-at-adaptation))
  (check-equal? (reasons-of (hash-set* base 'identity-stable? #f)) '(identity-unstable))
  ;; overflow recovery re-runs the thunk after cancellation
  (check-equal? (reasons-of (hash-set* base 'overflow-recovery-calls 3))
                '(overflow-rerun-after-cancellation))
  (check-equal? (reasons-of (hash-set* base 'overflow-compact-calls 0))
                '(overflow-event-count-mismatch))
  (check-equal? (reasons-of (hash-set* base
                                       'overflow-events
                                       '(context.overflow.detected context.overflow.detected
                                                                   context.overflow.compacted)))
                '(overflow-event-count-mismatch))
  ;; adaptation dropping below the pair floor
  (check-equal? (reasons-of (hash-set* base
                                       'adaptive-events
                                       (list (hasheq 'floorReached #f 'reducedMessageCount 0))))
                '(adaptation-floor-violated)))

(test-case "auth control red predicates fire"
  (define base (record-of 'auth-not-retried-control))
  (check-equal? (reasons-of base) '())
  (check-equal? (reasons-of (hash-set* base 'attempts 2)) '(control-attempt-count-mismatch))
  (check-equal? (reasons-of (hash-set* base 'retry-count 1)) '(control-unexpected-retry))
  (check-equal? (reasons-of (hash-set* base 'error-category 'rate-limit)) '(category-mutated)))

(test-case "unknown scenario records are flagged"
  (define base (record-of 'auth-not-retried-control))
  (check-equal? (reasons-of (hash-set* base 'scenario-id 'no-such-scenario)) '(unknown-scenario)))

;; ------------------------------------------------------------
;; Aggregate wiring over live records
;; ------------------------------------------------------------

(test-case "aggregate counts stay green across live rounds"
  (define recs
    (append (unbox records-box)
            (list (record-of 'persistent-quota-campaign-budget 7)
                  (record-of 'cancel-during-adaptive-overflow 7))))
  (define agg (aggregate-provider-failures recs))
  (for ([id (in-list (all-provider-failure-scenario-ids))])
    (define a (hash-ref agg id))
    (check-equal? (hash-ref a 'red-rounds) 0 (format "~a red rounds" id))
    (check-equal? (hash-ref a 'inconclusive-rounds) 0 (format "~a inconclusive" id))
    (check-true (hash-ref a 'all-green?) (format "~a all green" id))))

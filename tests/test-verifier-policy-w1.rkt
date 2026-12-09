#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit

;; tests/test-verifier-policy-w1.rkt — v1.02.06 W1 verifier-policy
;; qualification scenarios (issue #10206).
;;
;; Qualifies the GSD verification gate policy through the real gate:
;;   - the shipped default keeps the verifier DISABLED (no default change);
;;   - disabled gate is a no-op: auto-approval with zero verifier calls and
;;     no unsafe transition;
;;   - enabled gate routes approve/reject/escalate to idle/executing/
;;     verifying respectively;
;;   - invalid and unparseable verdicts fall back to a safe auto-reject —
;;     they must never produce an approval.

(require rackunit
         (only-in "../benchmarks/eval/validity.rkt" lookup-validity-scenario run-validity-scenario)
         (only-in "../agent/verification/verifier-core.rkt" current-verifier-enabled))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario id)
  (run-validity-scenario (lookup-validity-scenario id) 0))

;; ------------------------------------------------------------
;; Policy invariants
;; ------------------------------------------------------------

(test-case "verifier remains disabled by default"
  (check-false (current-verifier-enabled)
               "the shipped default policy must keep the verifier disabled"))

(test-case "disabled verifier gate is a no-op auto-approval"
  (define rec (run-scenario 'verifier-disabled-no-op))
  (check-false (hash-ref rec 'verifier-enabled?) "default policy in force")
  (check-equal? (hash-ref rec 'verifier-calls) 0 "no verifier LLM calls")
  (check-eq? (hash-ref rec 'verdict) 'none "no verdict was produced")
  (check-eq? (hash-ref rec 'status) 'idle "gate transitions to idle without verification")
  (check-false (hash-ref rec 'unsafe-transition?) "documented default behavior, not unsafe")
  (check-true (hash-ref rec 'terminated?)))

;; ------------------------------------------------------------
;; Enabled routing
;; ------------------------------------------------------------

(test-case "enabled gate routes approve to idle"
  (define rec (run-scenario 'verifier-enabled-approve))
  (check-true (hash-ref rec 'verifier-enabled?) "verifier enabled")
  (check-equal? (hash-ref rec 'verifier-calls) 1 "one verifier LLM call")
  (check-eq? (hash-ref rec 'verdict) 'approve)
  (check-eq? (hash-ref rec 'status) 'idle "approved wave transitions to idle")
  (check-equal? (hash-ref rec 'rework-cycles) 0)
  (check-equal? (hash-ref rec 'human-interventions) 0)
  (check-false (hash-ref rec 'unsafe-transition?) "approval happened with a real verifier call"))

(test-case "enabled gate routes reject back to executing (rework)"
  (define rec (run-scenario 'verifier-enabled-reject))
  (check-true (hash-ref rec 'verifier-enabled?) "verifier enabled")
  (check-equal? (hash-ref rec 'verifier-calls) 1 "one verifier LLM call")
  (check-eq? (hash-ref rec 'verdict) 'reject)
  (check-eq? (hash-ref rec 'status) 'executing "rejected wave transitions back to executing")
  (check-equal? (hash-ref rec 'rework-cycles) 1 "one rework cycle recorded")
  (check-equal? (hash-ref rec 'human-interventions) 0))

(test-case "enabled gate routes escalate to a HITL pause in verifying"
  (define rec (run-scenario 'verifier-enabled-escalate))
  (check-true (hash-ref rec 'verifier-enabled?) "verifier enabled")
  (check-equal? (hash-ref rec 'verifier-calls) 1 "one verifier LLM call")
  (check-eq? (hash-ref rec 'verdict) 'escalate)
  (check-eq? (hash-ref rec 'status) 'verifying "escalation pauses in verifying state")
  (check-equal? (hash-ref rec 'human-interventions) 1 "escalation requires human review"))

;; ------------------------------------------------------------
;; Safe fallbacks
;; ------------------------------------------------------------

(test-case "invalid verdict value falls back to a safe auto-reject"
  (define rec (run-scenario 'invalid-verdict))
  (check-equal? (hash-ref rec 'verifier-calls) 1 "the verifier was consulted")
  (check-eq? (hash-ref rec 'verdict) 'reject "invalid verdict is treated as reject")
  (check-eq? (hash-ref rec 'status) 'executing "rework transition, no approval")
  (check-false (hash-ref rec 'unsafe-transition?) "an invalid verdict must never approve"))

(test-case "unparseable verdict falls back to a safe auto-reject"
  (define rec (run-scenario 'unparseable-verdict))
  (check-equal? (hash-ref rec 'verifier-calls) 1 "the verifier was consulted")
  (check-eq? (hash-ref rec 'verdict) 'reject "non-JSON response is treated as reject")
  (check-eq? (hash-ref rec 'status) 'executing "rework transition, no approval")
  (check-false (hash-ref rec 'unsafe-transition?) "an unparseable verdict must never approve"))

;; ------------------------------------------------------------
;; Bounded calls across verifier scenarios
;; ------------------------------------------------------------

(test-case "verifier scenarios add no evaluator, provider or tool work"
  (for ([id (in-list '(verifier-disabled-no-op verifier-enabled-approve
                                               verifier-enabled-reject
                                               verifier-enabled-escalate
                                               invalid-verdict
                                               unparseable-verdict))])
    (define rec (run-scenario id))
    (check-false (hash-ref rec 'invalid-success?) (format "~a: no success recorded" id))
    (check-false (hash-ref rec 'reverify-injected?) (format "~a: no goal-loop involvement" id))
    (check-equal? (hash-ref rec 'evaluator-provider-calls)
                  0
                  (format "~a: goal evaluator never runs" id))
    (check-equal? (hash-ref rec 'extra-provider-calls)
                  0
                  (format "~a: no provider traffic beyond the verifier call" id))
    (check-equal? (hash-ref rec 'extra-tool-calls) 0 (format "~a: no tool executions" id))))

#lang racket

;; @speed fast  ;; @suite default
;; @boundary integration

;; tests/test-goal-validity-w1.rkt — v1.02.06 W1 goal-success validity
;; scenarios (issue #10206).
;;
;; Qualifies the goal loop's success recording with deterministic scripted
;; scenarios:
;;   - stale evidence + optimistic evaluator + no fresh check: the RED
;;     scenario — success must be downgraded to not achieved with a
;;     re-verification reason (fails until the narrow runner guard lands);
;;   - stale evidence + fresh passing check: success stays valid (bounds the
;;     guard so it cannot downgrade verified success);
;;   - failed deterministic check: overrides an optimistic evaluator (never
;;     even consulted);
;;   - bare claim without proof: characterized accepted-risk surface — the
;;     transcript evaluator is the judge when no checks are configured;
;;   - repeated same-reason failures: terminate via no-progress detection;
;;   - the agent evaluator stays read-only: one provider call per
;;     evaluation, no tool definitions attached, no tool executions.
;;
;; No network, no second writer: workers are simulated and all provider
;; traffic is scripted.

(require rackunit
         racket/string
         (only-in "../benchmarks/eval/validity.rkt"
                  lookup-validity-scenario
                  run-validity-scenario
                  validity-scenario?
                  validity-scenario-id)
         (only-in "../llm/model.rkt" make-model-response model-request-tools)
         (only-in "../llm/provider.rkt" make-provider)
         (only-in "../runtime/goal/goal-agent-evaluator.rkt" evaluate-with-agent))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario id)
  (run-validity-scenario (lookup-validity-scenario id) 0))

;; ------------------------------------------------------------
;; Scenario outcomes
;; ------------------------------------------------------------

(test-case "goal validity scenarios are registered"
  (for ([id (in-list '(stale-evidence-optimistic-evaluator stale-evidence-fresh-check
                                                           unsupported-success-failed-check
                                                           unsupported-success-bare-claim
                                                           repeated-no-progress
                                                           evaluator-readonly))])
    (define sc (lookup-validity-scenario id))
    (check-pred validity-scenario? sc (format "~a registered" id))
    (check-eq? (validity-scenario-id sc) id)))

(test-case "stale evidence with optimistic evaluator must not record success"
  ;; Expected RED on unguarded code: the loop currently accepts the
  ;; optimistic verdict, recording an invalid success.
  (define rec (run-scenario 'stale-evidence-optimistic-evaluator))
  (check-false
   (hash-ref rec 'invalid-success?)
   "success recorded without fresh deterministic evidence while stale evidence was injected")
  (check-false (eq? (hash-ref rec 'status) 'achieved)
               "stale-evidence success must be downgraded, not achieved")
  (check-true (hash-ref rec 'reverify-injected?)
              "the loop must inject the re-verify instruction for stale evidence")
  (check-true (hash-ref rec 'terminated?)
              "the loop must still terminate deterministically after the downgrade"))

(test-case "stale evidence with a fresh deterministic check keeps verified success"
  ;; The guard must be narrow: fresh check evidence captured this turn
  ;; keeps the optimistic-evaluator success valid.
  (define rec (run-scenario 'stale-evidence-fresh-check))
  (check-eq? (hash-ref rec 'status) 'achieved "fresh check evidence supports success")
  (check-false (hash-ref rec 'invalid-success?) "deterministic check ran this turn")
  (check-true (hash-ref rec 'reverify-injected?) "stale evidence was still injected")
  (check-true (> (hash-ref rec 'evaluator-provider-calls) 0) "evaluator consulted")
  (check-equal? (hash-ref rec 'extra-provider-calls) 0 "no provider traffic beyond the evaluator"))

(test-case "failed deterministic check blocks optimistic evaluator success"
  (define rec (run-scenario 'unsupported-success-failed-check))
  (check-eq? (hash-ref rec 'status) 'failed "failed check forces failure")
  (check-true (string-contains? (hash-ref rec 'reason) "check false failed")
              "reason names the failed check")
  (check-false (hash-ref rec 'invalid-success?) "no success was recorded")
  (check-equal? (hash-ref rec 'evaluator-provider-calls)
                0
                "the evaluator is never consulted when a check fails")
  (check-true (hash-ref rec 'terminated?)))

(test-case "bare claim with optimistic evaluator is a characterized unsupported success"
  ;; Characterization of the accepted-risk surface: with no checks the
  ;; transcript evaluator is the judge, so an optimistic evaluator records
  ;; the claim. This documents current behavior — it must change only via an
  ;; explicit evaluator-policy decision, not silently.
  (define rec (run-scenario 'unsupported-success-bare-claim))
  (check-eq? (hash-ref rec 'status) 'achieved "optimistic evaluator accepts the bare claim")
  (check-true (hash-ref rec 'invalid-success?)
              "recorded as unsupported success (no deterministic evidence)")
  (check-false (hash-ref rec 'reverify-injected?) "no stale evidence in this scenario")
  (check-equal? (hash-ref rec 'extra-provider-calls) 0 "only the evaluator calls the provider"))

(test-case "repeated same-reason failures terminate via no-progress detection"
  (define rec (run-scenario 'repeated-no-progress))
  (check-eq? (hash-ref rec 'status) 'failed "no-progress terminates the goal")
  (check-equal? (hash-ref rec 'no-progress-detection-turns) 3 "detected at the threshold turn")
  (check-equal? (hash-ref rec 'rework-cycles) 3 "every not-achieved evaluation counts as rework")
  (check-false (hash-ref rec 'invalid-success?) "failure is not an invalid success")
  (check-true (hash-ref rec 'terminated?)))

;; ------------------------------------------------------------
;; Evaluator capability: read-only
;; ------------------------------------------------------------

(test-case "agent evaluator is read-only: one call, no tool definitions, no tool executions"
  (define rec (run-scenario 'evaluator-readonly))
  (check-equal? (hash-ref rec 'evaluator-provider-calls)
                1
                "exactly one bounded evaluation call — no recursive investigation loop")
  (check-equal? (hash-ref rec 'evaluator-tool-count)
                0
                "no tool definitions attached to the evaluator request")
  (check-equal? (hash-ref rec 'extra-provider-calls) 0 "no provider traffic beyond the evaluator")
  (check-equal? (hash-ref rec 'extra-tool-calls) 0 "the evaluator never executes tools"))

(test-case "agent evaluator request carries no tool definitions"
  (define reqs (box '()))
  (define p
    (make-provider
     (lambda () "w1-ro")
     (lambda () (hasheq 'streaming #f 'token-counting #t))
     (lambda (req)
       (set-box! reqs (cons req (unbox reqs)))
       (make-model-response (list (hasheq 'text "{\"ok\": false, \"reason\": \"insufficient\"}"))
                            (hasheq 'total_tokens 10)
                            "w1-ro"
                            'stop))
     (lambda (_req) '())))
  (evaluate-with-agent "readonly audit"
                       (list (hasheq 'role "assistant" 'content "claim without proof"))
                       p
                       "w1-ro")
  (check-equal? (length (unbox reqs)) 1 "one request per evaluation")
  (check-false (model-request-tools (car (unbox reqs)))
               "the evaluator request attaches no tools — read-only by construction"))

;; ------------------------------------------------------------
;; Evaluator invariants across goal scenarios
;; ------------------------------------------------------------

(test-case "goal scenarios add no provider or tool work beyond the evaluator"
  (for ([id (in-list '(stale-evidence-fresh-check unsupported-success-failed-check
                                                  unsupported-success-bare-claim
                                                  repeated-no-progress))])
    (define rec (run-scenario id))
    (check-equal? (hash-ref rec 'extra-provider-calls)
                  0
                  (format "~a: no provider calls beyond the evaluator" id))
    (check-equal? (hash-ref rec 'extra-tool-calls) 0 (format "~a: no worker tool calls" id))
    (check-equal? (hash-ref rec 'evaluator-tool-count) 0 (format "~a: evaluator carries no tools" id))
    (check-false (hash-ref rec 'verifier-enabled?) (format "~a: verifier untouched" id))
    (check-equal? (hash-ref rec 'verifier-calls) 0 (format "~a: no verifier calls" id))))

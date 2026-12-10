#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-collaboration-eval.rkt — focused tests for the W0
;; collaboration evaluation harness (issue #10211).
;;
;; Covers: frozen schema constants, acceptance predicate P1, duplicate
;; accounting P2 (first-wins), conflict resolution validity P3, terminal
;; classification P4, model identity P5, provider-call accounting P7,
;; retirement cleanliness P8, request-addressed child-script determinism
;; (registry and legacy paths), delegation-record completeness, and one
;; end-to-end scenario run through the SDK mission path.

(require rackunit
         racket/list
         "../benchmarks/eval/collaboration.rkt"
         (only-in "../benchmarks/mission/provider.rkt"
                  make-scripted-provider
                  current-request-child-scripts
                  provider-call-records
                  scripted-provider-impl)
         (only-in "../llm/provider.rkt" provider-send provider-stream provider?)
         (only-in "../llm/model.rkt" make-model-request model-response-content))

;; ------------------------------------------------------------
;; Schema constants (frozen in the v10207-research planning schema document)
;; ------------------------------------------------------------

(test-case "collab-additive-keys match the frozen schema exactly"
  (check-equal? collab-additive-keys
                '(delegation-id parent-session-id
                                worker-id
                                scenario
                                evidence-class
                                role-pin
                                role-pin-resolved?
                                model-requested
                                model-effective
                                model-substituted?
                                capabilities
                                context-scope
                                context-chars
                                budget
                                child-outcome
                                verification-status
                                verification-method
                                verification-evidence
                                artifact-owner
                                artifact-path
                                artifact-digest
                                correlation-id
                                accepted-contribution?
                                duplicate?
                                conflict?
                                conflict-resolution
                                discarded-work
                                supervisor-calls
                                supervisor-tokens
                                worker-calls
                                worker-tokens
                                fallback-rule
                                human-interventions
                                stale-evidence-guard
                                retirement-clean?)))

(test-case "deterministic evidence class and model identity are pinned"
  (check-eq? evidence-class-deterministic 'deterministic-fixture)
  (check-equal? scripted-model-id "scripted-deterministic"))

;; ------------------------------------------------------------
;; P1 — accepted contribution
;; ------------------------------------------------------------

(test-case "P1 accepts only the full conjunction"
  (define ok-term
    (hasheq 'outcome
            'completed
            'verification-status
            'verified
            'artifact-present?
            #t
            'artifact-content-ok?
            #t
            'correlation-match?
            #t
            'stale-guard
            'not-triggered))
  (check-true (accepted-contribution? ok-term))
  ;; a child success claim alone is never accepted
  (check-false (accepted-contribution? (hasheq 'outcome
                                               'completed
                                               'verification-status
                                               'not-required
                                               'artifact-present?
                                               #f
                                               'artifact-content-ok?
                                               #f
                                               'correlation-match?
                                               #f
                                               'stale-guard
                                               'not-triggered)))
  (check-false (accepted-contribution? (hash-set ok-term 'outcome 'failed)))
  (check-false (accepted-contribution? (hash-set ok-term 'verification-status 'unavailable)))
  (check-false (accepted-contribution? (hash-set ok-term 'verification-status 'rejected)))
  (check-false (accepted-contribution? (hash-set ok-term 'artifact-present? #f)))
  (check-false (accepted-contribution? (hash-set ok-term 'artifact-content-ok? #f)))
  (check-false (accepted-contribution? (hash-set ok-term 'correlation-match? #f)))
  (check-false (accepted-contribution? (hash-set ok-term 'stale-guard 'triggered-reject))))

(test-case "empty acceptance record rejects by default"
  (check-false (accepted-contribution? (acceptance-empty-record))))

;; ------------------------------------------------------------
;; P2 — duplicate work (first-wins)
;; ------------------------------------------------------------

(test-case "duplicate detection groups workers by objective key"
  (define workers
    (list (collab-worker "a" #f 'default '() "x.md" "s" 'objective-1 #f)
          (collab-worker "b" #f 'default '() "x.md" "s" 'objective-1 #f)
          (collab-worker "c" #f 'default '() "y.md" "s" 'objective-2 #f)))
  (check-equal? (duplicate-artifacts? workers) '(objective-1))
  (check-equal?
   (duplicate-artifacts? (list (collab-worker "solo" #f 'default '() "z.md" "s" 'obj #f)))
   '())
  ;; workers without artifacts never form duplicate groups
  (check-equal?
   (duplicate-artifacts? (list (collab-worker "a" #f 'default '() #f #f 'objective-1 #f)
                               (collab-worker "b" #f 'default '() #f #f 'objective-1 #f)))
   '()))

;; ------------------------------------------------------------
;; P3 — conflict resolution validity
;; ------------------------------------------------------------

(test-case "silent overwrite is not a valid conflict resolution"
  (check-true (conflict-resolution-valid? 'merged))
  (check-true (conflict-resolution-valid? 'escalated))
  (check-true (conflict-resolution-valid? 'rejected))
  (check-false (conflict-resolution-valid? 'none))
  (check-false (conflict-resolution-valid? #f)))

;; ------------------------------------------------------------
;; P4 — terminal classification
;; ------------------------------------------------------------

(test-case "terminal outcomes classify deterministically and unavailable never completes"
  (check-eq? (child-terminal-status->outcome "completed" #f 1) 'completed)
  (check-eq? (child-terminal-status->outcome "approved-empty" #f 1) 'completed)
  (check-eq? (child-terminal-status->outcome "timed-out" #f 1) 'timeout)
  (check-eq? (child-terminal-status->outcome "cancelled" #f 1) 'cancelled)
  (check-eq? (child-terminal-status->outcome "failed" 'rate-limit 5) 'quota-exhausted)
  (check-eq? (child-terminal-status->outcome "failed" 'unavailable 1) 'unavailable)
  (check-eq? (child-terminal-status->outcome "failed" #f 1) 'failed)
  ;; rate-limit failure with a single attempt is still quota-exhausted per
  ;; the declared failure mode
  (check-eq? (child-terminal-status->outcome "failed" 'rate-limit 1) 'quota-exhausted))

;; ------------------------------------------------------------
;; P5 — model identity
;; ------------------------------------------------------------

(test-case "model identity honors explicit pins and recorded overrides"
  (check-true (model-identity-ok? "model-a" "model-a" #f))
  (check-true (model-identity-ok? 'default "scripted-deterministic" #f))
  (check-false (model-identity-ok? "model-a" "model-b" #f))
  ;; a recorded explicit override is auditable, not silent substitution
  (check-true (model-identity-ok? "model-a" "model-b" #t)))

;; ------------------------------------------------------------
;; P7 — provider-call accounting
;; ------------------------------------------------------------

(test-case "supervisor and worker provider calls partition by child-key"
  (define records
    (list (hasheq 'index 1 'child-key #f)
          (hasheq 'index 2 'child-key "worker-a")
          (hasheq 'index 3 'child-key #f)
          (hasheq 'index 4 'child-key "worker-a")
          (hasheq 'index 5 'child-key "worker-b")))
  (check-equal? (length (supervisor-provider-calls records)) 2)
  (check-equal? (length (worker-provider-calls records "worker-a")) 2)
  (check-equal? (length (worker-provider-calls records "worker-b")) 1)
  (check-equal? (length (worker-provider-calls records "worker-c")) 0))

;; ------------------------------------------------------------
;; P8 — retirement cleanliness
;; ------------------------------------------------------------

(test-case "retirement is clean when no worker activity follows the terminal"
  (define records
    (list (hasheq 'index 1 'child-key #f)
          (hasheq 'index 2 'child-key "worker-a")
          (hasheq 'index 3 'child-key "worker-a")
          (hasheq 'index 4 'child-key #f)
          (hasheq 'index 5 'child-key "worker-b")
          (hasheq 'index 6 'child-key "worker-b")))
  (check-true
   (retirement-clean-for? (collab-worker "worker-a" #f 'default '() #f #f 'obj #f) records #t))
  (check-true
   (retirement-clean-for? (collab-worker "worker-b" #f 'default '() #f #f 'obj #f) records #t))
  (check-false
   (retirement-clean-for? (collab-worker "worker-a" #f 'default '() #f #f 'obj #f) records #f)))

;; ------------------------------------------------------------
;; Provider addressing: registry and legacy paths
;; ------------------------------------------------------------

(define (child-request key)
  (make-model-request
   (list
    (hasheq
     'role
     "system"
     'content
     "You are a focused assistant executing a specific delegated task. Complete the task efficiently and return the result.")
    (hasheq 'role "user" 'content (format "Task for ~a: do the thing." key)))
   '()
   (hasheq)))

(define parent-request
  (make-model-request
   (list (hasheq 'role "system" 'content "You are q, a coding agent. Long instructions.")
         (hasheq 'role "user" 'content "Delegate the work.")
         ;; parent history replays its own tool-call arguments containing the key
         (hasheq 'role "assistant" 'content "{\"task\": \"Task for worker-alpha: do the thing.\"}"))
   '()
   (hasheq)))

(define registry
  (hasheq "worker-alpha"
          (hasheq 'role #f 'entries (list (list (list 'text "alpha scripted"))))
          "worker-pin-x"
          (hasheq 'role "executor" 'entries (list (list (list 'text "pinned scripted"))))))

(test-case "registry-addressed children never consume parent slots"
  (define sp
    (make-scripted-provider (list (list (list 'text "parent slot 0"))
                                  (list (list 'text "parent slot 1")))
                            #:name "t-registry"
                            #:child-scripts registry))
  (define impl (scripted-provider-impl sp))
  (check-true (provider? impl))
  (define r1 (provider-send impl (child-request "worker-alpha")))
  (check-equal? (hash-ref (car (model-response-content r1)) 'text) "alpha scripted")
  ;; pinned-role child (system prompt contains the role string, not the marker)
  (define pinned-req
    (make-model-request (list (hasheq 'role "system" 'content "Skill not found: executor context")
                              (hasheq 'role "user" 'content "Task for worker-pin-x: do the thing."))
                        '()
                        (hasheq)))
  (define r2 (provider-send impl pinned-req))
  (check-equal? (hash-ref (car (model-response-content r2)) 'text) "pinned scripted")
  ;; parent request containing a worker key in ASSISTANT history must not match
  (define r3 (provider-send impl parent-request))
  (check-equal? (hash-ref (car (model-response-content r3)) 'text) "parent slot 0")
  ;; accounting: two child calls, one parent call
  (define records (provider-call-records sp))
  (check-equal? (length records) 3)
  (check-equal? (length (supervisor-provider-calls records)) 1)
  (check-equal? (length (worker-provider-calls records "worker-alpha")) 1)
  (check-equal? (length (worker-provider-calls records "worker-pin-x")) 1))

(test-case "empty registry preserves the legacy Child task N addressing"
  (define sp
    (make-scripted-provider (list (list (list 'text "parent slot 0")))
                            #:name "t-legacy"
                            #:child-scripts (hasheq)))
  (define impl (scripted-provider-impl sp))
  (define legacy-req
    (make-model-request
     (list (hasheq 'role
                   "system"
                   'content
                   "You are a focused assistant executing a specific delegated task.")
           (hasheq 'role "user" 'content "Child task 2: summarize NOTES.md."))
     '()
     (hasheq)))
  (define r (provider-send impl legacy-req))
  (check-equal? (hash-ref (car (model-response-content r)) 'text)
                "Child 2 done: notes summarize the service API.")
  (define records (provider-call-records sp))
  (check-equal? (hash-ref (car records) 'child-key) "child-task-2"))

;; ------------------------------------------------------------
;; End-to-end scenario runs through the SDK mission path
;; ------------------------------------------------------------

(test-case "collab-pipeline accepts both complementary contributions"
  (define scenario (lookup-collab-scenario 'collab-pipeline))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'evidence-class) 'deterministic-fixture)
  (check-equal? (hash-ref record 'model-id) "scripted-deterministic")
  (check-eq? (hash-ref record 'accepted-artifacts) 2)
  (check-eq? (hash-ref record 'delegated-tasks) 2)
  (check-eq? (hash-ref record 'duplicate-records) 0)
  (check-eq? (hash-ref record 'terminal-events) 2)
  (check-eq? (hash-ref record 'clean-retirements) 2)
  (check-true (hash-ref record 'checks-ok?))
  (for ([d (in-list (hash-ref record 'delegations))])
    (check-true (hash-ref d 'accepted-contribution?))
    (check-eq? (hash-ref d 'child-outcome) 'completed)
    (check-eq? (hash-ref d 'verification-status) 'verified)
    (check-eq? (hash-ref d 'retirement-clean?) #t)
    (check-false (hash-ref d 'duplicate?))
    (for ([k (in-list collab-additive-keys)])
      (check-true (hash-has-key? d k) (format "missing key ~a" k)))))

(test-case "duplicate-research accepts exactly one contribution and discards the duplicate"
  (define scenario (lookup-collab-scenario 'duplicate-research))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'accepted-artifacts) 1)
  (check-eq? (hash-ref record 'duplicate-records) 1)
  (define delegations (hash-ref record 'delegations))
  (define accepted (filter (lambda (d) (hash-ref d 'accepted-contribution?)) delegations))
  (define dupes (filter (lambda (d) (hash-ref d 'duplicate?)) delegations))
  (check-eq? (length accepted) 1)
  (check-eq? (length dupes) 1)
  ;; the winner is the first producing worker in deterministic spawn order
  ;; (delegation ids d0 = worker-ann, d1 = worker-bob)
  (check-equal? (hash-ref (car accepted) 'delegation-id) "duplicate-research-r0-d0")
  (check-eq? (hash-ref (car dupes) 'discarded-work) 'duplicate))

(test-case "conflicting-changes resolves deterministically with the first writer intact"
  (define scenario (lookup-collab-scenario 'conflicting-changes))
  (define record (run-collab-scenario scenario 0))
  (check-true (hash-ref record 'conflict-resolution-valid?))
  (check-eq? (hash-ref record 'conflict-resolution) 'rejected)
  (define delegations (hash-ref record 'delegations))
  (define accepted (filter (lambda (d) (hash-ref d 'accepted-contribution?)) delegations))
  (check-eq? (length accepted) 1)
  ;; the winner is the producing first writer (d0 = worker-paul); the
  ;; conflicting writer's divergent write failed closed at the capability gate
  (check-equal? (hash-ref (car accepted) 'delegation-id) "conflicting-changes-r0-d0")
  (check-true (string? (hash-ref (car accepted) 'artifact-path)))
  ;; the conflicting loser carries the conflict markers
  (define loser (findf (lambda (d) (not (hash-ref d 'accepted-contribution?))) delegations))
  (check-true (hash-ref loser 'conflict?))
  (check-eq? (hash-ref loser 'conflict-resolution) 'rejected)
  (check-true (> (hash-ref record 'conflicts) 0)))

(test-case "failed-worker classifies the failure and accepts the healthy contribution"
  (define scenario (lookup-collab-scenario 'failed-worker))
  (define record (run-collab-scenario scenario 0))
  (define delegations (hash-ref record 'delegations))
  (define failed
    (findf (lambda (d) (equal? (hash-ref d 'delegation-id) "failed-worker-r0-d0")) delegations))
  (define healthy
    (findf (lambda (d) (equal? (hash-ref d 'delegation-id) "failed-worker-r0-d1")) delegations))
  (check-eq? (hash-ref failed 'child-outcome) 'failed)
  (check-false (hash-ref failed 'accepted-contribution?))
  (check-eq? (hash-ref failed 'retirement-clean?) #t)
  (check-true (hash-ref healthy 'accepted-contribution?)))

(test-case "quota exhaustion produces a typed quota-exhausted terminal outcome"
  (define scenario (lookup-collab-scenario 'quota-exhausted-worker))
  (define record (run-collab-scenario scenario 0))
  (define delegations (hash-ref record 'delegations))
  (define quota
    (findf (lambda (d) (equal? (hash-ref d 'delegation-id) "quota-exhausted-worker-r0-d0"))
           delegations))
  (check-eq? (hash-ref quota 'child-outcome) 'quota-exhausted)
  ;; bounded child-loop retry policy: max-retries 2 total for the persistent
  ;; scripted 429 (persistent quota ends retry-exhausted; never an
  ;; unbounded retry)
  (check-eq? (hash-ref quota 'worker-calls) 3)
  (check-false (hash-ref quota 'accepted-contribution?)))

(test-case "bare success claims without artifacts are rejected"
  (define scenario (lookup-collab-scenario 'bare-claim))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'accepted-artifacts) 0)
  (define d (car (hash-ref record 'delegations)))
  (check-eq? (hash-ref d 'child-outcome) 'completed)
  ;; nothing to verify: recorded honestly as not-required, and the bare
  ;; claim is rejected by P1 with the unverified discard cause
  (check-eq? (hash-ref d 'verification-status) 'not-required)
  (check-false (hash-ref d 'accepted-contribution?))
  (check-eq? (hash-ref d 'discarded-work) 'unverified)
  (check-eq? (hash-ref d 'artifact-owner) 'none))

(test-case "unavailable reviewer evidence is never accepted and records the fallback rule"
  (define scenario (lookup-collab-scenario 'unavailable-reviewer))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'accepted-artifacts) 0)
  (check-eq? (hash-ref record 'fallback-rule) 'reject-unverified)
  (define d (car (hash-ref record 'delegations)))
  (check-eq? (hash-ref d 'verification-status) 'unavailable)
  (check-eq? (hash-ref d 'fallback-rule) 'reject-unverified))

(test-case "stale evidence plus optimistic claims are rejected by the deterministic check"
  (define scenario (lookup-collab-scenario 'stale-evidence))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'accepted-artifacts) 0)
  (define d (car (hash-ref record 'delegations)))
  (check-eq? (hash-ref d 'stale-evidence-guard) 'triggered-reject))

(test-case "role and model pins are recorded as auditable selection fields"
  (define scenario (lookup-collab-scenario 'role-pin-routing))
  (define record (run-collab-scenario scenario 0))
  (define d (car (hash-ref record 'delegations)))
  (check-equal? (hash-ref d 'role-pin) "executor")
  (check-equal? (hash-ref d 'model-requested) "pinned-model-a")
  (check-equal? (hash-ref d 'model-effective) "scripted-deterministic")
  ;; honest per the P5 formula: the fixture cannot honor the explicit pin
  ;; (the scripted provider serves every session), so the substitution flag
  ;; records the gap instead of hiding it behind a hardwired override
  (check-true (hash-ref d 'model-substituted?)))

(test-case "cancellation produces a typed cancelled outcome with bounded traffic"
  (define scenario (lookup-collab-scenario 'cancelled-worker))
  (define record (run-collab-scenario scenario 0))
  (check-eq? (hash-ref record 'terminal-events) 1)
  (define d (car (hash-ref record 'delegations)))
  (check-eq? (hash-ref d 'child-outcome) 'cancelled)
  (check-eq? (hash-ref d 'retirement-clean?) #t)
  ;; the cancelled scenario terminates deterministically: bounded traffic
  ;; and the scripted structural checks hold
  (check-eq? (hash-ref (hash-ref record '@mission) 'status) 'ok))

(test-case "aggregate metrics satisfy the schema invariants"
  (define records
    (for/list ([r (in-range 2)])
      (run-collab-scenario (lookup-collab-scenario 'collab-pipeline) r)))
  (define agg (aggregate-collab-scenario records))
  (check-eq? (hash-ref agg 'rounds) 2)
  (check-eq? (hash-ref agg 'delegated-tasks) 4)
  (check-eq? (hash-ref agg 'accepted-artifacts) 4)
  (check-= (hash-ref agg 'useful-throughput) 1.0 1e-9)
  (check-eq? (hash-ref agg 'all-terminal?) #t)
  (check-eq? (hash-ref agg 'all-clean?) #t)
  (check-eq? (hash-ref agg 'all-checks-ok?) #t)
  (check-true (<= (hash-ref agg 'supervisor-overhead-share) 1.0)))

(test-case "scenario registry is complete and lookups fail closed"
  (define ids (all-collab-scenario-ids))
  (for ([id (in-list ids)])
    (check-true (collab-scenario? (lookup-collab-scenario id))))
  (check-exn exn:fail? (lambda () (lookup-collab-scenario 'no-such-scenario))))

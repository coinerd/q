#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-contribution-w3.rkt — focused tests for the v1.02.07 W3
;; integration and recovery wave (issue #10214).
;;
;; Covers: the runtime contribution authority (terminal classification P4,
;; acceptance evaluation P1, conflict-resolution validity P3, fallback
;; authority), append-only contribution ledger events (correlation id,
;; content digest, canonical event kinds, unavailable never accepted), the
;; task-memory codec round-trip, and per-scenario ledger integration through
;; the SDK-path harness.

(require rackunit
         racket/list
         (only-in "../runtime/collaboration/contribution.rkt"
                  classify-child-outcome
                  evaluate-acceptance
                  conflict-resolution-valid?
                  fallback-rule-valid?
                  unavailable-evidence-fallback
                  contribution-decision-event)
         (only-in "../runtime/task-memory/outcome-capture.rkt" make-capture-context)
         (only-in "../runtime/task-memory/types.rkt"
                  task-ledger-event?
                  task-ledger-event-event-kind
                  task-ledger-event-correlation-id
                  task-ledger-event-payload
                  task-ledger-event-content-digest)
         (only-in "../runtime/task-memory/codec.rkt" ledger-event->json json->ledger-event)
         (only-in "../benchmarks/eval/collaboration.rkt" lookup-collab-scenario run-collab-scenario))

;; ------------------------------------------------------------
;; P4 — terminal classification
;; ------------------------------------------------------------

(test-case "terminal classification maps typed statuses deterministically"
  (check-eq? (classify-child-outcome "completed" #f 1) 'completed)
  (check-eq? (classify-child-outcome "approved-empty" #f 1) 'completed)
  (check-eq? (classify-child-outcome "timed-out" #f 1) 'timeout)
  (check-eq? (classify-child-outcome "cancelled" #f 1) 'cancelled)
  (check-eq? (classify-child-outcome "failed" 'rate-limit 3) 'quota-exhausted)
  (check-eq? (classify-child-outcome "failed" 'unavailable 1) 'unavailable)
  (check-eq? (classify-child-outcome "failed" #f 1) 'failed)
  ;; missing terminal evidence never completes
  (check-eq? (classify-child-outcome #f #f 0) 'failed))

;; ------------------------------------------------------------
;; P1 — acceptance evaluation
;; ------------------------------------------------------------

(test-case "acceptance requires the full conjunction; claims alone never accept"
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
  (check-true (evaluate-acceptance ok-term))
  (check-false (evaluate-acceptance (hash-set ok-term 'outcome 'failed)))
  (check-false (evaluate-acceptance (hasheq 'outcome 'completed 'verification-status 'not-required)))
  (check-false (evaluate-acceptance (hash-set ok-term 'artifact-present? #f)))
  (check-false (evaluate-acceptance (hash-set ok-term 'correlation-match? #f)))
  (check-false (evaluate-acceptance (hash-set ok-term 'stale-guard 'triggered-reject))))

;; ------------------------------------------------------------
;; P3 — conflict resolution and fallback authority
;; ------------------------------------------------------------

(test-case "conflict resolutions are bounded; silent overwrite is invalid"
  (check-true (conflict-resolution-valid? 'merged))
  (check-true (conflict-resolution-valid? 'escalated))
  (check-true (conflict-resolution-valid? 'rejected))
  (check-false (conflict-resolution-valid? 'none))
  (check-false (conflict-resolution-valid? #f)))

(test-case "fallback rules are bounded and unavailable evidence defaults to rejection"
  (check-false (fallback-rule-valid? 'retry-anyway))
  (check-true (fallback-rule-valid? 'reject-unverified))
  (check-true (fallback-rule-valid? 'escalate-unverified))
  (check-eq? (unavailable-evidence-fallback 'reject-unverified) 'reject-unverified)
  (check-eq? (unavailable-evidence-fallback 'escalate-unverified) 'escalate-unverified)
  ;; anything else falls back to the safe default, never silent approval
  (check-eq? (unavailable-evidence-fallback 'whatever) 'reject-unverified))

;; ------------------------------------------------------------
;; Ledger integration — append-only contribution events
;; ------------------------------------------------------------

(define ctx
  (make-capture-context #:session-id "sess-parent"
                        #:project-id "/tmp/project"
                        #:task-id "scen-r0-d0"
                        #:parent-task-id #f
                        #:branch-id "collab"
                        #:turn-id "r0"
                        #:request-id "scen-r0-d0"
                        #:assembly-id "collab"
                        #:session-seq 1))

(test-case "accepted contributions record verification-passed ledger events with correlation"
  (define ev
    (contribution-decision-event ctx
                                 'accepted
                                 "artifact:src/greet.rkt"
                                 #:worker-id "worker-alpha"
                                 #:artifact-path "src/greet.rkt"
                                 #:artifact-digest "abc123"
                                 #:correlation-id "scen-r0-d0"
                                 #:terminal-outcome 'completed
                                 #:verification-method 'deterministic-check
                                 #:evidence-class 'deterministic-fixture
                                 #:claim-digest "def456"))
  (check-true (task-ledger-event? ev))
  (check-eq? (task-ledger-event-event-kind ev) 'verification-passed)
  (check-equal? (task-ledger-event-correlation-id ev) "scen-r0-d0")
  (check-eq? (hash-ref (task-ledger-event-payload ev) 'contribution-accepted) #t)
  (check-equal? (hash-ref (task-ledger-event-payload ev) 'artifact-owner-key "none")
                "none") ; absent key falls back
  (check-true (> (string-length (task-ledger-event-content-digest ev)) 0)))

(test-case "rejected and unavailable decisions record verification-failed, never accepted"
  (define rejected
    (contribution-decision-event ctx
                                 'rejected
                                 "artifact:none"
                                 #:worker-id "worker-bare"
                                 #:correlation-id "scen-r0-d1"
                                 #:terminal-outcome 'completed
                                 #:verification-method 'none
                                 #:claim-digest "abc"))
  (check-eq? (task-ledger-event-event-kind rejected) 'verification-failed)
  (check-eq? (hash-ref (task-ledger-event-payload rejected) 'contribution-accepted) #f)
  ;; unavailable evidence records the fallback rule in the payload
  (define unavailable
    (contribution-decision-event ctx
                                 'unavailable
                                 "review:unavailable"
                                 #:worker-id "worker-rose"
                                 #:correlation-id "scen-r0-d2"
                                 #:terminal-outcome 'unavailable
                                 #:fallback-rule 'reject-unverified))
  (check-eq? (task-ledger-event-event-kind unavailable) 'verification-failed)
  (check-equal? (hash-ref (task-ledger-event-payload unavailable) 'fallback-rule) "reject-unverified")
  (check-eq? (hash-ref (task-ledger-event-payload unavailable) 'contribution-accepted) #f))

(test-case "decision payloads are digest-bound and deterministic"
  (define ev1
    (contribution-decision-event ctx
                                 'accepted
                                 "artifact:a"
                                 #:worker-id "w"
                                 #:correlation-id "c"
                                 #:claim-digest "d"))
  (define ev2
    (contribution-decision-event ctx
                                 'accepted
                                 "artifact:a"
                                 #:worker-id "w"
                                 #:correlation-id "c"
                                 #:claim-digest "d"))
  (check-equal? (task-ledger-event-content-digest ev1) (task-ledger-event-content-digest ev2))
  (define ev3
    (contribution-decision-event ctx
                                 'rejected
                                 "artifact:a"
                                 #:worker-id "w"
                                 #:correlation-id "c"
                                 #:claim-digest "d"))
  (check-not-equal? (task-ledger-event-content-digest ev1) (task-ledger-event-content-digest ev3)))

(test-case "contribution events survive the task-memory codec round-trip"
  (define ev
    (contribution-decision-event ctx
                                 'accepted
                                 "artifact:src/mod.rkt"
                                 #:worker-id "worker-1"
                                 #:artifact-path "src/mod.rkt"
                                 #:artifact-digest "digest-1"
                                 #:correlation-id "c-1"
                                 #:terminal-outcome 'completed
                                 #:verification-method 'deterministic-check
                                 #:evidence-class 'deterministic-fixture
                                 #:claim-digest "claim-1"))
  (define json (ledger-event->json ev))
  (define back (json->ledger-event json))
  (check-true (task-ledger-event? back))
  (check-equal? (task-ledger-event-correlation-id back) (task-ledger-event-correlation-id ev))
  (check-equal? (task-ledger-event-event-kind back) (task-ledger-event-event-kind ev))
  (check-equal? (task-ledger-event-payload back) (task-ledger-event-payload ev)))

;; ------------------------------------------------------------
;; Scenario-level ledger integration (SDK path)
;; ------------------------------------------------------------

(test-case "every delegation decision in a scenario becomes a ledger event"
  (define record (run-collab-scenario (lookup-collab-scenario 'collab-pipeline) 0))
  (check-eq? (hash-ref record 'delegated-tasks) 2)
  (check-eq? (hash-ref record 'contribution-events) 2)
  (check-true (hash-ref record 'ledger-roundtrip?)))

(test-case "unavailable-reviewer scenario records a non-accepted ledger event"
  (define record (run-collab-scenario (lookup-collab-scenario 'unavailable-reviewer) 0))
  (check-eq? (hash-ref record 'accepted-artifacts) 0)
  (check-eq? (hash-ref record 'contribution-events) 1)
  (check-true (hash-ref record 'ledger-roundtrip?))
  (define d (car (hash-ref record 'delegations)))
  (check-eq? (hash-ref d 'verification-status) 'unavailable))

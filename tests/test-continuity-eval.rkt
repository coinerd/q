#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-continuity-eval.rkt — focused tests for the W0 continuity
;; evaluation harness (issue #10217).
;;
;; Covers: frozen schema constants, marker determinism and channel
;; distinctness, retention accounting, compaction/edit event observation,
;; workload table completeness, record key completeness for one end-to-end
;; compaction workload through the production session loop, and the
;; aggregation/jsexpr projection round shape.

(require rackunit
         racket/list
         "../benchmarks/eval/continuity.rkt")

;; ------------------------------------------------------------
;; Schema constants (frozen in the release schema §3)
;; ------------------------------------------------------------

(test-case "continuity-record-keys match the frozen schema exactly"
  ;; Schema revision 1 (2026-12-11, before G31+ freeze): 20-key final set —
  ;; context-chars + context-tokens-est replace the draft context-tokens;
  ;; red-reasons added. See the release validation record.
  (check-equal? continuity-record-keys
                '(workload-id round
                              evidence-class
                              boundary-crossed
                              annotation-count
                              annotation-hits
                              retention-rate
                              task-identity-ok?
                              stale-evidence-current?
                              accepted-preserved?
                              repeated-work-count
                              context-chars
                              context-tokens-est
                              continuation-ok?
                              isolation-ok?
                              session-id-before
                              session-id-after
                              resume-source
                              red-reasons
                              notes)))

(test-case "evidence class and model id are the deterministic fixture family"
  (check-equal? evidence-class-deterministic 'deterministic-fixture)
  (check-equal? scripted-model-id "scripted-deterministic"))

;; ------------------------------------------------------------
;; Workload table
;; ------------------------------------------------------------

(test-case "all continuity workloads are registered"
  (check-equal? (all-continuity-workload-ids)
                '(cont-compaction-midtask cont-restart-unresolved
                                          cont-handoff-sessions
                                          cont-requirements-memory
                                          cont-stale-evidence
                                          cont-fork-cancel
                                          cont-long-retrieval
                                          cont-lost-context-dup
                                          cont-restart-checkpoint)))

(test-case "lookup returns the requested workload and rejects unknown ids"
  (define w (lookup-continuity-workload 'cont-compaction-midtask))
  (check-equal? (continuity-workload-id w) 'cont-compaction-midtask)
  (check-equal? (continuity-workload-boundary w) 'compaction)
  (check-equal? (continuity-workload-predicates w) '(K1 K6 K7))
  (check-exn exn:fail:user? (lambda () (lookup-continuity-workload 'cont-nonexistent))))

;; ------------------------------------------------------------
;; Pure helpers
;; ------------------------------------------------------------

(test-case "critical markers are deterministic and channel-distinct"
  (define a (critical-marker 'user 3))
  (define b (critical-marker 'user 3))
  (check-equal? a b)
  (check-equal? a "@critical(user-r3)")
  (check-not-equal? (critical-marker 'user 3) (critical-marker 'toolres 3))
  (check-not-equal? (critical-marker 'user 3) (critical-marker 'file 3)))

(test-case "retention accounting counts hits over planted markers"
  (define captures (list "payload containing @critical(user-r1) here" "another capture"))
  (define counts (retention-counts (list "@critical(user-r1)" "@critical(file-r1)") captures))
  (check-equal? counts (list (cons "@critical(user-r1)" #t) (cons "@critical(file-r1)" #f)))
  (check-equal? (retention-rate counts) 1/2)
  (check-equal? (retention-rate '()) 1))

(test-case "chars->est-tokens uses the documented divisor"
  (check-equal? (chars->est-tokens 0) 0)
  (check-equal? (chars->est-tokens 40) 10)
  (check-equal? (chars->est-tokens 43) 10))

;; ------------------------------------------------------------
;; Event observation
;; ------------------------------------------------------------

(test-case "compaction observation matches both event shapes"
  (check-false (observed-compaction? '()))
  ;; The warning (budget-exceeded) fires before compaction runs; only the
  ;; completion events count as "observed".
  (check-false (observed-compaction? (list (hasheq 'name "compaction.warning" 'payload (hasheq)))))
  (check-false (observed-compaction?
                (list (hasheq 'name "compaction" 'payload (hasheq 'reason "budget-exceeded")))))
  (check-true (observed-compaction?
               (list (hasheq 'name "compaction" 'payload (hasheq 'reason "compaction-complete")))))
  (check-true (observed-compaction? (list (hasheq 'name "compaction.completed" 'payload (hasheq)))))
  (check-false (observed-compaction?
                (list (hasheq 'name "tool.execution.started" 'payload (hasheq))))))

(test-case "edit completion counting filters by tool name"
  (define events
    (list (hasheq 'name
                  "tool.execution.correlated-completed"
                  'payload
                  (hasheq 'tool-name "edit" 'tool-call-id "c1"))
          (hasheq 'name
                  "tool.execution.correlated-completed"
                  'payload
                  (hasheq 'tool-name "bash" 'tool-call-id "c2"))
          (hasheq 'name
                  "tool.execution.correlated-completed"
                  'payload
                  (hasheq 'tool-name "edit" 'tool-call-id "c3"))))
  (check-equal? (count-edit-completions events) 2))

;; ------------------------------------------------------------
;; End-to-end: compaction workload through the production session loop
;; ------------------------------------------------------------

(test-case "cont-compaction-midtask crosses the live compaction boundary and reports a complete record"
  (define w (lookup-continuity-workload 'cont-compaction-midtask))
  (define rec (run-continuity-workload w 1))
  ;; Exact frozen key set.
  (check-equal? (sort (hash-keys rec) symbol<?) (sort continuity-record-keys symbol<?))
  ;; Schema identity fields.
  (check-equal? (hash-ref rec 'workload-id) 'cont-compaction-midtask)
  (check-equal? (hash-ref rec 'round) 1)
  (check-equal? (hash-ref rec 'evidence-class) 'deterministic-fixture)
  (check-equal? (hash-ref rec 'boundary-crossed) 'compaction)
  ;; The boundary was crossed: three markers planted, compaction observed.
  (check-equal? (hash-ref rec 'annotation-count) 3)
  (check-true (string-contains? (hash-ref rec 'notes) "compaction-observed:#t")
              "live production compaction must fire under the small context budget")
  ;; Continuation completed after the boundary.
  (check-true (hash-ref rec 'continuation-ok?))
  ;; Retention is recorded as an exact rational in [0, 1].
  (define rr (hash-ref rec 'retention-rate))
  (check-true (and (rational? rr) (<= 0 rr 1)))
  ;; Session identity is preserved across the boundary.
  (check-equal? (hash-ref rec 'session-id-before) (hash-ref rec 'session-id-after))
  ;; Aggregate projection over one round.
  (define agg (aggregate-continuity (list rec)))
  (check-equal? (hash-ref (hash-ref agg 'cont-compaction-midtask) 'rounds) 1)
  (define j (continuity-record->jsexpr rec))
  (check-true (hash? j)))

;; ------------------------------------------------------------
;; W1 (#10218): durable ledger → bounded active checkpoint across restart
;; ------------------------------------------------------------

(test-case "cont-restart-checkpoint projects a durable bounded checkpoint across restart"
  (define w (lookup-continuity-workload 'cont-restart-checkpoint))
  (check-equal? (continuity-workload-id w) 'cont-restart-checkpoint)
  (check-equal? (continuity-workload-boundary w) 'restart)
  (check-equal? (continuity-workload-predicates w) '(K1 K4))
  (define rec (run-continuity-workload w 1))
  ;; Exact frozen key set — no schema drift from W1 evidence.
  (check-equal? (sort (hash-keys rec) symbol<?) (sort continuity-record-keys symbol<?))
  (check-equal? (hash-ref rec 'workload-id) 'cont-restart-checkpoint)
  (check-equal? (hash-ref rec 'evidence-class) 'deterministic-fixture)
  (check-equal? (hash-ref rec 'session-id-before) (hash-ref rec 'session-id-after))
  ;; The observations below must hold once the W1 production wiring lands.
  (define notes (hash-ref rec 'notes))
  (check-true (string-contains? notes "checkpoint-observed:#t")
              "resumed request must carry the projected checkpoint message")
  (check-true (regexp-match? #px"ledger-events:[1-9]" notes)
              "typed outcomes must be appended as durable ledger events")
  (check-true (string-contains? notes "replay-ok:#t")
              "replay must equal fresh projection across the restart boundary")
  (check-true (string-contains? notes "secret-leak:#f")
              "raw tool output canary must never enter the checkpoint")
  (check-true (string-contains? notes "provider-order-ok:#t")
              "provider message order must be preserved around the injection")
  (check-equal? (continuity-red-reasons rec) '())
  (check-true (hash-ref rec 'continuation-ok?))
  (define rr (hash-ref rec 'retention-rate))
  (check-true (and (rational? rr) (<= 0 rr 1))))

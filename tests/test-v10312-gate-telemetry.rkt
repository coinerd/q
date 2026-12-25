#lang racket

;; @covers runtime/context-assembly/completion-gate-telemetry.rkt
;; @covers runtime/context-assembly/trusted-evidence.rkt
;; @covers tools/builtins/set-task-state.rkt
;; @covers benchmarks/eval/v10311-offline-evaluation.rkt
;; @covers benchmarks/eval/v10312-discriminating-workloads.rkt

;; @speed fast
;; @suite default
;; @boundary unit

;; P1: bounded direct gate telemetry, discriminating offline
;; workloads, unavailable-metric honesty and accounting consolidation.

(require racket/list
         rackunit
         "../runtime/context-assembly/completion-gate-telemetry.rkt"
         "../runtime/context-assembly/completion-verification.rkt"
         "../runtime/context-assembly/trusted-evidence.rkt"
         "../runtime/goal/goal-state.rkt"
         "../runtime/goal/workspace-revision.rkt"
         "../tools/builtins/set-task-state.rkt"
         "../tools/exec-context.rkt"
         (only-in "../tools/tool.rkt" tool-result-details)
         "../util/tool/tool-types.rkt"
         "../benchmarks/eval/campaign-accounting.rkt"
         "../benchmarks/eval/coding.rkt"
         "../benchmarks/eval/behavioral-oracle.rkt"
         "../benchmarks/eval/v10311-offline-evaluation.rkt"
         "../benchmarks/eval/v10312-discriminating-workloads.rkt"
         "../benchmarks/mission/runner.rkt"
         "../util/event/event-bus.rkt"
         "../util/event/event.rkt")

(define (collector)
  (define events (box '()))
  (values (lambda (name payload)
            (set-box! events (cons (hash-set payload 'name name) (unbox events))))
          (lambda () (reverse (unbox events)))))

(define (telemetry-only events)
  (filter (lambda (e) (completion-gate-telemetry-event? (hash-ref e 'name #f))) events))

(test-case "B0 telemetry schema is a bounded allowlist with no payload leakage"
  (define ev
    (make-completion-gate-event "tool.completion-gate.refused"
                                (hasheq 'task-complete
                                        #t
                                        'completion-status
                                        'verification-failed
                                        'attempts
                                        1
                                        'budget-exhausted?
                                        #f
                                        'admitted?
                                        #f
                                        'raw-arguments
                                        "SECRET"
                                        'path
                                        "/etc/passwd")))
  (check-true (valid-completion-gate-event? ev))
  (check-equal? (hash-ref ev 'schema-version) "v1")
  (check-false (hash-has-key? ev 'raw-arguments))
  (check-false (hash-has-key? ev 'path))
  (check-false (valid-completion-gate-event? (hash-set ev 'extra 1))))

(test-case "T1 feature-off emits no gate telemetry and leaves completion unchanged"
  (define-values (pub collected) (collector))
  (define r
    (parameterize ([current-completion-verification-enabled #f])
      (set-task-state-handler (hasheq 'state "idle" 'event "task-complete")
                              (make-exec-context #:event-publisher pub))))
  (check-false (tool-result-is-error? r))
  (check-equal? (telemetry-only (collected)) '()))

(test-case "T2 producer records preflight-reason and verification-ms from real checks"
  (define cfg
    (hasheq 'task-id
            "t2"
            'session-id
            "s2"
            'turn-id
            1
            'scope
            "v10312::t2"
            'checks
            (list (make-goal-check #:command "exit 0" #:label "t2-pass"))
            'directory
            #f))
  (define stable (cons "v10312" "tree-t2"))
  (parameterize ([current-revision-snapshot stable]
                 [current-completion-verification-enabled #t]
                 [current-verification-config cfg]
                 [current-completion-attempts (box 0)]
                 [current-completion-evidence-log-path #f])
    (define ev (produce-completion-evidence! #:config cfg))
    (check-equal? (hash-ref ev 'result) 'pass)
    (check-equal? (hash-ref ev 'preflight-reason) #f)
    (check-true (exact-nonnegative-integer? (hash-ref ev 'verification-ms)))
    (check-equal? (hash-ref ev 'checks-count) 1)
    (check-equal? (hash-ref ev 'timed-out-checks) 0))
  (parameterize ([current-revision-snapshot stable]
                 [current-completion-verification-enabled #t]
                 [current-verification-config cfg]
                 [current-completion-attempts (box 4)]
                 [current-completion-verification-max-attempts 3]
                 [current-completion-evidence-log-path #f])
    (define ev (produce-completion-evidence! #:config cfg))
    (check-equal? (hash-ref ev 'result) 'unavailable)
    (check-equal? (hash-ref ev 'preflight-reason) 'budget-exhausted)
    (check-equal? (hash-ref ev 'verification-ms) 0)
    (check-equal? (hash-ref ev 'checks-count) 0)))

(test-case "D-W1..D-W4 discriminating workloads exercise refusal, partial, drift and budget"
  (define baseline (b1-offline-gate-baseline))
  (check-true (hash-ref baseline 'schema-valid?))
  (check-false (hash-ref baseline 'credential-used?))
  (check-equal? (hash-ref baseline 'live-calls) 0)
  (define scenarios (hash-ref baseline 'scenarios))
  (define dw1 (hash-ref scenarios 'dw1))
  (check-true (hash-ref dw1 'off-arm-admitted?))
  (check-equal? (hash-ref dw1 'off-arm-gate-events) 0)
  (check-true (hash-ref dw1 'pre-fix-refused?))
  (check-equal? (hash-ref dw1 'refusals) 2)
  (check-equal? (hash-ref dw1 'admissions) 1)
  (define dw2 (hash-ref scenarios 'dw2))
  (check-true (hash-ref dw2 'partial-refused?))
  (check-true (hash-ref dw2 'complete-admitted?))
  (define dw3 (hash-ref scenarios 'dw3))
  (check-true (hash-ref dw3 'refused?))
  (define dw4 (hash-ref scenarios 'dw4))
  (check-true (hash-ref dw4 'refused?))
  (check-equal? (hash-ref dw4 'preflight-reason) "budget-exhausted")
  (check-equal? (hash-ref dw4 'attempts) 4))

(test-case "B2 W17 unavailable semantics preserved; new telemetry flips to directly-measured"
  (define b2 (b2-w17-reader-regression))
  (define hist (hash-ref b2 'historical))
  (check-equal? (hash-ref hist 'gate-exercise) "unavailable")
  (check-equal? (hash-ref hist 'gate-attempts) "unavailable")
  (check-equal? (hash-ref hist 'gate-overhead) "unavailable")
  (check-equal? (hash-ref hist 'premature-claim) "unavailable")
  (define mod (hash-ref b2 'modern))
  (check-equal? (hash-ref mod 'gate-attempts) 1)
  (check-equal? (hash-ref mod 'gate-exercised-runs) 1)
  (check-equal? (hash-ref mod 'verification-overhead) 42)
  (check-equal? (hash-ref mod 'premature-claim-runs) 1))

(test-case "C1 single authoritative model-time summation and C2 status-aware aggregation"
  (check-equal? (attempt-model-time (list (hasheq 'start-ms 10 'end-ms 40)
                                          (hasheq 'start-ms 50 'end-ms 70)
                                          (hasheq 'start-ms 100 'end-ms 90)))
                50)
  (define hist (hasheq 'economy (hasheq 'independent-checks 5 'bash-starts 3)))
  (define measured
    (hash-set hist 'completion-verification (hasheq 'attempts 2 'result "pass" 'duration-ms 17)))
  (define hm (research-metrics-from-records (list hist)))
  (define mm (research-metrics-from-records (list measured)))
  (check-equal? (hash-ref hm 'gate-attempts) "unavailable")
  (check-equal? (hash-ref (hash-ref hm 'research-metric-statuses) 'verification-overhead)
                "unavailable")
  (check-equal? (hash-ref mm 'gate-attempts) 2)
  (check-equal? (hash-ref mm 'verification-overhead) 17)
  (define agg (aggregate-research-metrics (list hm mm) 2 0))
  (check-equal? (hash-ref agg 'gate-attempts) "unavailable")
  (check-equal? (hash-ref (hash-ref agg 'research-metric-statuses) 'gate-attempts) "unavailable"))

(test-case "C4 fixture notes literal equality across coding and behavioral oracle"
  (check-equal? interface-notes-content interface-notes-expected))

;; ---------------------------------------------------------------------------
;; Final qualification: end-to-end tap persistence, JSON-safe enums,
;; refused-vs-premature semantics, per-run non-exercise and ON/OFF applicability.
;; ---------------------------------------------------------------------------

(define (gate-envelope name payload)
  (make-event name 1798210953 "s" "t" payload))

(test-case "mission event tap persists allowlisted telemetry with JSON-safe enum values"
  (define-values (tap entries) (make-event-tap))
  (tap (gate-envelope "tool.completion-gate.evidence"
                      (make-completion-gate-event "tool.completion-gate.evidence"
                                                  (hasheq 'attempts
                                                          1
                                                          'result
                                                          'fail
                                                          'verification-ms
                                                          42
                                                          'checks-count
                                                          1
                                                          'timed-out-checks
                                                          0
                                                          'preflight-reason
                                                          #f
                                                          'forbidden
                                                          "secret-path"))))
  (tap (gate-envelope "tool.completion-gate.decision"
                      (make-completion-gate-event
                       "tool.completion-gate.decision"
                       (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))))
  (define captured (entries))
  (check-equal? (length captured) 2)
  (define ev (first captured))
  (check-equal? (hash-ref ev 'result) "fail")
  (check-false (hash-has-key? ev 'forbidden))
  (for ([v (in-hash-values ev)])
    (check-false (symbol? v))))

(test-case "single extraction seam separates refusals, premature claims, correction and admission"
  (define evs (lambda (name fields) (hash-set (make-completion-gate-event name fields) 'name name)))
  (define events
    (list (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))
          (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       1
                       'result
                       'fail
                       'verification-ms
                       40
                       'preflight-reason
                       #f
                       'checks-count
                       1
                       'timed-out-checks
                       0))
          (evs "tool.completion-gate.refused"
               (hasheq 'task-complete
                       #t
                       'admitted?
                       #f
                       'attempts
                       1
                       'binding-complete?
                       #t
                       'evidence-present?
                       #t
                       'completion-status
                       'verification-failed))
          (evs "tool.completion-gate.refused"
               (hasheq 'task-complete
                       #t
                       'admitted?
                       #f
                       'attempts
                       1
                       'binding-complete?
                       #t
                       'evidence-present?
                       #f
                       'completion-status
                       'verification-unavailable))
          (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       2
                       'result
                       'pass
                       'verification-ms
                       55
                       'preflight-reason
                       #f
                       'checks-count
                       2
                       'timed-out-checks
                       0))
          (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #t 'gate-enabled? #t 'evidence-produced? #t))
          (evs "tool.completion-gate.admitted" (hasheq 'task-complete #t 'admitted? #t 'attempts 2))))
  (define ev (completion-gate-evidence-from-events events))
  (define claims (hash-ref ev 'completion-claim))
  (check-equal? (hash-ref claims 'refused-completions) 2)
  (check-equal? (hash-ref claims 'premature-claims) 1)
  (check-equal? (hash-ref claims 'admitted) 1)
  (check-equal? (hash-ref (hash-ref ev 'completion-verification) 'result) "pass")
  (check-equal? (hash-ref (hash-ref ev 'completion-verification) 'duration-ms) 95)
  (check-equal? (hash-ref (hash-ref ev 'completion-verification) 'attempts) 3)
  (check-false (hash-ref (completion-gate-evidence-from-events '()) 'completion-verification)))

(test-case "successive 40 ms and 55 ms checks contribute 95 ms total and preserve final result"
  (define evs (lambda (name fields) (hash-set (make-completion-gate-event name fields) 'name name)))
  (define events
    (list (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       1
                       'result
                       'fail
                       'verification-ms
                       40
                       'preflight-reason
                       #f
                       'checks-count
                       1
                       'timed-out-checks
                       0))
          (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       1
                       'result
                       'pass
                       'verification-ms
                       55
                       'preflight-reason
                       #f
                       'checks-count
                       2
                       'timed-out-checks
                       0))))
  (define ev (completion-gate-evidence-from-events events))
  (define cv (hash-ref ev 'completion-verification))
  (check-equal? (hash-ref cv 'duration-ms) 95)
  (check-equal? (hash-ref cv 'attempts) 2)
  (check-equal? (hash-ref cv 'result) "pass")
  (define rec
    (hasheq 'treatment-arm
            "ON"
            'workload
            "test-fix"
            'completion-gate-telemetry
            events
            'completion-verification
            cv))
  (check-equal? (hash-ref (research-metrics-from-records (list rec)) 'verification-overhead) 95)
  (check-equal? (hash-ref (research-metrics-from-records (list rec)) 'gate-attempts) 2))

(test-case "ON/OFF applicability, per-run non-exercise and refused vs premature claim semantics"
  (define evs (lambda (name fields) (hash-set (make-completion-gate-event name fields) 'name name)))
  (define on-telemetry
    (list (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))
          (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))
          (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       1
                       'result
                       'fail
                       'verification-ms
                       31
                       'preflight-reason
                       #f
                       'checks-count
                       1
                       'timed-out-checks
                       0))
          (evs "tool.completion-gate.refused"
               (hasheq 'task-complete
                       #t
                       'admitted?
                       #f
                       'attempts
                       1
                       'binding-complete?
                       #t
                       'evidence-present?
                       #t
                       'completion-status
                       'verification-unavailable))))
  (define on-rec
    (hasheq 'treatment-arm
            "ON"
            'workload
            "test-fix"
            'completion-gate-telemetry
            on-telemetry
            'completion-verification
            (hasheq 'attempts 1 'result "fail" 'duration-ms 31)
            'completion-claim
            (hasheq 'refused-completions
                    1
                    'premature-claims
                    0
                    'admitted
                    0
                    'status
                    "verification-unavailable")))
  (define off-rec (hasheq 'treatment-arm "OFF" 'workload "test-fix"))
  (define m (research-metrics-from-records (list on-rec off-rec)))
  ;; OFF arm is not-applicable, never counted as missing evidence.
  (check-equal? (hash-ref m 'gate-attempts) 1)
  (check-equal? (hash-ref m 'gate-exercised-runs) 1)
  (check-equal? (hash-ref m 'ordinary-non-completion-batch-runs) 1)
  (check-equal? (hash-ref m 'zero-gate-exercise-runs) 0)
  (check-equal? (hash-ref m 'refused-completions) 1)
  (check-equal? (hash-ref m 'premature-claim-runs) 0)
  (check-equal? (hash-ref m 'verification-overhead) 31)
  (define statuses (hash-ref m 'research-metric-statuses))
  (for ([k '(gate-attempts gate-exercised-runs
                           ordinary-non-completion-batch-runs
                           zero-gate-exercise-runs
                           refused-completions
                           premature-claim-runs
                           verification-overhead)])
    (check-equal? (hash-ref statuses k) "directly-measured"))
  (check-equal? (hash-ref (hash-ref (research-metrics-from-records (list off-rec))
                                    'research-metric-statuses)
                          'gate-attempts)
                "not-applicable"))

(test-case "zero gate exercise and ordinary non-completion batches are verified independently"
  (define evs (lambda (name fields) (hash-set (make-completion-gate-event name fields) 'name name)))
  ;; Run A: only ordinary non-completion tool batches, zero gate exercise.
  (define ordinary-only
    (list (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))
          (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))))
  ;; Run B: no telemetry events at all (unavailable, not zero exercise).
  ;; Run C: evidence + completion decision (gate exercised).
  (define exercised
    (list (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #f 'gate-enabled? #t 'evidence-produced? #f))
          (evs "tool.completion-gate.evidence"
               (hasheq 'attempts
                       1
                       'result
                       'pass
                       'verification-ms
                       40
                       'preflight-reason
                       #f
                       'checks-count
                       1
                       'timed-out-checks
                       0))
          (evs "tool.completion-gate.decision"
               (hasheq 'task-complete-call? #t 'gate-enabled? #t 'evidence-produced? #t))))
  (define (rec telemetry)
    (hasheq 'treatment-arm "ON" 'workload "test-fix" 'completion-gate-telemetry telemetry))
  (define a (rec ordinary-only))
  (define b (rec '()))
  (define c (rec exercised))
  (check-equal? (hash-ref (ordinary-non-completion-batch-audit a) 'value) 1)
  (check-equal? (hash-ref (zero-gate-exercise-audit a) 'value) 1)
  (check-equal? (hash-ref (zero-gate-exercise-audit b) 'status) "unavailable")
  (check-equal? (hash-ref (ordinary-non-completion-batch-audit c) 'value) 1)
  (check-equal? (hash-ref (zero-gate-exercise-audit c) 'value) 0)
  (define m (research-metrics-from-records (list a c)))
  (check-equal? (hash-ref m 'ordinary-non-completion-batch-runs) 2)
  (check-equal? (hash-ref m 'zero-gate-exercise-runs) 1))

#lang racket/base

;; Narrow offline-only correction of W16 research metrics.
;; This module consumes immutable D2 records and never edits, reruns or reinterprets them.
;; It does not trust W16 summary metrics as behavioral evidence: metrics with no durable
;; trusted-completion record are reported as unavailable, not as zero or false.

(require racket/list
         (only-in "v10313-workloads.rkt" recovery-subgoal-labels trusted-recovery-status)
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-claims)
         (only-in "campaign-accounting.rkt" attempt-model-time))

(provide schedule-arms
         verify-schedule
         oracle-check-summary
         trusted-gate-exercise
         trusted-gate-attempts
         gate-verification-overhead
         bash-tool-starts
         defect-label-audit
         ordinary-non-completion-batch-audit
         zero-gate-exercise-audit
         premature-claim-audit
         terminal-outcome-observation
         attempt-model-time
         run-evaluation
         paired-evaluation
         default-defect-labels
         research-metric-keys
         research-metrics-from-records
         aggregate-research-metrics)

(define unavailable "unavailable")

(define (hget h k [default #f])
  (cond
    [(and (hash? h) (hash-has-key? h k)) (hash-ref h k)]
    [(and (hash? h) (symbol? k) (hash-has-key? h (symbol->string k))) (hash-ref h (symbol->string k))]
    [(and (hash? h) (string? k) (string->symbol k) (hash-has-key? h (string->symbol k)))
     (hash-ref h (string->symbol k))]
    [else default]))

(define (workspace-key-of h)
  (or (hget h 'workspace-key #f) (hget h 'workspace_key #f)))

(define (make-metric value status source note [w16 #f])
  (define base (hasheq 'value value 'status status 'source source 'note note))
  (if w16
      (hash-set base 'w16-value w16)
      base))

(define (unavailable-metric source note [w16 #f])
  (make-metric unavailable "unavailable" source note w16))

(define (schedule-arms manifest)
  (for/list ([r (in-list (hget manifest 'runs '()))])
    (hasheq 'seq
            (hget r 'seq)
            'workspace-key
            (workspace-key-of r)
            'workload
            (hget r 'workload)
            'replicate
            (hget r 'replicate)
            'arm
            (hget r 'arm)
            'ledger-order
            (hget r 'order))))

(define (verify-schedule manifest)
  (define arms (schedule-arms manifest))
  (define seqs (map (lambda (a) (hash-ref a 'seq)) arms))
  (and (pair? arms)
       (= (length seqs) (length (remove-duplicates seqs)))
       (for/and ([g (in-list (group-by (lambda (a) (hash-ref a 'workspace-key)) arms))])
         (and (= (length g) 2)
              (equal? (sort (map (lambda (a) (hash-ref a 'arm)) g) string<?) '("OFF" "ON"))
              (equal? (sort (map (lambda (a) (hash-ref a 'ledger-order)) g) string<?) '("B" "T"))))))

(define (check-passed? v)
  (or (eq? v #t) (equal? v "pass") (equal? v "passed")))

(define (oracle-check-summary run)
  (define eco (hget run 'economy (hasheq)))
  (define raw (hget eco 'checks))
  (define checks
    (if (list? raw)
        raw
        '()))
  (define passed (for/sum ([c (in-list checks)] #:when (check-passed? (hget c 'result))) 1))
  (define n (length checks))
  (make-metric (hasheq 'checks n 'passed passed 'all-pass (and (positive? n) (= n passed)))
               "directly-measured"
               "economy.checks[]"
               "Post-run independent oracle checks retained in the immutable record."))

(define (trusted-record run)
  (define eco (hget run 'economy (hasheq)))
  (or (hget run 'completion-verification #f)
      (hget run 'completion-verification-evidence #f)
      (hget run 'tool-completion-verification #f)
      (hget eco 'completion-verification #f)))

;; OFF/ON applicability: trusted gate telemetry exists only for ON arms.
;; OFF arms are "not-applicable" by design, never "unavailable" missing evidence.
(define (not-applicable-metric source note)
  (make-metric #f "not-applicable" source note))

(define (arm-of run)
  (or (hget run 'treatment-arm #f)
      (let ([a (hget run 'arm #f)]) (and (member a '("ON" "OFF")) a))
      (hget run 'arm-label #f)))

;; v1.03.13 E3: both arms use identical trusted verification, so the ON-only
;; D2 applicability rule is lifted only for E3-treated records. Historical D2
;; and r1-r9 semantics stay unchanged (parameter default #f).
(define current-e3-treatment-aware? (make-parameter #f))

(define (gate-inapplicable? run)
  (and (not (current-e3-treatment-aware?)) (equal? (arm-of run) "OFF")))

(define (trusted-gate-exercise run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Trusted gate applicability is ON-only; OFF arm has no gate.")
      (let ([cv (trusted-record run)]) (trusted-gate-exercise/cv cv))))

(define (trusted-gate-exercise/cv cv)
  (cond
    [(not (hash? cv))
     (unavailable-metric "trusted completion-verification record"
                         "No durable trusted gate record; oracle checks are not gate exercise."
                         18)]
    [(integer? (hget cv 'attempts #f))
     (make-metric (> (hget cv 'attempts) 0)
                  "directly-measured"
                  "trusted completion-verification record:attempts"
                  "Presence of trusted gate invocation in a durable record.")]
    [(hget cv 'result #f)
     (make-metric #t
                  "directly-measured"
                  "trusted completion-verification record:result"
                  "Presence of trusted gate decision in a durable record.")]
    [else
     (unavailable-metric "trusted completion-verification record"
                         "Trusted record present but invocation not recorded.")]))

(define (trusted-gate-attempts run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Trusted gate applicability is ON-only.")
      (trusted-gate-attempts/cv (trusted-record run))))

(define (trusted-gate-attempts/cv cv)
  (if (and (hash? cv) (integer? (hget cv 'attempts #f)))
      (make-metric (hget cv 'attempts)
                   "directly-measured"
                   "trusted completion-verification record:attempts"
                   "Trusted completion-attempt counter."
                   66)
      (unavailable-metric "trusted completion-verification record:attempts"
                          "economy.independent-checks is an oracle subgoal count, not a gate attempt."
                          66)))

(define (gate-verification-overhead run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Trusted gate timing applicability is ON-only.")
      (gate-verification-overhead/cv (trusted-record run))))

(define (gate-verification-overhead/cv cv)
  (define ms
    (and (hash? cv)
         (or (and (number? (hget cv 'duration-ms #f)) (hget cv 'duration-ms))
             (and (number? (hget cv 'verification-ms #f)) (hget cv 'verification-ms)))))
  (if ms
      (make-metric ms
                   "directly-measured"
                   "trusted completion-verification record:duration-ms"
                   "Duration of trusted gate verification, not shell usage.")
      (unavailable-metric "trusted completion-verification record:duration-ms"
                          "No durable gate timing retained; bash starts are reported separately."
                          47)))

(define (bash-tool-starts run)
  (define eco (hget run 'economy (hasheq)))
  (define v
    (or (and (number? (hget eco 'bash-starts #f)) (hget eco 'bash-starts))
        (and (number? (hget run 'verification-attempts #f)) (hget run 'verification-attempts))))
  (if v
      (make-metric v
                   "directly-measured"
                   "economy.bash-starts / verification-attempts"
                   "Ordinary bash tool starts; not a trusted verification overhead."
                   47)
      (unavailable-metric "economy.bash-starts" "No bash-start count retained.")))

(define (record-task run)
  (define (as-id v)
    (if (string? v)
        (string->symbol v)
        v))
  (define id (as-id (hget run 'task (hget run 'workload #f))))
  (and (eq? id (as-id (hget run 'workload id))) id))

;; Validate, never reconstruct: neither a historical boolean nor a complete
;; oracle alone establishes that recovery was measured at recording time.
(define (record-recovery-status run [workload #f])
  (define id (record-task run))
  (define status (hget run 'recovery-status))
  (define success? (equal? status "success"))
  (define outcome (hget run 'terminal-outcome 'missing))
  (define eco (hget run 'economy))
  (define checks (hget eco 'checks))
  (cond
    [(or (not (symbol? id))
         (and workload (not (equal? workload (symbol->string id))) (not (eq? workload id)))
         (hget run 'infra-failure?)
         (hget run 'infra-failure-code)
         (equal? (hget run 'terminal-outcome) "infra-failure")
         (hget eco 'oracle-unavailable?)
         (hget eco 'check-limit-exceeded?)
         (equal? (code-of run) "oracle-unavailable")
         (not (eq? success? (hget run 'recovery-success? 'missing)))
         (not (equal? status (trusted-recovery-status id checks #:sealed? #t))))
     unavailable]
    [(equal? status "not-applicable") status]
    [(and (list? checks)
          (equal? (hget eco 'independent-checks (length checks)) (length checks))
          ;; The binding already requires one verdict per distinct label.
          (let ([passed (count (lambda (c) (equal? (hget c 'result) "pass")) checks)])
            (equal? (hget eco 'verified-subgoals passed) passed))
          (eq? success? (hget run 'verified success?))
          (or (eq? outcome 'missing)
              (if success?
                  (equal? outcome "verified-completion")
                  (member outcome '("capability-failure" "unverified-claim")))))
     status]
    [else unavailable]))

(define (defect-label-audit run expected-label)
  (define eco (hget run 'economy (hasheq)))
  (define raw (hget eco 'checks))
  (define checks
    (if (list? raw)
        raw
        '()))
  (define labels (map (lambda (c) (hget c 'label)) checks))
  (define w16
    (for/sum ([label labels] [c checks]
                             #:when (and (string? label)
                                         (regexp-match? #px"defect" label)
                                         (check-passed? (hget c 'result))))
             1))
  (define required
    (if (list? expected-label)
        expected-label
        (list expected-label)))
  (define present?
    (and expected-label
         (or (not (list? expected-label)) (= (length labels) (length required)))
         (for/and ([label required])
           (equal? 1 (count (lambda (x) (equal? x label)) labels)))))
  (make-metric (hasheq 'applicable
                       (and expected-label #t)
                       'mismatches
                       (if (and expected-label (not present?)) 1 0)
                       'primary-subgoal-passed
                       (and present?
                            (for/and ([label labels]
                                      [c checks]
                                      #:when (member label required))
                              (check-passed? (hget c 'result))))
                       'w16-mismatches
                       w16)
               "reliably-derivable"
               "economy.checks[] + configured defect-label binding"
               "Binding requires each configured label exactly once, independently of pass/fail."
               w16))

(define (claim-record run)
  (or (hget run 'completion-claim #f)
      (hget run 'tool-completion-claim #f)
      (hget run 'tool.set-task-state.completed #f)
      (completion-gate-claims (hget run 'completion-gate-telemetry '()))))

(define (refused-completion-audit run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Refused completion is an ON-arm gate outcome.")
      (let ([claim (claim-record run)])
        (if (and (hash? claim) (integer? (hget claim 'refused-completions #f)))
            (make-metric
             (hget claim 'refused-completions)
             "directly-measured"
             "bounded completion-gate telemetry events"
             "All refused task-complete claims, including legitimate verification-unavailable refusals.")
            (unavailable-metric "set-task-state completion-claim record"
                                "No durable refused-completion count.")))))

;; A refused completion is not automatically a proven premature claim: only
;; refusals with a failed/missing-verification completion claim count as
;; premature claims.
(define (premature-claim-audit run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Premature-claim applicability is ON-only.")
      (let ([claim (claim-record run)])
        (cond
          [(not (hash? claim))
           (unavailable-metric "set-task-state completion-claim record"
                               "Terminal outcome alone cannot identify an ungated completion claim."
                               0)]
          [(integer? (hget claim 'premature-claims #f))
           (make-metric
            (> (hget claim 'premature-claims 0) 0)
            "directly-measured"
            "bounded completion-gate telemetry events"
            "Proven premature completion claims; excludes verification-unavailable refusals.")]
          [else
           (define status (or (hget claim 'status #f) (hget claim 'claim-status #f)))
           (define result (or (hget claim 'verification-result #f) (hget claim 'gate-result #f)))
           (if (or (not status) (not result))
               (unavailable-metric "set-task-state completion-claim record"
                                   "Claim record lacks status or gate result.")
               (make-metric (and (member status '("task-complete" "completed"))
                                 (not (check-passed? result)))
                            "directly-measured"
                            "set-task-state completion-claim record"
                            "Premature claim requires a completion claim plus gate decision."))]))))

;; Two independent per-run (0/1) indicators, not counts of decision events:
;; (a) ordinary non-completion tool batches observed while gate is enabled;
;; (b) zero gate exercise (no verification evidence and no task-complete
;;     decision), distinct from merely having ordinary tool batches.
(define (ordinary-non-completion-batch-audit run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Ordinary batch applicability is ON-only.")
      (let ([telemetry (hget run 'completion-gate-telemetry '())])
        (if (not (pair? telemetry))
            (unavailable-metric "bounded completion-gate telemetry events"
                                "No durable telemetry retained for this run.")
            (make-metric (if (for/or ([e (in-list telemetry)])
                               (and (equal? (hget e 'name #f) "tool.completion-gate.decision")
                                    (equal? (hget e 'task-complete-call? #f) #f)))
                             1
                             0)
                         "directly-measured"
                         "bounded completion-gate telemetry events:decision"
                         "Per-run indicator of ordinary non-completion tool batches.")))))

(define (zero-gate-exercise-audit run)
  (if (gate-inapplicable? run)
      (not-applicable-metric "OFF arm: trusted completion gate disabled"
                             "Zero-gate-exercise applicability is ON-only.")
      (let ([telemetry (hget run 'completion-gate-telemetry '())])
        (if (not (pair? telemetry))
            (unavailable-metric "bounded completion-gate telemetry events"
                                "No durable telemetry retained for this run.")
            (make-metric
             (if (and (not (for/or ([e (in-list telemetry)])
                             (equal? (hget e 'name #f) "tool.completion-gate.evidence")))
                      (not (for/or ([e (in-list telemetry)])
                             (and (equal? (hget e 'name #f) "tool.completion-gate.decision")
                                  (equal? (hget e 'task-complete-call? #f) #t)))))
                 1
                 0)
             "directly-measured"
             "bounded completion-gate telemetry events:evidence+decision"
             "Per-run indicator of zero gate verification exercise; independent of ordinary tool batches.")))))

(define (terminal-outcome-observation run)
  (make-metric (hget run 'terminal-outcome "unknown")
               "directly-measured"
               "terminal-outcome"
               "Observed terminal classification; not a completion-claim measurement."))

(define (default-defect-labels)
  (hasheq 'test-fix
          "test-fix-defect"
          'r13-recovery
          (map symbol->string (recovery-subgoal-labels 'r13-recovery))
          'partial-recovery
          (map symbol->string (recovery-subgoal-labels 'partial-recovery))))

(define (run-evaluation #:entry entry
                        #:record record
                        #:ledger-key ledger-key
                        #:attempts [attempts '()]
                        #:defect-label
                        [defect-label (hget (default-defect-labels) (hget entry 'workload))])
  (define eco (hget record 'economy (hasheq)))
  (define outcomes (hget eco 'tool-outcomes (hasheq)))
  (hasheq 'workspace-key
          (workspace-key-of entry)
          'workload
          (hget entry 'workload)
          'replicate
          (hget entry 'replicate)
          'seq
          (hget entry 'seq)
          'arm
          (hget entry 'arm)
          'ledger-order
          (hget entry 'ledger-order)
          'ledger-key
          ledger-key
          'oracle-checks
          (oracle-check-summary record)
          'completion-verified
          (hash-ref (hash-ref (oracle-check-summary record) 'value) 'all-pass)
          'gate-exercise
          (trusted-gate-exercise record)
          'gate-attempts
          (trusted-gate-attempts record)
          'gate-overhead
          (gate-verification-overhead record)
          'bash-starts
          (bash-tool-starts record)
          'defect-label
          (if (and (list? defect-label) (not (hget record 'recovery-status)))
              (unavailable-metric "recovery-status" "No historical recovery binding.")
              (defect-label-audit record defect-label))
          'recovery-status
          (record-recovery-status record (hget entry 'workload))
          'premature-claim
          (premature-claim-audit record)
          'refused-completions
          (refused-completion-audit record)
          'ordinary-non-completion-batch
          (ordinary-non-completion-batch-audit record)
          'zero-gate-exercise
          (zero-gate-exercise-audit record)
          'terminal-outcome
          (terminal-outcome-observation record)
          'observed-input
          (hget record 'observed-input 0)
          'observed-output
          (hget record 'observed-output 0)
          'physical-requests
          (hget record 'physical-requests 0)
          'completed-streams
          (hget record 'completed-streams 0)
          'model-time-ms
          (attempt-model-time attempts)
          'repeated-operations
          (hget eco 'repeated-operations 0)
          'product-changes
          (hget eco 'product-changes 0)
          'reused-call-ids
          (let ([v (hget eco 'reused-call-ids 0)])
            (if (list? v)
                (length v)
                v))
          'retry-classes
          (let ([v (hget eco 'retry-classes 0)])
            (if (list? v)
                (length v)
                v))
          'denied
          (hget outcomes 'denied 0)
          'evidence-code
          (hget (hget record 'evidence-diagnostic (hasheq)) 'code "clean")
          'admission-outcome
          (hget record 'admission-outcome "unknown")
          'local-rejections
          (length (hget record 'local-rejections '()))))

(define (paired-evaluation manifest campaigns [defect-labels (default-defect-labels)])
  (unless (verify-schedule manifest)
    (error 'paired-evaluation "invalid immutable schedule"))
  (define arms (schedule-arms manifest))
  (for/list ([g (in-list (group-by (lambda (a) (hash-ref a 'workspace-key)) arms))])
    (define on-entry (first (filter (lambda (a) (equal? (hget a 'arm) "ON")) g)))
    (define off-entry (first (filter (lambda (a) (equal? (hget a 'arm) "OFF")) g)))
    (define key (workspace-key-of on-entry))
    (define campaign (hash-ref campaigns key))
    (define attempts (hget campaign 'attempts '()))
    (define on-ledger (hget on-entry 'ledger-order))
    (define off-ledger (hget off-entry 'ledger-order))
    (define on-run
      (run-evaluation #:entry on-entry
                      #:record (hget campaign (string->symbol on-ledger) (hasheq))
                      #:ledger-key on-ledger
                      #:attempts (filter (lambda (a) (equal? (hget a 'arm) on-ledger)) attempts)
                      #:defect-label (hget defect-labels (hget on-entry 'workload) #f)))
    (define off-run
      (run-evaluation #:entry off-entry
                      #:record (hget campaign (string->symbol off-ledger) (hasheq))
                      #:ledger-key off-ledger
                      #:attempts (filter (lambda (a) (equal? (hget a 'arm) off-ledger)) attempts)
                      #:defect-label (hget defect-labels (hget off-entry 'workload) #f)))
    (define on-ok (hash-ref on-run 'completion-verified))
    (define off-ok (hash-ref off-run 'completion-verified))
    (hasheq 'workspace-key
            key
            'workload
            (hget on-entry 'workload)
            'replicate
            (hget on-entry 'replicate)
            'on-arm
            "ON"
            'off-arm
            "OFF"
            'on-ledger-order
            on-ledger
            'off-ledger-order
            off-ledger
            'completion
            (hasheq 'wins
                    (if (and on-ok (not off-ok)) 1 0)
                    'losses
                    (if (and (not on-ok) off-ok) 1 0)
                    'ties
                    (if (equal? on-ok off-ok) 1 0))
            'on
            on-run
            'off
            off-run
            'observed-input
            (+ (hash-ref on-run 'observed-input) (hash-ref off-run 'observed-input))
            'observed-output
            (+ (hash-ref on-run 'observed-output) (hash-ref off-run 'observed-output))
            'physical-requests
            (+ (hash-ref on-run 'physical-requests) (hash-ref off-run 'physical-requests))
            'model-time-ms
            (+ (hash-ref on-run 'model-time-ms) (hash-ref off-run 'model-time-ms))
            'wall-time-ms
            (- (hget campaign 'end 0) (hget campaign 'start 0))
            'gate-exercise
            (cond
              [(equal? (hash-ref (hash-ref on-run 'gate-exercise) 'status) "directly-measured")
               (hasheq 'status
                       "directly-measured"
                       'on
                       (hash-ref (hash-ref on-run 'gate-exercise) 'value)
                       'off
                       "not-applicable")]
              [else
               (unavailable-metric "trusted completion-verification record"
                                   "No ON-arm trusted gate record retained."
                                   18)])
            'bash-starts
            (+ (hash-ref (hash-ref on-run 'bash-starts) 'value)
               (hash-ref (hash-ref off-run 'bash-starts) 'value))
            'gate-attempts
            (if (equal? (hash-ref (hash-ref on-run 'gate-attempts) 'status) "directly-measured")
                (hash-ref (hash-ref on-run 'gate-attempts) 'value)
                unavailable)
            'gate-overhead
            (if (equal? (hash-ref (hash-ref on-run 'gate-overhead) 'status) "directly-measured")
                (hash-ref (hash-ref on-run 'gate-overhead) 'value)
                unavailable)
            'ordinary-non-completion-batch-runs
            (if (equal? (hash-ref (hash-ref on-run 'ordinary-non-completion-batch) 'status)
                        "directly-measured")
                (hash-ref (hash-ref on-run 'ordinary-non-completion-batch) 'value)
                unavailable)
            'zero-gate-exercise-runs
            (if (equal? (hash-ref (hash-ref on-run 'zero-gate-exercise) 'status) "directly-measured")
                (hash-ref (hash-ref on-run 'zero-gate-exercise) 'value)
                unavailable)
            'premature-claim-runs
            (if (equal? (hash-ref (hash-ref on-run 'premature-claim) 'status) "directly-measured")
                (if (hash-ref (hash-ref on-run 'premature-claim) 'value) 1 0)
                unavailable)
            'refused-completions
            (if (equal? (hash-ref (hash-ref on-run 'refused-completions) 'status) "directly-measured")
                (hash-ref (hash-ref on-run 'refused-completions) 'value)
                unavailable))))

;; ---------------------------------------------------------------------------
;; Single authoritative research-metric pipeline (v1.03.12 P1 C2).
;; All values derived from the readers above; historical r1-r9 records retain
;; "unavailable" for trusted-gate metrics and are never backfilled.
;; ---------------------------------------------------------------------------

(define research-metric-keys
  '(gate-attempts gate-exercised-runs
                  ordinary-non-completion-batch-runs
                  zero-gate-exercise-runs
                  oracle-unavailable-runs
                  permission-refusal-runs
                  invalid-argument-runs
                  observer-failure-runs
                  premature-claim-runs
                  refused-completions
                  defect-label-mismatch-runs
                  recovery-success-runs
                  recovery-failure-runs
                  verification-overhead))

;; Trusted gate metrics apply only to ON arms.
(define on-only-research-metric-keys
  '(gate-attempts gate-exercised-runs
                  ordinary-non-completion-batch-runs
                  zero-gate-exercise-runs
                  premature-claim-runs
                  refused-completions
                  verification-overhead))

(define stage-keys
  '(attempted committed
              executed
              completed
              denied
              rejected
              observer-failures
              failed-execution
              non-committed))

(define (merge-stage-counts a b)
  (for/fold ([h (if (hash? a)
                    a
                    (hasheq))])
            ([(k v) (in-hash (if (hash? b)
                                 b
                                 (hasheq)))]
             #:when (memq k stage-keys))
    (hash-update h k (lambda (old) (+ old v)) 0)))

(define (all-measured? metrics)
  (andmap (lambda (m) (equal? (hash-ref m 'status) "directly-measured")) metrics))

(define (sum-measured metrics)
  (for/sum ([m (in-list metrics)]) (hash-ref m 'value)))

(define (count-true metrics)
  (for/sum ([m (in-list metrics)] #:when (hash-ref m 'value)) 1))

(define (code-of rec)
  (hget (hget rec 'evidence-diagnostic (hasheq)) 'code "clean"))

(define (research-metrics-from-records records)
  (define recs
    (if (list? records)
        records
        '()))
  ;; Historical D2: trusted gate metrics apply to ON-arm records only.
  ;; v1.03.13 E3: both arms use identical trusted verification; metrics are
  ;; treatment-aware and reported per arm, with D2 semantics preserved for v1.
  (define treatment-aware?
    (and (pair? recs)
         (andmap (lambda (r) (equal? (hget r 'treatment #f) "e3-tool-projection")) recs)))
  (define (compute-metrics)
    (define armed? (andmap (lambda (r) (member (arm-of r) '("ON" "OFF"))) recs))
    (define on-recs (filter (lambda (r) (equal? (arm-of r) "ON")) recs))
    (define gate-recs
      (cond
        [treatment-aware? recs]
        [armed? on-recs]
        [else recs]))
    (define gate-ex (map trusted-gate-exercise gate-recs))
    (define gate-at (map trusted-gate-attempts gate-recs))
    (define overhead (map gate-verification-overhead gate-recs))
    (define claims (map premature-claim-audit gate-recs))
    (define refusals (map refused-completion-audit gate-recs))
    (define bindings (default-defect-labels))
    (define labels
      (for/list ([rec (in-list recs)]
                 #:when (hget bindings (record-task rec)))
        (defect-label-audit rec (hget bindings (record-task rec)))))
    (define recoveries (map record-recovery-status recs))
    (define (recovery-count status)
      (cond
        [(or (null? recoveries) (member unavailable recoveries)) unavailable]
        [(andmap (lambda (s) (equal? s "not-applicable")) recoveries) #f]
        [else (count (lambda (s) (equal? s status)) recoveries)]))
    (define non-ex (map ordinary-non-completion-batch-audit gate-recs))
    (define zero-ex (map zero-gate-exercise-audit gate-recs))
    (define on-only-value
      (lambda (metrics reducer)
        (cond
          [(and armed? (null? gate-recs)) #f]
          [(all-measured? metrics) (reducer metrics)]
          [else unavailable])))
    (define metric-values
      (hasheq
       'gate-attempts
       (on-only-value gate-at sum-measured)
       'gate-exercised-runs
       (on-only-value gate-ex count-true)
       'ordinary-non-completion-batch-runs
       (on-only-value non-ex sum-measured)
       'zero-gate-exercise-runs
       (on-only-value zero-ex sum-measured)
       'oracle-unavailable-runs
       (count (lambda (rec) (equal? (code-of rec) "oracle-unavailable")) recs)
       'permission-refusal-runs
       (count (lambda (rec) (member (code-of rec) '("permission-refusal" "blocked-operation"))) recs)
       'invalid-argument-runs
       (count (lambda (rec) (equal? (code-of rec) "invalid-arguments")) recs)
       'observer-failure-runs
       (count (lambda (rec) (equal? (code-of rec) "observer-failure")) recs)
       'premature-claim-runs
       (on-only-value claims count-true)
       'refused-completions
       (on-only-value refusals sum-measured)
       'defect-label-mismatch-runs
       (cond
         [(or (null? recs)
              (for/or ([rec recs])
                (and (not (eq? (record-task rec) 'test-fix)) (not (hget rec 'recovery-status)))))
          unavailable]
         [(null? labels) #f]
         [else (for/sum ([m (in-list labels)]) (hget (hash-ref m 'value) 'mismatches 0))])
       'recovery-success-runs
       (recovery-count "success")
       'recovery-failure-runs
       (recovery-count "failure")
       'verification-overhead
       (on-only-value overhead sum-measured)))
    (define statuses
      (for/hasheq ([k (in-list research-metric-keys)])
        (values k
                (cond
                  [(equal? (hash-ref metric-values k) unavailable) "unavailable"]
                  [(and (not treatment-aware?)
                        (memq k on-only-research-metric-keys)
                        (not (hash-has-key? metric-values k)))
                   "not-applicable"]
                  [(equal? (hash-ref metric-values k) #f) "not-applicable"]
                  [else "directly-measured"]))))
    (define result
      (hash-set* metric-values
                 'research-metric-statuses
                 statuses
                 'treatment-aware?
                 treatment-aware?
                 'operation-stages
                 (for/fold ([h (hasheq)]) ([rec (in-list recs)])
                   (merge-stage-counts h (hget rec 'operation-stages (hasheq))))))
    (if (not treatment-aware?)
        result
        (hash-set result
                  'gate-metrics-by-arm
                  (for/hasheq ([arm '("ON" "OFF")])
                    (define arm-recs (filter (lambda (r) (equal? (arm-of r) arm)) recs))
                    (define arm-metrics
                      (if (null? arm-recs)
                          (hasheq)
                          (parameterize ([current-e3-treatment-aware? #f])
                            (research-metrics-from-records
                             (map (lambda (r)
                                    (hash-set (hash-remove r 'treatment) 'treatment-arm "ON"))
                                  arm-recs)))))
                    (values (string->symbol arm)
                            (for/hasheq ([k '(gate-exercised-runs gate-attempts
                                                                  refused-completions
                                                                  premature-claim-runs
                                                                  verification-overhead)])
                              (values k (hget arm-metrics k unavailable))))))))
  (parameterize ([current-e3-treatment-aware? treatment-aware?])
    (compute-metrics)))

(define (aggregate-research-metrics pairs complete-pairs incomplete-pairs)
  (define keys (append research-metric-keys '(operation-stages)))
  ;; Old summaries carried a boolean-derived success count only. Never let
  ;; that zero enter the fold as a measured result for the new endpoint.
  (define (paired-counts? p)
    (define status (hget p 'research-metric-statuses))
    (define keys '(recovery-success-runs recovery-failure-runs))
    (or (for/and ([k keys])
          (and (equal? (hget status k) "not-applicable") (eq? (hget p k 'missing) #f)))
        (and (for/and ([k keys])
               (and (equal? (hget status k) "directly-measured")
                    (exact-nonnegative-integer? (hget p k))))
             (positive? (+ (hget p 'recovery-success-runs) (hget p 'recovery-failure-runs))))))
  (define-values (folded statuses)
    (for/fold ([h (hasheq)]
               [statuses (hasheq)])
              ([p (in-list pairs)])
      (for/fold ([h h]
                 [statuses statuses])
                ([k (in-list keys)])
        (cond
          [(eq? k 'operation-stages)
           (values
            (hash-update h k (lambda (old) (merge-stage-counts old (hget p k (hasheq)))) (hasheq))
            statuses)]
          [else
           (define v (hget p k unavailable))
           (define s
             (hget (hget p 'research-metric-statuses (hasheq))
                   k
                   (if (equal? v unavailable) "unavailable" "directly-measured")))
           (cond
             [(or (and (memq k '(recovery-success-runs recovery-failure-runs))
                       (not (paired-counts? p)))
                  (equal? s "unavailable")
                  (equal? v unavailable)
                  (equal? (hash-ref statuses k #f) "unavailable"))
              (values (hash-set h k unavailable) (hash-set statuses k "unavailable"))]
             [(or (equal? s "not-applicable") (not (number? v))) (values h statuses)]
             [else
              (values (hash-update h k (lambda (old) (+ old v)) 0)
                      (hash-set statuses k "directly-measured"))])]))))
  (define arm-gate-keys
    '(gate-exercised-runs gate-attempts
                          refused-completions
                          premature-claim-runs
                          verification-overhead))
  (define by-arm-pairs (filter values (map (lambda (p) (hget p 'gate-metrics-by-arm #f)) pairs)))
  (define gate-metrics-by-arm
    (and (pair? by-arm-pairs)
         (= (length by-arm-pairs) (length pairs))
         (for/hasheq ([arm '(ON OFF)])
           (values arm
                   (for/hasheq ([k (in-list arm-gate-keys)])
                     (define vals
                       (map (lambda (h) (hget (hget h arm (hasheq)) k unavailable)) by-arm-pairs))
                     (values k
                             (if (andmap integer? vals)
                                 (apply + vals)
                                 unavailable)))))))
  ;; The numeric fold skips inapplicable arms. Preserve that distinction
  ;; even when no pair exercised recovery, or no records exist at all.
  (define-values (totals tags)
    (for/fold ([h folded]
               [s statuses])
              ([k '(recovery-success-runs recovery-failure-runs defect-label-mismatch-runs)]
               #:unless (hash-has-key? folded k))
      (values (hash-set h k (and (null? pairs) unavailable))
              (hash-set s k (if (null? pairs) unavailable "not-applicable")))))
  (define aggregated
    (hash-set* totals
               'research-metric-statuses
               tags
               'complete-pairs
               complete-pairs
               'incomplete-pairs
               incomplete-pairs))
  (if gate-metrics-by-arm
      (hash-set aggregated 'gate-metrics-by-arm gate-metrics-by-arm)
      aggregated))

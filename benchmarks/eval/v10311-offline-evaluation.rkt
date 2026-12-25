#lang racket/base

;; Narrow offline-only correction of W16 research metrics.
;; This module consumes immutable D2 records and never edits, reruns or reinterprets them.
;; It does not trust W16 summary metrics as behavioral evidence: metrics with no durable
;; trusted-completion record are reported as unavailable, not as zero or false.

(require racket/list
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
  (define checks (hget eco 'checks '()))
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

(define (trusted-gate-exercise run)
  (define cv (trusted-record run))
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
  (define cv (trusted-record run))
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
  (define cv (trusted-record run))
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

(define (defect-label-audit run expected-label)
  (define eco (hget run 'economy (hasheq)))
  (define checks (hget eco 'checks '()))
  (define labels (map (lambda (c) (hget c 'label "")) checks))
  (define w16
    (for/sum ([c (in-list checks)] #:when (and (regexp-match? #px"defect" (hget c 'label ""))
                                               (check-passed? (hget c 'result))))
             1))
  (if (not expected-label)
      (make-metric
       (hasheq 'applicable #f 'mismatches 0 'primary-subgoal-passed #f 'w16-mismatches w16)
       "reliably-derivable"
       "economy.checks[] + workload defect-label binding"
       "No configured defect-label subgoal for this workload."
       w16)
      (let ([present? (member expected-label labels)])
        (make-metric
         (hasheq 'applicable
                 #t
                 'mismatches
                 (if present? 0 1)
                 'primary-subgoal-passed
                 (and present?
                      (check-passed?
                       (hget (first (filter (lambda (c) (equal? (hget c 'label "") expected-label))
                                            checks))
                             'result)))
                 'w16-mismatches
                 w16)
         "reliably-derivable"
         "economy.checks[] + configured defect-label binding"
         "Mismatch means the configured defect label is absent from oracle subgoals; a passing subgoal is not a mismatch."
         w16))))

(define (premature-claim-audit run)
  (define claim
    (or (hget run 'completion-claim #f)
        (hget run 'tool-completion-claim #f)
        (hget run 'tool.set-task-state.completed #f)
        (completion-gate-claims (hget run 'completion-gate-telemetry '()))))
  (cond
    [(not (hash? claim))
     (unavailable-metric "set-task-state completion-claim record"
                         "Terminal outcome alone cannot identify an ungated completion claim."
                         0)]
    [(integer? (hget claim 'premature-claims #f))
     (make-metric (> (hget claim 'premature-claims 0) 0)
                  "directly-measured"
                  "bounded completion-gate telemetry events"
                  "Direct count of refused task-complete claims in durable telemetry.")]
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
                      "Premature claim requires a completion claim plus gate decision."))]))

(define (terminal-outcome-observation run)
  (make-metric (hget run 'terminal-outcome "unknown")
               "directly-measured"
               "terminal-outcome"
               "Observed terminal classification; not a completion-claim measurement."))

(define (default-defect-labels)
  (hasheq 'test-fix "test-fix-defect"))

(define (run-evaluation #:entry entry
                        #:record record
                        #:ledger-key ledger-key
                        #:attempts [attempts '()]
                        #:defect-label [defect-label #f])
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
          (defect-label-audit record defect-label)
          'premature-claim
          (premature-claim-audit record)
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
    (hasheq
     'workspace-key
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
     (if (and (equal? (hash-ref (hash-ref on-run 'gate-exercise) 'status) "directly-measured")
              (equal? (hash-ref (hash-ref off-run 'gate-exercise) 'status) "directly-measured"))
         (hasheq 'status
                 "directly-measured"
                 'on
                 (hash-ref (hash-ref on-run 'gate-exercise) 'value)
                 'off
                 (hash-ref (hash-ref off-run 'gate-exercise) 'value))
         (unavailable-metric "trusted completion-verification record"
                             "No per-arm trusted gate record retained."
                             18))
     'bash-starts
     (+ (hash-ref (hash-ref on-run 'bash-starts) 'value)
        (hash-ref (hash-ref off-run 'bash-starts) 'value))
     'gate-attempts
     (if (and (equal? (hash-ref (hash-ref on-run 'gate-attempts) 'status) "directly-measured")
              (equal? (hash-ref (hash-ref off-run 'gate-attempts) 'status) "directly-measured"))
         (+ (hash-ref (hash-ref on-run 'gate-attempts) 'value)
            (hash-ref (hash-ref off-run 'gate-attempts) 'value))
         unavailable)
     'gate-overhead
     (if (and (equal? (hash-ref (hash-ref on-run 'gate-overhead) 'status) "directly-measured")
              (equal? (hash-ref (hash-ref off-run 'gate-overhead) 'status) "directly-measured"))
         (+ (hash-ref (hash-ref on-run 'gate-overhead) 'value)
            (hash-ref (hash-ref off-run 'gate-overhead) 'value))
         unavailable))))

;; ---------------------------------------------------------------------------
;; Single authoritative research-metric pipeline (v1.03.12 P1 C2).
;; All values derived from the readers above; historical r1-r9 records retain
;; "unavailable" for trusted-gate metrics and are never backfilled.
;; ---------------------------------------------------------------------------

(define research-metric-keys
  '(gate-attempts gate-exercised-runs
                  non-exercise-runs
                  oracle-unavailable-runs
                  permission-refusal-runs
                  invalid-argument-runs
                  observer-failure-runs
                  premature-claim-runs
                  defect-label-mismatch-runs
                  recovery-success-runs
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
  (for/fold ([h (if (hash? a) a (hasheq))])
            ([(k v) (in-hash (if (hash? b) b (hasheq)))]
             #:when (memq k stage-keys))
    (hash-update h k (lambda (old) (+ old v)) 0)))

(define (all-measured? metrics)
  (andmap (lambda (m)
            (equal? (hash-ref m 'status) "directly-measured"))
          metrics))

(define (sum-measured metrics)
  (for/sum ([m (in-list metrics)]) (hash-ref m 'value)))

(define (count-true metrics)
  (for/sum ([m (in-list metrics)] #:when (hash-ref m 'value)) 1))

(define (code-of rec)
  (hget (hget rec 'evidence-diagnostic (hasheq)) 'code "clean"))

(define (decision-non-exercise-count rec)
  (define telemetry (hget rec 'completion-gate-telemetry '()))
  (and (pair? telemetry)
       (for/sum ([e (in-list telemetry)]
                 #:when (and (equal? (hget e 'name #f)
                                     "tool.completion-gate.decision")
                             (equal? (hget e 'task-complete-call? #f) #f)))
         1)))

(define (research-metrics-from-records records)
  (define recs (if (list? records) records '()))
  (define gate-ex (map trusted-gate-exercise recs))
  (define gate-at (map trusted-gate-attempts recs))
  (define overhead (map gate-verification-overhead recs))
  (define claims (map premature-claim-audit recs))
  (define labels (for/list ([rec (in-list recs)])
                   (defect-label-audit rec
                                       (hget (default-defect-labels)
                                             (hget rec 'workload #f)
                                             #f))))
  (define non-ex (map decision-non-exercise-count recs))
  (define metric-values
    (hasheq 'gate-attempts
            (if (all-measured? gate-at) (sum-measured gate-at) unavailable)
            'gate-exercised-runs
            (if (all-measured? gate-ex) (count-true gate-ex) unavailable)
            'non-exercise-runs
            (if (andmap number? non-ex) (apply + non-ex) unavailable)
            'oracle-unavailable-runs
            (count (lambda (rec) (equal? (code-of rec) "oracle-unavailable")) recs)
            'permission-refusal-runs
            (count (lambda (rec)
                     (member (code-of rec) '("permission-refusal" "blocked-operation")))
                   recs)
            'invalid-argument-runs
            (count (lambda (rec) (equal? (code-of rec) "invalid-arguments")) recs)
            'observer-failure-runs
            (count (lambda (rec) (equal? (code-of rec) "observer-failure")) recs)
            'premature-claim-runs
            (if (all-measured? claims) (count-true claims) unavailable)
            'defect-label-mismatch-runs
            (for/sum ([m (in-list labels)])
              (hget (hash-ref m 'value) 'mismatches 0))
            'recovery-success-runs
            (count (lambda (rec) (hget rec 'recovery-success? #f)) recs)
            'verification-overhead
            (if (all-measured? overhead) (sum-measured overhead) unavailable)))
  (define statuses
    (for/hasheq ([k (in-list research-metric-keys)])
      (values k (if (equal? (hash-ref metric-values k) unavailable)
                    "unavailable"
                    "directly-measured"))))
  (hash-set* metric-values
             'research-metric-statuses
             statuses
             'operation-stages
             (for/fold ([h (hasheq)]) ([rec (in-list recs)])
               (merge-stage-counts h (hget rec 'operation-stages (hasheq))))))

(define (aggregate-research-metrics pairs complete-pairs incomplete-pairs)
  (define keys (append research-metric-keys '(operation-stages)))
  (define-values (folded statuses)
    (for/fold ([h (hasheq)]
               [statuses (hasheq)])
              ([p (in-list pairs)])
      (for/fold ([h h]
                 [statuses statuses])
                ([k (in-list keys)])
        (cond
          [(eq? k 'operation-stages)
           (values (hash-update h k
                                (lambda (old)
                                  (merge-stage-counts old (hget p k (hasheq))))
                                (hasheq))
                   statuses)]
          [else
           (define v (hget p k unavailable))
           (define s (hget (hget p 'research-metric-statuses (hasheq)) k
                           (if (equal? v unavailable) "unavailable" "directly-measured")))
           (cond
             [(or (equal? s "unavailable")
                  (equal? v unavailable)
                  (equal? (hash-ref statuses k #f) "unavailable"))
              (values (hash-set h k unavailable)
                      (hash-set statuses k "unavailable"))]
             [else
              (values (hash-update h k (lambda (old) (+ old v)) 0)
                      (hash-set statuses k "directly-measured"))])]))))
  (hash-set* folded
             'research-metric-statuses
             statuses
             'complete-pairs
             complete-pairs
             'incomplete-pairs
             incomplete-pairs))

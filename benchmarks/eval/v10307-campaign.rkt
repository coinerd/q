#lang racket/base

;; benchmarks/eval/v10307-campaign.rkt
;; v1.03.07 W2/W3 (#10314/#10315): paired, counterbalanced campaign planning
;; and offline preparation. No live provider, no producer override on a
;; dispatch path, no quota consumption. W3 remains Blocked.
;;
;; All accounting comes from campaign-accounting.rkt; this module only plans
;; runs and demonstrates recovery with the existing journal.

(require racket/file
         racket/list
         racket/path
         json
         (only-in "campaign-accounting.rkt"
                  initialize-campaign!
                  campaign-state
                  campaign-totals
                  call-with-campaign-arm)
         (only-in "controlled-campaign.rkt" call-with-offline-pair)
         (only-in "v10307-workloads.rkt" comparison-workloads)
         (only-in "../mission/runner.rkt" current-mission-config-extras))

(provide plan-totals
         campaign-plan
         stage-runs
         check-plan-caps!
         call-with-offline-comparison
         offline-recovery-demo)

;; Planning ceilings only. No cost is estimated or charged; subscription usage
;; is recorded as before/after counters at live dispatch time, never here.
(define plan-totals
  (hasheq 'runs
          24
          'tokens
          2400000
          'requests
          360
          'elapsed-ms
          10800000
          'stages
          (hasheq 'A 4 'B 4 'C 16)))

(define per-run-caps (hasheq 'tokens 100000 'requests 15 'wall-ms 60000))

(define comparison-ids (map (lambda (w) (hash-ref w 'comparison-id)) comparison-workloads))

;; Stage A is four C1-only interrupted-task runs in the owner-corrected
;; order B T T B: replicate 1 (AB) followed by replicate 2 (BA). RWC is
;; reserved for Stage B; no other comparison appears in Stage A.
(define (stage-for comparison-index replicate)
  (cond
    [(= comparison-index 0) 'A]
    [(and (= replicate 1) (member comparison-index '(1 2))) 'B]
    [else 'C]))

;; 6 comparisons x 2 arms x 2 replicates = 24 runs.
;; Replicate 1 is AB (B first, T second); replicate 2 is BA (T first, B
;; second). Each attempt gets an isolated workspace key.
(define campaign-plan
  (for*/list ([comparison (in-list comparison-workloads)]
              [replicate (in-list '(1 2))]
              [arm (in-list (if (= replicate 1)
                                '(B T)
                                '(T B)))])
    (define index
      (for/or ([id (in-list comparison-ids)]
               [i (in-naturals)]
               #:when (eq? id (hash-ref comparison 'comparison-id)))
        i))
    (hasheq 'stage
            (stage-for index replicate)
            'comparison-id
            (hash-ref comparison 'comparison-id)
            'capability-id
            (hash-ref comparison 'capability-id)
            'workload-id
            (hash-ref comparison 'workload-id)
            'flag-key
            (hash-ref comparison 'flag-key #f)
            'arm
            arm
            'replicate
            replicate
            'order
            (if (= replicate 1) 'AB 'BA)
            'thinking
            "low"
            'workspace-key
            (format "~a-~a-~a-~a"
                    (hash-ref comparison 'comparison-id)
                    (hash-ref comparison 'workload-id)
                    arm
                    replicate)
            'caps
            per-run-caps)))

(define (stage-runs stage)
  (unless (memq stage '(A B C))
    (error 'v10307-campaign "unknown stage ~a" stage))
  (filter (lambda (r) (eq? (hash-ref r 'stage) stage)) campaign-plan))

(define (plan-cap-fail message)
  (error 'v10307-campaign (format "plan-cap-exceeded: ~a" message)))

;; Fail-closed structural + cap validation of the frozen plan.
(define (check-plan-caps! [plan campaign-plan])
  (unless (= (length plan) (hash-ref plan-totals 'runs))
    (plan-cap-fail "run count"))
  (define tokens (* (length plan) (hash-ref per-run-caps 'tokens)))
  (define requests (* (length plan) (hash-ref per-run-caps 'requests)))
  (unless (and (= tokens (hash-ref plan-totals 'tokens))
               (= requests (hash-ref plan-totals 'requests)))
    (plan-cap-fail "token or request totals"))
  (for ([stage '(A B C)])
    (unless (= (length (stage-runs stage)) (hash-ref (hash-ref plan-totals 'stages) stage))
      (plan-cap-fail (format "stage ~a count" stage))))
  (define keys
    (for/list ([r (in-list plan)])
      (list (hash-ref r 'comparison-id) (hash-ref r 'arm) (hash-ref r 'replicate))))
  (unless (= (length keys) (length (remove-duplicates keys)))
    (plan-cap-fail "duplicate comparison/arm/replicate"))
  (for ([id (in-list comparison-ids)])
    (define rows (filter (lambda (r) (eq? (hash-ref r 'comparison-id) id)) plan))
    (unless (and (= 4 (length rows))
                 (member 'AB (map (lambda (r) (hash-ref r 'order)) rows))
                 (member 'BA (map (lambda (r) (hash-ref r 'order)) rows)))
      (plan-cap-fail (format "counterbalancing for ~a" id)))))

;; Offline paired comparison. The caller supplies a run callback that uses
;; the existing scripted-producer / loopback seam; this function never builds
;; a live producer. Both arms are sequenced by call-with-offline-pair, which
;; owns the journal and all accounting.
(define (call-with-offline-comparison root workload run-fn #:purpose [purpose 'task])
  (unless (and (hash? workload) (procedure? run-fn))
    (error 'v10307-campaign "workload must be a hash and run-fn a procedure"))
  (define journal (build-path root "campaign.json"))
  (unless (file-exists? journal)
    (make-directory* root)
    (initialize-campaign! root))
  (define flags (hash-ref workload 'flag-key #f))
  (define result
    (call-with-offline-pair
     root
     purpose
     (lambda (arm cfg make-producer)
       ;; Baseline arm B keeps every v1.03.07 flag off. Treatment arm T turns
       ;; on exactly the capability under test; no default is ever promoted.
       (define extras
         (hasheq 'task-ledger-enabled?
                 (and flags (eq? flags 'task-ledger-enabled?) (eq? arm 'T))
                 'context-selection-authority-enabled?
                 (and flags (eq? flags 'context-selection-authority-enabled?) (eq? arm 'T))
                 'compaction-entity-preservation-enabled?
                 (and flags (eq? flags 'compaction-entity-preservation-enabled?) (eq? arm 'T))
                 'memory-staleness-filter-enabled?
                 (and flags (eq? flags 'memory-staleness-filter-enabled?) (eq? arm 'T))
                 'contribution-acceptance-enabled?
                 #f))
       (parameterize ([current-mission-config-extras extras])
         (run-fn arm cfg make-producer)))))
  (define totals (campaign-totals (campaign-state root)))
  (hasheq 'evidence-class
          "deterministic-fixture"
          'comparison-id
          (hash-ref workload 'comparison-id)
          'workload-id
          (hash-ref workload 'workload-id)
          'paired?
          #t
          'counterbalanced?
          #t
          'arms
          (hash-ref result 'records)
          'unresolved
          (hash-ref totals 'unresolved)
          'provider-quota
          (hash-ref totals 'provider-quota)))

;; Offline demonstration of interruption, restart, accounting recovery and
;; partial-results preservation using the existing journal. A stranded arm is
;; visible and re-initialization is refused; no arm is silently replayed.
(define (offline-recovery-demo)
  (define root (make-temporary-file "q-v10307-recovery~a" 'directory))
  (define cust (make-custodian))
  (define interrupted? #f)
  (define restarted? #f)
  (define accounting-recovered? #f)
  (define partial-results-preserved? #f)
  (define (request dispatch)
    (dispatch 'smoke 10 5 (lambda () (values 'ok (hasheq 'inputTokens 10 'outputTokens 5)))))
  ;; Interrupt while a ticket is held, so the row stays reserved/unresolved.
  (define (pending dispatch)
    (dispatch 'smoke
              10
              5
              (lambda ()
                (sleep 30)
                (values 'ok (hasheq 'inputTokens 10 'outputTokens 5)))))
  (dynamic-wind void
                (lambda ()
                  (file-or-directory-permissions root #o700)
                  (initialize-campaign! root)
                  (parameterize ([current-custodian cust])
                    (call-with-campaign-arm root
                                            'B
                                            (lambda (dispatch)
                                              (request dispatch)
                                              (hasheq 'arm "B" 'partial #t)))
                    (define worker
                      (thread (lambda ()
                                (call-with-campaign-arm root
                                                        'T
                                                        (lambda (dispatch)
                                                          (pending dispatch)
                                                          (hasheq 'arm "T"))))))
                    (sleep 0.2)
                    (custodian-shutdown-all cust)
                    (set! interrupted? (thread-dead? worker))))
                (lambda () (custodian-shutdown-all cust)))
  ;; The journal is read in a fresh context: completed B work is intact and
  ;; the unresolved T claim is still accounted, not discarded.
  (define state (campaign-state root))
  (define totals (campaign-totals state))
  (set! partial-results-preserved?
        (and (equal? (hash-ref state 'phase) "T") (= 2 (length (hash-ref state 'attempts)))))
  (set! accounting-recovered? (= 1 (hash-ref totals 'unresolved)))
  (set! restarted?
        (and (hash? state)
             (with-handlers ([exn:fail? (lambda (_) #t)])
               (initialize-campaign! root)
               #f)))
  (delete-directory/files root)
  (hasheq 'evidence-class
          "deterministic-fixture"
          'interrupted?
          (and interrupted? #t)
          'restarted?
          (and restarted? #t)
          'accounting-recovered?
          (and accounting-recovered? #t)
          'partial-results-preserved?
          (and partial-results-preserved? #t)))

(module+ main
  (check-plan-caps!)
  (write-json (hasheq 'totals plan-totals 'plan-length (length campaign-plan))))

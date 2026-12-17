#lang racket/base

;; benchmarks/eval/v10307-workloads.rkt
;; v1.03.07 W2 (#10314): frozen six-workload / six-comparison matrix.
;;
;; Evidence class: deterministic-fixture. These definitions pin which
;; capability is isolated, which independent oracle judges completion, and
;; which feature-off baseline / negative control applies. No run is performed
;; here and no claim of benefit is encoded.

(require racket/list
         json
         (only-in "behavioral-oracle.rkt" behavioral-results)
         (only-in "activation-probe.rkt" resolve-capability))

(provide workload-definitions
         comparison-workloads
         workload-by-id
         comparison-by-id
         workload-oracle-pass?
         workload-exercise-evidence)

;; Six frozen workloads. Each pair uses the same seed, tools, caps and start
;; state; an independent oracle owns the verdict, never the model.
(define workload-definitions
  (list (hasheq 'workload-id
                'W-BF
                'label
                "short bug-fix with hidden behavioral literal"
                'oracle
                'bug-fix
                'comparisons
                '(C1)
                'exercise-site
                "tool-coordinator.rkt"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)
        (hasheq 'workload-id
                'W-FI
                'label
                "small feature with two valid implementation routes"
                'oracle
                'feature
                'comparisons
                '(C1 NTG)
                'exercise-site
                "execution-policy.rkt"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)
        (hasheq 'workload-id
                'W-RF
                'label
                "multi-file refactor preserving behavior across revisions"
                'oracle
                'refactor
                'comparisons
                '(RWC C3)
                'exercise-site
                "working-set.rkt"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)
        (hasheq 'workload-id
                'W-IR
                'label
                "interrupted implementation restarted in a fresh session"
                'oracle
                'refactor
                'comparisons
                '(C1 RWC C2 C4C2)
                'exercise-site
                "session-checkpoint.rkt"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)
        (hasheq 'workload-id
                'W-LC
                'label
                "long-context constraint honored after forced compaction"
                'oracle
                'diagnose
                'comparisons
                '(C2 C4C2 C3)
                'exercise-site
                "session-compaction.rkt/compactor"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)
        (hasheq 'workload-id
                'W-TS
                'label
                "read-only extraction over native read tools"
                'oracle
                'feature
                'comparisons
                '(NTG)
                'exercise-site
                "execution-policy.rkt"
                'negative-control?
                #t
                'feature-off-baseline?
                #t)))

;; One row per comparison kind (six). Each isolates exactly one capability;
;; C4 is only ever measured with C2 enabled. RWC and NTG have no activation
;; flag, so their baseline is the feature-off configuration and the treatment
;; is the workload structure, not a promoted default.
(define comparison-workloads
  (list (hasheq 'comparison-id
                'C1
                'capability-id
                'C1
                'workload-id
                'W-BF
                'flag-key
                'task-ledger-enabled?
                'oracle
                'bug-fix)
        (hasheq 'comparison-id
                'RWC
                'capability-id
                'revision-aware-continuity
                'workload-id
                'W-RF
                'flag-key
                #f
                'oracle
                'refactor)
        (hasheq 'comparison-id
                'C2
                'capability-id
                'C2
                'workload-id
                'W-LC
                'flag-key
                'context-selection-authority-enabled?
                'oracle
                'diagnose)
        (hasheq 'comparison-id
                'C4C2
                'capability-id
                'C4
                'workload-id
                'W-LC
                'flag-key
                'memory-staleness-filter-enabled?
                'oracle
                'diagnose
                'requires-capability
                'C2)
        (hasheq 'comparison-id
                'C3
                'capability-id
                'C3
                'workload-id
                'W-RF
                'flag-key
                'compaction-entity-preservation-enabled?
                'oracle
                'refactor)
        (hasheq 'comparison-id
                'NTG
                'capability-id
                'native-tools
                'workload-id
                'W-TS
                'flag-key
                #f
                'oracle
                'feature)))

(define (workload-by-id id)
  (for/or ([w (in-list workload-definitions)]
           #:when (eq? (hash-ref w 'workload-id) id))
    w))

(define (comparison-by-id id)
  (for/or ([w (in-list comparison-workloads)]
           #:when (eq? (hash-ref w 'comparison-id) id))
    w))

;; Independent behavioral verdict. The harness owns the examples and the
;; check; a model-declared completion never contributes to this result.
(define (workload-oracle-pass? workload-id dir)
  (define w
    (or (workload-by-id workload-id) (error 'v10307-workloads "unknown workload ~a" workload-id)))
  (define rows (behavioral-results (hash-ref w 'oracle) dir))
  (and (pair? rows)
       (for/and ([row (in-list rows)])
         (eq? (hash-ref row 'result) 'pass))))

;; Positive exercise evidence is required before a comparison can count.
;; Flag-gated capabilities must resolve through the production seam; flag-less
;; capabilities must show the fixture observed their exercise site.
(define (workload-exercise-evidence workload config fixture-result)
  (unless (and (hash? workload) (hash? fixture-result))
    (error 'v10307-workloads "workload and fixture result must be hashes"))
  (define key (hash-ref workload 'flag-key #f))
  (define capability (hash-ref workload 'capability-id))
  ;; resolve-capability takes the capability id and looks up its production
  ;; flag key through the real v103-session-flag seam.
  (define resolved?
    (if key
        (eq? (resolve-capability config capability) #t)
        #f))
  (define exercised?
    (hash-ref fixture-result
              'exercise-observed?
              (lambda () (error 'v10307-workloads "fixture result lacks exercise-observed?"))))
  (unless (boolean? exercised?)
    (error 'v10307-workloads "exercise-observed? must be boolean"))
  (define positive?
    (if key
        (and resolved? exercised?)
        exercised?))
  (hasheq 'evidence-class
          'deterministic-fixture
          'capability
          capability
          'flag-key
          (and key (symbol->string key))
          'resolved?
          resolved?
          'exercised?
          (and exercised? #t)
          'positive-evidence?
          (and positive? #t)
          'requires-capability
          (hash-ref workload 'requires-capability #f)))

(module+ main
  (write-json (for/list ([w (in-list comparison-workloads)])
                (hasheq 'comparison
                        (symbol->string (hash-ref w 'comparison-id))
                        'workload
                        (symbol->string (hash-ref w 'workload-id))
                        'capability
                        (symbol->string (hash-ref w 'capability-id))))))

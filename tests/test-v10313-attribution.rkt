#lang racket

;; @covers benchmarks/eval/v10313-e3-attribution.rkt
;; @covers benchmarks/eval/v10311-offline-evaluation.rkt
;; @covers benchmarks/eval/v10311-driver.rkt
;; @speed fast
;; @suite default
;; @boundary unit

(require json
         racket/list
         racket/set
         racket/runtime-path
         rackunit
         (only-in "../benchmarks/eval/v10313-e3-attribution.rkt"
                  v10313-e3-attribution
                  e3-admission-effect
                  expected-advertised-names
                  pre-registered-evaluation-rules)
         (only-in "../benchmarks/eval/v10311-offline-evaluation.rkt" research-metrics-from-records)
         (only-in "../benchmarks/eval/v10311-driver.rkt" validate-v10313-manifest!))

(define-runtime-path fixture-dir "fixtures/v10313-campaign")
(define manifest (call-with-input-file (build-path fixture-dir "MANIFEST.json") read-json))

(define (arm-rec arm first observed requests mean per-pair)
  (hasheq 'treatment-arm
          arm
          'first-request-input
          first
          'observed-input
          observed
          'observed-output
          200
          'physical-requests
          requests
          'mean-input-per-request
          mean
          'verified
          #t
          'workspace-key
          per-pair))

(define (complete-pair key workload rep off on)
  (hasheq 'status
          "complete"
          'workspace-key
          key
          'runs
          (list (hasheq 'workload workload 'replicate rep 'arm "ON")
                (hasheq 'workload workload 'replicate rep 'arm "OFF"))
          'e3-evidence
          (hasheq 'records (list off on))))

(define synthetic-pairs
  (list (complete-pair "P1"
                       "r13-multi-file"
                       1
                       (arm-rec "OFF" 1000 10000 10 1000 "P1")
                       (arm-rec "ON" 700 7000 7 1000 "P1"))
        (complete-pair "P2"
                       "r13-debug"
                       1
                       (arm-rec "OFF" 2000 20000 10 2000 "P2")
                       (arm-rec "ON" 1200 12000 10 1200 "P2"))
        (hasheq 'status
                "incomplete"
                'workspace-key
                "P3"
                'failure-stage
                "provider-network"
                'diagnostic-class
                "provider-network")))

(test-case "campaign-wide attribution computes genuine means, retains per-pair results and separates incomplete pairs"
  (define a (v10313-e3-attribution synthetic-pairs '() #:evidence-class 'controlled-real-model))
  (define primary (hash-ref a 'primary-endpoint))
  (define usage (hash-ref a 'realised-provider-usage))
  (check-equal? (hash-ref a 'status) "directly-measured")
  (check-equal? (hash-ref primary 'off-first-request-input) 3000)
  (check-equal? (hash-ref primary 'on-first-request-input) 1900)
  (check-equal? (hash-ref primary 'mean-first-request-input-off) 1500)
  (check-equal? (hash-ref primary 'mean-first-request-input-on) 950)
  (check-equal? (hash-ref primary 'complete-pairs) 2)
  (check-equal? (hash-ref usage 'off-input) 30000)
  (check-equal? (hash-ref usage 'on-input) 19000)
  (check-equal? (hash-ref usage 'off-requests) 20)
  (check-equal? (hash-ref usage 'on-requests) 17)
  ;; Genuine weighted mean input/request, never the sum of per-run means.
  (check-equal? (hash-ref usage 'off-mean-input-per-request) 1500)
  (check-equal? (hash-ref usage 'on-mean-input-per-request) 1118)
  (check-equal? (hash-ref usage 'target-input-25pct-met) #t)
  (check-equal? (hash-ref usage 'target-requests-15pct-met) #t)
  (check-equal? (length (hash-ref a 'per-pair)) 2)
  (check-equal? (map (lambda (p) (hash-ref p 'workspace-key)) (hash-ref a 'per-pair)) '("P1" "P2"))
  (check-equal? (hash-ref a 'incomplete-pairs) 1)
  (check-equal? (hash-ref (first (hash-ref a 'incomplete)) 'failure-stage) "provider-network")
  (check-true (hash-has-key? pre-registered-evaluation-rules 'no-zero-substitution)))

(test-case "missing observations are never substituted with zero"
  (define with-missing
    (list (complete-pair "P1"
                         "r13-multi-file"
                         1
                         (arm-rec "OFF" 1000 10000 10 1000 "P1")
                         (arm-rec "ON" 700 7000 7 1000 "P1"))
          (complete-pair "P2"
                         "r13-debug"
                         1
                         (arm-rec "OFF" 2000 20000 10 2000 "P2")
                         (hash-remove (arm-rec "ON" 1200 12000 10 1200 "P2") 'first-request-input))))
  (define a (v10313-e3-attribution with-missing '() #:evidence-class 'controlled-real-model))
  (check-equal? (hash-ref (hash-ref a 'primary-endpoint) 'off-first-request-input) 1000)
  (check-equal? (hash-ref (hash-ref a 'primary-endpoint) 'on-first-request-input) 700)
  (check-equal? (hash-ref a 'incomplete-pairs) 1)
  (check-equal? (hash-ref (first (hash-ref a 'incomplete)) 'reason) "missing-observation")
  (check-equal? (hash-ref (hash-ref a 'realised-provider-usage) 'on-input) 7000))

(test-case "schema exposure aggregates every request and verifies receiving identities including W-TF"
  (define mf-all (expected-advertised-names "r13-multi-file" "OFF"))
  (define mf-on (expected-advertised-names "r13-multi-file" "ON"))
  (define tf-all (expected-advertised-names "r13-tool-families" "OFF"))
  (define tf-on (expected-advertised-names "r13-tool-families" "ON"))
  (define mf-removed (set->list (set-subtract (list->set mf-all) (list->set mf-on))))
  (define tf-removed (set->list (set-subtract (list->set tf-all) (list->set tf-on))))
  (define surface
    (list (hasheq 'before
                  36
                  'after
                  7
                  'before-bytes
                  26819
                  'after-bytes
                  7094
                  'before-names
                  mf-all
                  'after-names
                  mf-on
                  'removed-names
                  (sort mf-removed string<?)
                  'arm
                  "B"
                  'treatment-arm
                  "ON"
                  'workload
                  "r13-multi-file")
          (hasheq 'before
                  36
                  'after
                  36
                  'before-bytes
                  26819
                  'after-bytes
                  26819
                  'before-names
                  mf-all
                  'after-names
                  mf-all
                  'removed-names
                  '()
                  'arm
                  "T"
                  'treatment-arm
                  "OFF"
                  'workload
                  "r13-multi-file")
          (hasheq 'before
                  36
                  'after
                  12
                  'before-bytes
                  26819
                  'after-bytes
                  9100
                  'before-names
                  tf-all
                  'after-names
                  tf-on
                  'removed-names
                  (sort tf-removed string<?)
                  'arm
                  "B"
                  'treatment-arm
                  "ON"
                  'workload
                  "r13-tool-families")))
  (define effect (e3-admission-effect surface))
  (check-equal? (hash-ref effect 'requests) 3)
  (check-true (positive? (hash-ref effect 'total-saved-tools-bytes)))
  (define a (v10313-e3-attribution synthetic-pairs surface #:evidence-class 'deterministic-fixture))
  (define exposure (hash-ref a 'schema-exposure))
  (check-equal? (hash-ref exposure 'requests) 3)
  (check-equal? (hash-ref exposure 'on-requests) 2)
  (check-equal? (hash-ref exposure 'off-requests) 1)
  (check-equal? (hash-ref (hash-ref exposure 'requests-by-workload) 'r13-tool-families) 1)
  (check-equal? (hash-ref (hash-ref exposure 'requests-by-workload) 'r13-multi-file) 2)
  (define ids (hash-ref exposure 'receiving-endpoint-identities))
  (check-equal? (hash-ref ids 'verified-requests) 3)
  (check-equal? (hash-ref ids 'mismatches) 0)
  (check-equal? (hash-ref a 'status) "offline-fixture")
  (check-equal? (hash-ref (hash-ref a 'isolated-schema-savings) 'status) "offline-fixture"))

(test-case "gate metrics are treatment-aware for E3 and preserve historical D2 ON-only semantics"
  (define gate-record (hasheq 'attempts 1 'duration-ms 40))
  (define e3-records
    (list (hasheq 'treatment
                  "e3-tool-projection"
                  'treatment-arm
                  "ON"
                  'completion-verification
                  gate-record
                  'verified
                  #t)
          (hasheq 'treatment
                  "e3-tool-projection"
                  'treatment-arm
                  "OFF"
                  'completion-verification
                  gate-record
                  'verified
                  #t)))
  (define d2-records
    (list (hasheq 'treatment-arm "ON" 'completion-verification gate-record 'verified #t)
          (hasheq 'treatment-arm "OFF" 'completion-verification #f 'verified #t)))
  (define e3-metrics (research-metrics-from-records e3-records))
  (define d2-metrics (research-metrics-from-records d2-records))
  (check-equal? (hash-ref e3-metrics 'treatment-aware?) #t)
  (check-equal? (hash-ref e3-metrics 'gate-exercised-runs) 2)
  (check-equal? (hash-ref e3-metrics 'gate-attempts) 2)
  (check-equal? (hash-ref e3-metrics 'verification-overhead) 80)
  (check-equal? (hash-ref (hash-ref (hash-ref e3-metrics 'gate-metrics-by-arm) 'ON)
                          'gate-exercised-runs)
                1)
  (check-equal? (hash-ref (hash-ref (hash-ref e3-metrics 'gate-metrics-by-arm) 'OFF)
                          'gate-exercised-runs)
                1)
  (check-equal? (hash-ref d2-metrics 'treatment-aware?) #f)
  (check-equal? (hash-ref d2-metrics 'gate-exercised-runs) 1)
  (check-equal? (hash-ref (hash-ref d2-metrics 'research-metric-statuses) 'gate-exercised-runs)
                "directly-measured"))

(test-case "schedule validation enforces pairing, unique seq/order and within-workload counterbalancing"
  (define (mutate fn)
    (hash-set manifest 'runs (fn (hash-ref manifest 'runs))))
  (define (swap-first-two-arms runs)
    (define r1 (first runs))
    (define r2 (second runs))
    (list* (hash-set r1 'arm (hash-ref r2 'arm)) (hash-set r2 'arm (hash-ref r1 'arm)) (cddr runs)))
  ;; Valid baseline.
  (check-true (hash? (validate-v10313-manifest! manifest)))
  ;; Duplicate seq.
  (check-exn exn:fail?
             (lambda ()
               (validate-v10313-manifest!
                (mutate (lambda (runs)
                          (list* (hash-set (first runs) 'seq (hash-ref (second runs) 'seq))
                                 (cdr runs)))))))
  ;; Duplicate ledger order within a pair.
  (check-exn exn:fail?
             (lambda ()
               (validate-v10313-manifest!
                (mutate (lambda (runs) (list* (hash-set (second runs) 'order "B") (cddr runs)))))))
  ;; Mismatched workload within a pair.
  (check-exn exn:fail?
             (lambda ()
               (validate-v10313-manifest!
                (mutate (lambda (runs)
                          (list* (hash-set (second runs) 'workload "r13-debug") (cddr runs)))))))
  ;; Mismatched replicate within a pair.
  (check-exn exn:fail?
             (lambda ()
               (validate-v10313-manifest!
                (mutate (lambda (runs) (list* (hash-set (second runs) 'replicate 2) (cddr runs)))))))
  ;; Within-workload counterbalance violation while global counterbalance stays 4/4.
  (check-exn
   exn:fail?
   (lambda ()
     (validate-v10313-manifest!
      (mutate
       (lambda (runs)
         (define mutated (swap-first-two-arms runs))
         (define other-pair (filter (lambda (r) (equal? (hash-ref r 'workload) "r13-debug")) runs))
         (define o1 (first other-pair))
         (define o2 (second other-pair))
         (map (lambda (r)
                (cond
                  [(equal? (hash-ref r 'seq) (hash-ref o1 'seq)) (hash-set r 'arm (hash-ref o2 'arm))]
                  [(equal? (hash-ref r 'seq) (hash-ref o2 'seq)) (hash-set r 'arm (hash-ref o1 'arm))]
                  [else r]))
              mutated)))))))

#lang racket

;; @covers benchmarks/eval/controlled-campaign.rkt
;; @covers benchmarks/eval/v10311-driver.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require rackunit
         racket/file
         json
         (only-in "helpers/v10311-loopback.rkt" call-with-v10311-loopback)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  initialize-campaign!
                  campaign-state
                  campaign-admission-rejections
                  campaign-totals
                  current-campaign-limits
                  current-campaign-admission-log
                  current-live-authorization)
         (only-in "../benchmarks/eval/controlled-campaign.rkt" call-with-offline-pair)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  make-controlled-config
                  make-controlled-identity
                  make-controlled-ceilings
                  run-controlled-coding-task
                  current-monetary-accounting?)
         (only-in "../benchmarks/eval/coding.rkt" behavioral-coding-task))

(define repo (simplify-path (build-path (current-directory) "..")))

(define r7-usage
  '((6392 30) (6568 27)
              (6685 47)
              (6768 130)
              (7103 95)
              (7238 48)
              (7388 31)
              (7432 56)
              (7528 52)
              (7600 50)
              (8000 70)
              (8100 75)))

(define (limits #:per-run-tokens [per-run 40000])
  (hasheq 'per-run-tokens
          per-run
          'input-tokens
          per-run
          'output-tokens
          per-run
          'provider-quota
          15
          'total-tokens
          1800000
          'total-requests
          270
          'cumulative-model-time-ms
          1080000
          'total-elapsed-ms
          10800000
          'prior-tokens
          0
          'prior-requests
          0
          'prior-model-time-ms
          0
          'elapsed-start-ms
          #f
          'arm-time-ms
          600000
          'campaign-time-ms
          1200000))

(define cfg
  (make-controlled-config
   #:authorized? #t
   #:evidence-class 'deterministic-fixture
   #:identity (make-controlled-identity #:requested-provider "glm-5.3-flash"
                                        #:effective-provider "glm-5.3-flash"
                                        #:requested-model "glm-5.3-flash"
                                        #:effective-model "glm-5.3-flash"
                                        #:requested-reasoning "thinking=enabled;reasoning_effort=low"
                                        #:effective-reasoning "thinking=enabled;reasoning_effort=low")
   #:ceilings (make-controlled-ceilings #:input-tokens 100000
                                        #:output-tokens 100000
                                        #:provider-quota 15
                                        #:spend-usd #f
                                        #:retries 0
                                        #:wall-ms 60000)
   #:tool-set '("read" "edit" "write" "bash" "set-task-state")))

(define (fresh-root)
  (define root
    (build-path (find-system-path 'temp-dir) (format "q-arm-local-admission-~a" (random 1000000000))))
  (make-directory* root)
  (file-or-directory-permissions root #o700)
  (initialize-campaign! root)
  root)

;; Bind a deliberately shared ambient admission-log box around the pair.
;; Arm-local accounting must ignore it so an earlier arm's rejection never
;; contaminates the second arm's reconciliation.
(define (run-pair root #:reject-order [reject-order '(B)] #:usage-sequence [usage r7-usage])
  (define ambient (box '()))
  (call-with-v10311-loopback
   (lambda (endpoint)
     (parameterize ([current-live-authorization #f]
                    [current-campaign-admission-log ambient]
                    [current-monetary-accounting? #f])
       (call-with-offline-pair
        root
        'task
        (lambda (_arm run-cfg make-producer)
          (define rec
            (run-controlled-coding-task (behavioral-coding-task 'interface-change)
                                        0
                                        run-cfg
                                        (make-producer void)
                                        #:repo-dir repo))
          (define t (campaign-totals (campaign-state root) (if (eq? _arm 'B) "B" "T")))
          (hasheq 'task
                  "interface-change"
                  'verified
                  (hash-ref rec 'verified-completion? #f)
                  'economy
                  (hash-ref rec 'economy (hasheq))
                  'infra-failure?
                  (and (hash-ref rec 'infra-failure? #f) #t)
                  'completed-streams
                  (hash-ref t 'completed-streams 0)
                  'observed-input
                  (hash-ref t 'observed-input 0)
                  'observed-output
                  (hash-ref t 'observed-output 0)
                  'physical-requests
                  (hash-ref t 'physical-requests 0)
                  'settled-failures
                  (hash-ref t 'settled-failures 0)
                  'unsettled
                  (hash-ref t 'unsettled 0)))
        #:endpoint endpoint
        #:arms '(B T)
        #:settings #f
        #:evidence-class 'deterministic-fixture
        #:config cfg
        #:arm-parameterize
        (lambda (arm thunk)
          (parameterize ([current-campaign-limits (limits #:per-run-tokens
                                                          (cond
                                                            [(memq arm reject-order) 40000]
                                                            [(eq? arm 'B) 100000]
                                                            [else 100000]))])
            (thunk))))))
   #:usage-sequence usage))

(define (arm-record root arm)
  (hash-ref (campaign-state root) (if (eq? arm 'B) 'B 'T) #f))

(test-case "OFF-first rejection does not contaminate subsequent successful ON execution"
  (define root (fresh-root))
  (run-pair root #:reject-order '(B))
  (define b (arm-record root 'B))
  (define t (arm-record root 'T))
  (check-true (hash? b))
  (check-true (hash? t))
  (check-equal? (hash-ref b 'admission-outcome) "budget-exhaustion")
  (check-true (pair? (hash-ref b 'local-rejections)))
  (check-equal? (hash-ref t 'admission-outcome) "complete")
  (check-equal? (hash-ref t 'local-rejections) '())
  (check-equal? (length (hash-ref t 'assemblies)) (hash-ref t 'physical-sends))
  (delete-directory/files root))

(test-case "ON-first rejection does not contaminate subsequent successful OFF execution"
  (define root (fresh-root))
  (run-pair root
            #:reject-order '(T)
            #:usage-sequence '((1000 20) (1000 20)
                                         (1000 20)
                                         (1000 20)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)
                                         (8000 70)))
  (define b (arm-record root 'B))
  (define t (arm-record root 'T))
  (check-true (hash? b))
  (check-true (hash? t))
  (check-equal? (hash-ref b 'admission-outcome) "complete")
  (check-equal? (hash-ref b 'local-rejections) '())
  (check-equal? (length (hash-ref b 'assemblies)) (hash-ref b 'physical-sends))
  (check-equal? (hash-ref t 'admission-outcome) "budget-exhaustion")
  (check-true (pair? (hash-ref t 'local-rejections)))
  (delete-directory/files root))

(test-case "independent double rejection records per-arm rows without sharing"
  (define root (fresh-root))
  (run-pair root #:reject-order '(B T))
  (define b (arm-record root 'B))
  (define t (arm-record root 'T))
  (check-equal? (hash-ref b 'admission-outcome) "budget-exhaustion")
  (check-equal? (hash-ref t 'admission-outcome) "budget-exhaustion")
  (check-equal? (length (hash-ref b 'local-rejections)) 1)
  (check-equal? (length (hash-ref t 'local-rejections)) 1)
  (check-equal? (length (campaign-admission-rejections (campaign-state root))) 2)
  (delete-directory/files root))

(test-case "missing arm evidence is not fabricated as a rejection"
  (define root (fresh-root))
  (check-false (arm-record root 'T))
  (check-equal? (campaign-admission-rejections (campaign-state root)) '())
  (delete-directory/files root))

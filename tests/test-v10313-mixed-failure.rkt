#lang racket

;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/controlled-campaign.rkt
;; @speed fast
;; @suite default
;; @boundary integration
;; @timeout 600

;; Mixed-failure attribution across paired arms: an admission rejection in one
;; arm must never mask an independent protocol, accounting, evidence or
;; infrastructure failure in the other arm. Failing-first regressions on the
;; shared-pair classifier and on arm-local durable rejection attribution.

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
         (only-in "../benchmarks/eval/coding.rkt" behavioral-coding-task)
         (only-in "../benchmarks/eval/v10311-driver.rkt" classify-mixed-arm-failure))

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
    (build-path (find-system-path 'temp-dir) (format "q-mixed-failure-~a" (random 1000000000))))
  (make-directory* root)
  (file-or-directory-permissions root #o700)
  (initialize-campaign! root)
  root)

;; Real signed campaign state where the first ledger arm B exhausted its
;; admission bound and the second arm T completed with zero rejections.
(define (run-pair-with-b-rejection root)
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
                                                          (if (eq? arm 'B) 40000 100000))])
            (thunk))))))
   #:usage-sequence r7-usage))

(test-case "arm B admission rejection is durable and arm T has no rejection"
  (define root (fresh-root))
  (run-pair-with-b-rejection root)
  (define state (campaign-state root))
  (define rejections (campaign-admission-rejections state))
  (check-equal? (length rejections) 1)
  (check-equal? (hash-ref (first rejections) 'arm) "B")
  (check-equal? (hash-ref (hash-ref state 'B) 'admission-outcome) "budget-exhaustion")
  (check-equal? (hash-ref (hash-ref state 'T) 'admission-outcome) "complete")
  (delete-directory/files root))

(test-case "independent protocol, accounting, evidence and infrastructure failures in arm T are never masked by arm B rejection"
  (define root (fresh-root))
  (run-pair-with-b-rejection root)
  (for ([kind '(protocol accounting evidence infrastructure)])
    (define outcome (classify-mixed-arm-failure root "T" kind "adapter reconciliation failed"))
    (check-equal? (hash-ref outcome 'classification) kind)
    (check-false (hash-ref outcome 'budget-exhaustion?)))
  (delete-directory/files root))

(test-case "arm B own rejection still classifies only its generic fixture completion error as budget exhaustion"
  (define root (fresh-root))
  (run-pair-with-b-rejection root)
  (check-equal? (hash-ref (classify-mixed-arm-failure root "B" 'fixture "assembly coverage")
                          'classification)
                'budget-exhaustion)
  (check-equal? (hash-ref (classify-mixed-arm-failure root "B" 'fixture "incomplete evidence")
                          'classification)
                'budget-exhaustion)
  (check-false (eq? (hash-ref (classify-mixed-arm-failure root "B" 'fixture "some unrelated error")
                              'classification)
                    'budget-exhaustion))
  (delete-directory/files root))

(test-case "even in the rejecting arm an independent infrastructure failure is not masked"
  (define root (fresh-root))
  (run-pair-with-b-rejection root)
  (define outcome
    (classify-mixed-arm-failure root
                                "B"
                                'infrastructure
                                "infrastructure failure"
                                #:independent-failure? #t))
  (check-equal? (hash-ref outcome 'classification) 'infrastructure)
  (check-false (hash-ref outcome 'budget-exhaustion?))
  (define physical
    (classify-mixed-arm-failure root
                                "B"
                                'infrastructure
                                "infrastructure failure"
                                #:settled-failures 1))
  (check-equal? (hash-ref physical 'classification) 'infrastructure)
  (check-false (hash-ref physical 'budget-exhaustion?))
  (delete-directory/files root))

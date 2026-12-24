#lang racket/base

;; v1.03.11 W16: deterministic, bounded classification of controlled-campaign
;; acceptance predicates. No raw arguments, payloads, messages, paths, or
;; unbounded evidence leave this module; details contain counts and allowlisted
;; tokens only. Legitimate observations are separated from protocol defects.

(provide evidence-diagnostic-code?
         evidence-observation-code?
         evidence-defect-code?
         tool-outcome-summary
         classify-evidence-diagnostic)

(define evidence-codes
  '(evidence-row-count evidence-retry-class
                       evidence-size
                       observer-saturation
                       observer-start-commit-mismatch
                       verification-check-limit
                       observation-retry-limit
                       oracle-unavailable
                       gate-non-exercise
                       permission-refusal
                       invalid-arguments
                       blocked-operation
                       observer-failure
                       tool-start-commit-mismatch
                       evidence-incomplete-unspecified))

(define observation-codes
  '(observer-saturation verification-check-limit
                        observation-retry-limit
                        oracle-unavailable
                        gate-non-exercise
                        permission-refusal
                        invalid-arguments
                        blocked-operation
                        observer-failure
                        tool-start-commit-mismatch))

(define defect-codes
  '(evidence-row-count evidence-retry-class evidence-size evidence-incomplete-unspecified))

(define (evidence-diagnostic-code? v)
  (memq v evidence-codes))
(define (evidence-observation-code? v)
  (memq v observation-codes))
(define (evidence-defect-code? v)
  (memq v defect-codes))

(define (count-of xs class)
  (for/sum ([x (in-list xs)] #:when (eq? x class)) 1))

(define (tool-outcome-summary outcomes)
  (define xs
    (if (list? outcomes)
        outcomes
        '()))
  (define attempted (count-of xs 'attempted))
  (define committed (count-of xs 'committed))
  (define executed (count-of xs 'executed))
  (define completed (count-of xs 'completed))
  (define denied
    (+ (count-of xs 'denied-capability)
       (count-of xs 'denied-hook)
       (count-of xs 'denied-safe-mode)
       (count-of xs 'denied-worker-policy)
       (count-of xs 'denied-permission-config)
       (count-of xs 'denied-approval)))
  (define rejected
    (+ (count-of xs 'rejected-invalid-arguments) (count-of xs 'rejected-malformed-authorization)))
  (define observer-failures (count-of xs 'observer-failure))
  (hasheq 'attempted
          attempted
          'committed
          committed
          'executed
          executed
          'completed
          completed
          'denied
          denied
          'rejected
          rejected
          'observer-failures
          observer-failures
          'failed-execution
          (count-of xs 'failed-execution)
          'non-committed
          (max 0 (- attempted committed))))

(define (diagnostic code . detail-kvs)
  (hasheq 'code code 'detail (apply hasheq detail-kvs)))

(define (classify-evidence-diagnostic #:expected-rows expected
                                      #:rows rows
                                      #:economy economy
                                      #:result-bytes result-bytes
                                      #:tool-outcomes [outcomes '()])
  ;; Returns #f for a clean run, otherwise a hash with an allowlisted code and
  ;; bounded detail. The caller decides whether an observation or a defect.
  (define eco
    (if (hash? economy)
        economy
        (hasheq)))
  (define observed
    (length (if (list? rows)
                rows
                '())))
  (define expected-n (if (integer? expected) expected -1))
  (define sizes (if (integer? result-bytes) result-bytes -1))
  (define summary (tool-outcome-summary outcomes))
  (cond
    [(not (= expected-n observed))
     (diagnostic 'evidence-row-count 'expected expected-n 'observed observed)]
    [(pair? (hash-ref eco 'retry-classes '()))
     (diagnostic 'evidence-retry-class
                 'count
                 (length (hash-ref eco 'retry-classes '()))
                 'classes
                 (hash-ref eco 'retry-classes '()))]
    [(> sizes 131072) (diagnostic 'evidence-size 'bytes sizes 'limit 131072)]
    [(hash-ref eco 'observer-saturated? #f)
     (diagnostic 'observer-saturation 'attempts (hash-ref eco 'observer-attempts 0) 'limit 64)]
    [(not (= (hash-ref eco 'observer-attempts 0) (hash-ref eco 'observer-commits 0)))
     (if (positive? (+ (hash-ref summary 'denied 0) (hash-ref summary 'rejected 0)))
         (diagnostic 'permission-refusal
                     'attempted
                     (hash-ref summary 'attempted 0)
                     'committed
                     (hash-ref summary 'committed 0)
                     'denied
                     (hash-ref summary 'denied 0)
                     'rejected
                     (hash-ref summary 'rejected 0))
         (diagnostic 'observer-start-commit-mismatch
                     'attempted
                     (hash-ref summary 'attempted 0)
                     'committed
                     (hash-ref summary 'committed 0)))]
    [(hash-ref eco 'check-limit-exceeded? #f)
     (diagnostic 'verification-check-limit 'checks (hash-ref eco 'independent-checks 0) 'limit 32)]
    [(hash-ref eco 'retry-limit-exceeded? #f)
     (diagnostic 'observation-retry-limit
                 'retries
                 (length (hash-ref eco 'retry-classes '()))
                 'limit
                 16)]
    [(hash-ref eco 'oracle-unavailable? #f)
     (diagnostic 'oracle-unavailable
                 'checks
                 (hash-ref eco 'independent-checks 0)
                 'unavailable-checks
                 (for/sum ([c (in-list (hash-ref eco 'checks '()))]
                           #:when (equal? (hash-ref c 'result #f) "unavailable"))
                          1))]
    [(zero? (hash-ref eco 'independent-checks 0)) (diagnostic 'gate-non-exercise 'checks 0)]
    [(positive? (hash-ref summary 'denied 0))
     (diagnostic 'blocked-operation 'denied (hash-ref summary 'denied 0))]
    [(positive? (hash-ref summary 'rejected 0))
     (diagnostic 'invalid-arguments 'rejected (hash-ref summary 'rejected 0))]
    [(positive? (hash-ref summary 'observer-failures 0))
     (diagnostic 'observer-failure 'count (hash-ref summary 'observer-failures 0))]
    [(positive? (hash-ref summary 'non-committed 0))
     (diagnostic 'tool-start-commit-mismatch
                 'attempted
                 (hash-ref summary 'attempted 0)
                 'committed
                 (hash-ref summary 'committed 0))]
    [(not (hash-ref eco 'complete #t))
     (diagnostic 'evidence-incomplete-unspecified
                 'attempts
                 (hash-ref eco 'observer-attempts 0)
                 'commits
                 (hash-ref eco 'observer-commits 0))]
    [else #f]))

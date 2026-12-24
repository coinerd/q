;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; tests/test-v10311-budget-exhaustion-evidence.rkt — W14
;; Full evidence pipeline under live-equivalent settings: a growing request
;; history exhausts the serialized-byte admission bound and must leave a
;; durable, redacted, correctly classified failure. No credential or remote
;; peer is used. Gates, recovery, independent checks and economy metrics are
;; exercised through the production driver rather than a mocked path.

(require json
         rackunit
         racket/file
         racket/runtime-path
         "../benchmarks/eval/v10311-driver.rkt"
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-campaign-limits)
         (only-in "helpers/v10311-loopback.rkt" call-with-v10311-loopback))

(define-runtime-path fixture "fixtures/v10311-campaign")
(define manifest-path (build-path fixture "MANIFEST.json"))
(define auth-path (build-path fixture "AUTHORIZATION.json"))
(define review-path (build-path fixture "REVIEW.md"))
(define auth (call-with-input-file auth-path read-json))

(define (fixed-clock)
  1798025071000)
(define (pinned-ancestry sha head)
  (and (equal? sha (hash-ref auth 'qualified_implementation_sha256))
       (string? head)
       (regexp-match? #px"^[0-9a-f]{40}$" head)))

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
              (7700 50)
              (7800 50)))

;; Live-equivalent limits, except the per-run token bound is lowered so the
;; growing request history exhausts it deterministically offline.
(define exhaustion-limits
  (hasheq 'per-run-tokens
          40000
          'per-run-requests
          15
          'total-tokens
          1800000
          'total-requests
          270
          'cumulative-model-time-ms
          1080000
          'total-elapsed-ms
          10800000
          'elapsed-start-ms
          (fixed-clock)
          'prior-tokens
          0
          'prior-requests
          0
          'prior-model-time-ms
          0
          'input-tokens
          100000
          'output-tokens
          100000
          'provider-quota
          15
          'spend-usd
          #f
          'retries
          0
          'arm-time-ms
          60000
          'campaign-time-ms
          10800000))

(define (fresh-path suffix)
  (build-path (find-system-path 'temp-dir)
              (format "q-v10311-exhaustion-~a-~a" suffix (random 1000000000))))

(test-case "budget exhaustion leaves durable, redacted, separately classified evidence"
  (define root (fresh-path "ws"))
  (make-directory* root)
  (define consumption (fresh-path "consume.json"))
  (define failure (fresh-path "failure.json"))
  (define count (box 0))
  (define exn
    (with-handlers ([exn:fail? values])
      (call-with-v10311-loopback (lambda (endpoint)
                                   (parameterize ([current-v10311-clock fixed-clock]
                                                  [current-v10311-ancestry-check pinned-ancestry]
                                                  [current-campaign-limits exhaustion-limits])
                                     (run-v10311-campaign! #:manifest manifest-path
                                                           #:authorization auth-path
                                                           #:review review-path
                                                           #:workspace-root root
                                                           #:consumption-record consumption
                                                           #:out failure
                                                           #:simulated? #t
                                                           #:rehearsal-endpoint endpoint)))
                                 #:usage-sequence r7-usage
                                 #:count-box count
                                 #:id-box (box (for/list ([i (in-range 5000)])
                                                 (format "loopback-request-~a" i))))
      #f))
  (check-true (exn:fail? exn))
  (check-true (file-exists? failure))
  (define report (call-with-input-file failure read-json))
  (check-equal? (hash-ref report 'schema) "q-v10311-failure-v1")
  (check-equal? (hash-ref report 'status) "failed")
  (check-equal? (hash-ref (hash-ref report 'failure) 'code) "budget-exhaustion")
  (define detail (hash-ref (hash-ref report 'failure) 'detail))
  ;; Independently classified: never a transport failure or an unclassified
  ;; local defect.
  (check-equal? (hash-ref detail 'diagnostic-class #f) "budget-exhaustion")
  (check-equal? (hash-ref detail 'stop-reason #f) "predictable-budget-exhaustion")
  (check-equal? (hash-ref detail 'continuation #f) "stop")
  (check-equal? (hash-ref (hash-ref report 'context) 'continuation) "stop")
  ;; Strict reconciliation is visible in the sealed ledger: only physical
  ;; sends have rows, and no row is marked invalid or unaccounted.
  (define ledger (hash-ref report 'ledger))
  (check-true (hash-ref ledger 'available?))
  (define rows (hash-ref ledger 'rows))
  (check-true (positive? (length rows)))
  (for ([r (in-list rows)])
    (check-equal? (hash-ref r 'identity-disposition) "match")
    (check-true (and (pair? (hash-ref r 'actual #f)) (integer? (hash-ref r 'wire-bytes #f)))))
  (check-true (= (length rows) (hash-ref (hash-ref ledger 'totals) 'physical-requests)))
  ;; The durable record is redacted and JSON-safe.
  (define text (with-output-to-string (lambda () (write report))))
  (check-false (regexp-match? #px"(?i:bearer|api[-_]?key|secret|password)" text))
  ;; At least one physical send occurred before the bound collapsed.
  (check-true (> (unbox count) 0)))

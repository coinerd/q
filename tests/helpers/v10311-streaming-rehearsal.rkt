#lang racket

;; tests/helpers/v10311-streaming-rehearsal.rkt — shared offline 18-run
;; production-driver rehearsal for W12 streaming-compatibility qualification.
;; Split owners keep each test file well inside the per-file CI wall bound.

(provide fresh-streaming-path
         run-18-run-rehearsal)

(require json
         racket/file
         rackunit
         (only-in "../../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check
                  v10311-manifest-limits)
         (only-in "../../benchmarks/eval/campaign-accounting.rkt"
                  current-campaign-limits
                  current-campaign-permit-hook)
         "v10311-loopback.rkt")

(define (fresh-streaming-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-w12-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (run-18-run-rehearsal mode
                              #:manifest-path manifest-path
                              #:auth-path auth-path
                              #:review-path review-path
                              #:auth auth
                              #:fixed-clock fixed-clock
                              #:pinned-ancestry pinned-ancestry)
  (define root (fresh-streaming-path (format "ws-~a" mode)))
  (make-directory* root)
  (define consumption (fresh-streaming-path (format "consume-~a" mode)))
  (define count (box 0))
  (define ids (box '()))
  (define ceilings (hash-ref (call-with-input-file manifest-path read-json) 'ceilings))
  (define limits
    (v10311-manifest-limits ceilings
                            '()
                            (hash-ref auth 'grant_unix)
                            (current-inexact-monotonic-milliseconds)))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-campaign-limits limits]
                      [current-campaign-permit-hook
                       (lambda (id) (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record consumption
                               #:out (fresh-streaming-path "failure.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:stream-mode mode
     #:count-box count
     #:id-box ids))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-equal? (hash-ref report 'evidence-class) "deterministic-fixture")
  (check-true (hash-ref report 'accounting-integrity))
  (check-false (hash-ref report 'combine-with-original))
  (check-equal? (length (hash-ref report 'runs)) 9)
  (check-true (> (unbox count) 100))
  (for ([pair (in-list (hash-ref report 'runs))])
    (define runs (hash-ref pair 'runs))
    (check-equal? (length runs) 2)
    (check-equal? (sort (map (lambda (r) (hash-ref r 'arm)) runs) string<?) '("OFF" "ON"))
    ;; Counterbalanced ledger arms: exactly one B and one T per pair.
    (check-equal? (sort (map (lambda (r) (hash-ref r 'ledger-arm)) runs) string<?) '("B" "T"))
    (define totals (hash-ref pair 'totals))
    (check-equal? (hash-ref totals 'unresolved) 0)
    (check-equal? (hash-ref totals 'physical-requests) (hash-ref totals 'completed-streams))
    (check-equal? (hash-ref totals 'provider-quota) (hash-ref totals 'completed-streams))
    (check-false (hash-ref totals 'spend-usd)))
  (check-equal? (hash-ref (call-with-input-file consumption read-json) 'single_use) #t)
  report)

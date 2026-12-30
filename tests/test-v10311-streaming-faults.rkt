#lang racket

;; tests/test-v10311-streaming-faults.rkt — W12 streaming-compatibility qualification
;;
;; Loopback rejection of malformed, conflicting, incomplete and unbounded
;; tool-call batches fails closed with durable, redacted evidence.
;; Split from test-v10311-streaming-compat.rkt so each file stays well within
;; the per-file CI wall bound under four-job shard contention.

;; @timeout 300
;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require json
         racket/file
         racket/runtime-path
         rackunit
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check)
         "helpers/v10311-loopback.rkt"
         "helpers/v10311-streaming-rehearsal.rkt")

(define-runtime-path fixture-dir "fixtures/v10311-campaign")
(define manifest-path (build-path fixture-dir "MANIFEST.json"))
(define auth-path (build-path fixture-dir "AUTHORIZATION.json"))
(define review-path (build-path fixture-dir "REVIEW.md"))
(define auth (call-with-input-file auth-path read-json))
(define fixed-clock (lambda () (* 1000 (+ (hash-ref auth 'grant_unix) 60))))
(define pinned-ancestry
  (lambda (sha head)
    (and (equal? sha (hash-ref auth 'qualified_implementation_sha256))
         (string? head)
         (regexp-match? #px"^[0-9a-f]{40}$" head))))

(define fresh-path fresh-streaming-path)

(test-case "18-run production rehearsal with multi-frame tool-call frames"
  (run-18-run-rehearsal 'multi-frame
                        #:manifest-path manifest-path
                        #:auth-path auth-path
                        #:review-path review-path
                        #:auth auth
                        #:fixed-clock fixed-clock
                        #:pinned-ancestry pinned-ancestry))

(define (fresh-path-orig suffix)
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-w12-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(for ([mode '(malformed-batch conflict-batch incomplete-batch unbounded-batch)])
  (test-case (format "loopback rejection of ~a fails closed with durable evidence" mode)
    (define root (fresh-path (format "fault-~a" mode)))
    (make-directory* root)
    (define consumption (fresh-path (format "consume-fault-~a" mode)))
    (define failure (fresh-path (format "failure-~a" mode)))
    (define exn
      (with-handlers ([exn:fail? values])
        (call-with-v10311-loopback (lambda (endpoint)
                                     (parameterize ([current-v10311-clock fixed-clock]
                                                    [current-v10311-ancestry-check pinned-ancestry])
                                       (run-v10311-campaign! #:manifest manifest-path
                                                             #:authorization auth-path
                                                             #:review review-path
                                                             #:workspace-root root
                                                             #:consumption-record consumption
                                                             #:out failure
                                                             #:simulated? #t
                                                             #:rehearsal-endpoint endpoint)))
                                   #:faults (hasheq 1 mode)
                                   #:stream-mode 'indexed)
        #f))
    (check-true (exn:fail? exn))
    (define report (call-with-input-file failure read-json))
    (check-equal? (hash-ref report 'schema) "q-v10311-failure-v1")
    (check-equal? (hash-ref report 'status) "failed")
    (define detail (hash-ref (hash-ref report 'failure) 'detail))
    (if (hash-has-key? detail 'physical-requests)
        (begin
          (check-equal? (hash-ref detail 'completed) 0)
          (check-equal? (hash-ref detail 'physical-requests) 1)
          (check-true (>= (hash-ref detail 'settled-failures) 1)))
        (check-true (hash-has-key? detail 'stage)))
    (define text (with-output-to-string (lambda () (write report))))
    (check-false (regexp-match? #px"(?i:bearer|api[-_]?key|secret|password)" text))))

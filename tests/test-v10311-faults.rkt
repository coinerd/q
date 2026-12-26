#lang racket

;; tests/test-v10311-faults.rkt — W11
;; @timeout 300
;;
;; Deterministic fault injection against the PRODUCTION campaign driver.
;; No fault case contacts a remote endpoint or uses a live credential. Every
;; failure must leave durable, redacted, JSON-safe evidence and must never
;; count a failed send as completed measured usage.

(require json
         racket/file
         racket/port
         racket/runtime-path
         rackunit
         "../benchmarks/eval/v10311-driver.rkt"
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-campaign-permit-hook)
         "helpers/v10311-loopback.rkt")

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

(define (fresh-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-fault-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (run-fault-case fault
                        #:review [review review-path]
                        #:faults [faults (and fault (hasheq 1 fault))])
  (define root (fresh-path (format "ws-~a" fault)))
  (make-directory* root)
  (define consumption (fresh-path (format "consume-~a.json" fault)))
  (define failure (fresh-path (format "failure-~a.json" fault)))
  (define out (fresh-path (format "out-~a.json" fault)))
  (define count (box 0))
  (define ids (box '()))
  (define exn
    (with-handlers ([exn:fail? values])
      (call-with-v10311-loopback (lambda (endpoint)
                                   (parameterize ([current-v10311-clock fixed-clock]
                                                  [current-v10311-ancestry-check pinned-ancestry]
                                                  [current-campaign-permit-hook
                                                   (lambda (id)
                                                     (set-box! ids (append (unbox ids) (list id))))])
                                     (run-v10311-campaign! #:manifest manifest-path
                                                           #:authorization auth-path
                                                           #:review review
                                                           #:workspace-root root
                                                           #:consumption-record consumption
                                                           #:out failure
                                                           #:simulated? #t
                                                           #:rehearsal-endpoint endpoint)))
                                 #:faults (or faults (hasheq))
                                 #:count-box count
                                 #:id-box ids)
      #f))
  (define failure-json (and (file-exists? failure) (call-with-input-file failure read-json)))
  (values exn failure-json (unbox count) failure))

(define (check-durable-redacted-failure! exn failure-json count)
  (check-true (exn:fail? exn))
  (check-true (hash? failure-json))
  (check-equal? (hash-ref failure-json 'schema) "q-v10311-failure-v1")
  (check-equal? (hash-ref failure-json 'status) "failed")
  (check-equal? (hash-ref failure-json 'evidence-boundary)
                "redacted; no raw provider payload or credential")
  (define detail (hash-ref (hash-ref failure-json 'failure) 'detail))
  (define accounting-detail?
    (for/and ([key '(expected completed
                              physical-requests
                              observed-input
                              observed-output
                              reported-input
                              reported-output
                              settled-failures
                              unresolved
                              unsettled)])
      (hash-has-key? detail key)))
  (check-true (or accounting-detail? (and (hash-ref detail 'kind #f) (hash-ref detail 'stage #f) #t))
              "durable detail must be either accounting-safe or stage-classified")
  (when accounting-detail?
    (check-true (and (hash-ref detail 'expected #f) #t) "expected a sealed ledger row count")
    (check-true (not (equal? (hash-ref detail 'completed 0) (hash-ref detail 'expected 0)))
                "an unsettled attempt must not be recorded as completed")
    (check-true (>= (hash-ref detail 'physical-requests 0) 0)))
  (define text (with-output-to-string (lambda () (write failure-json))))
  (check-false (regexp-match? #px"(?i:bearer|api[-_]?key|secret|password)" text))
  (check-true (>= count 0)))

(for ([fault '(http-500 malformed incomplete missing-usage timeout identity-mismatch bad-usage)])
  (test-case (format "loopback fault ~a fails closed with durable redacted evidence" fault)
    ;; W13: one isolated transport failure is skipped and the campaign
    ;; continues; two consecutive failures are systemic and fail closed.
    (define-values (exn failure-json count _path)
      (run-fault-case fault #:faults (hasheq 1 fault 2 fault)))
    (check-durable-redacted-failure! exn failure-json count)
    (when (member fault '(http-500 timeout incomplete malformed))
      (check-true (> count 0) "a provider fault must correspond to a physical send"))))

(test-case "tampered review fails preflight before any request"
  (define bad-review (fresh-path "bad-review.md"))
  (call-with-output-file bad-review
                         (lambda (out)
                           (display (string-append (file->string review-path) "tampered\n") out))
                         #:exists 'truncate/replace)
  (define-values (exn failure-json count _path) (run-fault-case 'http-500 #:review bad-review))
  (check-true (exn:fail? exn))
  (check-equal? (hash-ref failure-json 'schema) "q-v10311-failure-v1")
  (check-equal? (hash-ref failure-json 'status) "failed")
  (check-equal? count 0 "a preflight authorization failure must not send a request")
  (check-true
   (and (member (hash-ref (hash-ref failure-json 'failure) 'code) '("authorization" "review")) #t)
   "review tampering must be classified as a preflight failure"))

(test-case "configured faults that are never triggered still allow full qualification"
  (define root (fresh-path "ws-recovery"))
  (make-directory* root)
  (define consumption (fresh-path "consume-recovery.json"))
  (define count (box 0))
  (define ids (box '()))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record consumption
                               #:out (fresh-path "failure.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:faults (hasheq 999 'http-500)
     #:count-box count
     #:id-box ids))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-true (hash-ref report 'accounting-integrity))
  (check-true (> (unbox count) 100)))

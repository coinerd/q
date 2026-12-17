#lang racket

;; @speed slow

(require rackunit
         racket/runtime-path
         racket/file
         racket/port
         json
         (only-in "../benchmarks/eval/v10307-live.rkt"
                  validate-manifest!
                  manifest-sha256
                  current-stage-a-head)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-live-authorization))

(define-runtime-path here ".")
(define base-head "d43a5d0f622cc54108409e7bf73b42e294c21122")
(define sha "8af4922817f45c715d083ae4b98ea235972079498dd8fb045489874878e447b7")
(define relative ".planning/v10307-research/STAGE-A-MANIFEST.json")
(define (find-manifest dir n)
  (cond
    [(zero? n) #f]
    [(file-exists? (build-path dir relative)) (build-path dir relative)]
    [else (find-manifest (simplify-path (build-path dir "..")) (sub1 n))]))
(define manifest (or (find-manifest here 6) (error 'test "manifest not found")))

(test-case "reviewed manifest v3 validates against base head"
  (parameterize ([current-stage-a-head base-head])
    (define-values (m digest auth backend) (validate-manifest! manifest))
    (check-equal? digest sha)
    (check-equal? (hash-ref m 'schema) "q-v10307-stage-a-manifest-v3")
    (check-equal? (hash-ref (hash-ref backend 'thinking) 'type) "enabled")
    (check-equal? (hash-ref backend 'reasoning_effort) "low")
    (check-equal? (hash-ref auth 'expiry) "permanent")))

(test-case "tampered manifest fails closed on hash"
  (define tmp (make-temporary-file "v10307-manifest-~a.json"))
  (dynamic-wind void
                (lambda ()
                  (define data (call-with-input-file manifest (lambda (in) (port->bytes in))))
                  (call-with-output-file tmp
                                         #:exists 'truncate/replace
                                         (lambda (o) (write-bytes (bytes-append data #"\n") o)))
                  (check-not-equal? (manifest-sha256 tmp) sha)
                  (parameterize ([current-stage-a-head base-head])
                    (check-exn exn:fail? (lambda () (validate-manifest! tmp)))))
                (lambda () (delete-file tmp))))

(test-case "live authorization guard rejects incomplete identity"
  (check-exn exn:fail? (lambda () (current-live-authorization (hasheq 'endpoint "x"))))
  (check-true (parameterize ([current-live-authorization (hasheq 'endpoint
                                                                 "https://api.z.ai/api/coding/paas/v4"
                                                                 'model
                                                                 "glm-5.3-flash"
                                                                 'api-key
                                                                 "redacted"
                                                                 'thinking-field
                                                                 (hasheq 'type "enabled")
                                                                 'reasoning-effort-field
                                                                 "low"
                                                                 'manifest-sha256
                                                                 sha)])
                (hash? (current-live-authorization)))))

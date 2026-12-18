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
                  current-stage-a-head
                  load-renewal!
                  current-stage-a-renewal-path)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-live-authorization))

(define-runtime-path here ".")
(define base-head "e8afc91c091da6c770c66b52fd678f05b51c3227")
(define sha "f84ce493b94c8443fe65cf111cb20037c34345a1ec1a84cf1c4c7a43752f211a")
(define relative ".planning/v10307-research/STAGE-A-MANIFEST.json")
(define (find-manifest dir n)
  (cond
    [(zero? n) #f]
    [(file-exists? (build-path dir relative)) (build-path dir relative)]
    [else (find-manifest (simplify-path (build-path dir "..")) (sub1 n))]))
(define manifest (or (find-manifest here 6) (error 'test "manifest not found")))

(test-case "draft manifest v4 validates against base head"
  (parameterize ([current-stage-a-head base-head])
    (define-values (m digest auth backend) (validate-manifest! manifest))
    (check-equal? digest sha)
    (check-equal? (hash-ref m 'schema) "q-v10307-stage-a-manifest-v4")
    (check-equal? (hash-ref (hash-ref backend 'thinking) 'type) "enabled")
    (check-equal? (hash-ref backend 'reasoning_effort) "low")
    (check-equal? (hash-ref auth 'prior_expiry) "permanent")
    (check-true (hash-ref auth 'renewal_required))))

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

(define renewal-relative ".planning/v10307-research/STAGE-A-AUTHORIZATION-RENEWAL.json")
(define (find-renewal dir n)
  (cond
    [(zero? n) #f]
    [(file-exists? (build-path dir renewal-relative)) (build-path dir renewal-relative)]
    [else (find-renewal (simplify-path (build-path dir "..")) (sub1 n))]))
(define renewal (or (find-renewal here 6) (error 'test "renewal record not found")))

(test-case "valid owner renewal satisfies the v4 draft gate"
  (parameterize ([current-stage-a-renewal-path renewal])
    (define r (load-renewal!))
    (check-equal? (hash-ref r 'manifest_sha256) sha)
    (check-equal? (hash-ref r 'qualified_implementation_sha256)
                  "aa57f4292608421a10f406b3fdc31747518275ad")
    (check-equal? (hash-ref r 'grant_utc) "2026-12-18T07:33:06Z")
    (check-equal? (hash-ref r 'expiry_utc) "2026-12-19T07:33:06Z")))

(test-case "tampered or expired renewal fails closed"
  (define valid (call-with-input-file renewal (lambda (i) (read-json i))))
  (define cases
    (list (hash-set valid 'manifest_sha256 (string-append sha "x"))
          (hash-set valid 'expiry_utc "2026-12-18T00:00:00Z")
          (hash-set valid 'overage_disabled #f)
          (hash-set valid 'qualified_implementation_sha256 "deadbeef")))
  (for ([bad (in-list cases)])
    (define tmp (make-temporary-file "v10307-renewal-~a.json"))
    (dynamic-wind void
                  (lambda ()
                    (call-with-output-file tmp
                                           #:exists 'truncate/replace
                                           (lambda (o)
                                             (write-json bad o)
                                             (newline o)))
                    (check-exn exn:fail?
                               (lambda ()
                                 (parameterize ([current-stage-a-renewal-path tmp])
                                   (load-renewal!)))))
                  (lambda () (delete-file tmp)))))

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

#lang racket

;; @speed slow

(require rackunit
         racket/runtime-path
         racket/file
         racket/port
         json
         (only-in "../benchmarks/eval/v10307-live.rkt"
                  validate-manifest!
                  validate-fresh-manifest!
                  manifest-sha256
                  current-stage-a-head
                  load-renewal!
                  current-stage-a-renewal-path
                  load-fresh-authorization!
                  current-stage-a-fresh-auth-path)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-live-authorization))

(define-runtime-path here ".")
(define base-head "e8afc91c091da6c770c66b52fd678f05b51c3227")
(define sha "f84ce493b94c8443fe65cf111cb20037c34345a1ec1a84cf1c4c7a43752f211a")
(define relative ".planning/v10307-research/STAGE-A-MANIFEST.json")
(define fresh-sha "f812c6cd61497fb8b8b78243490f8e963fc628f7a325350af307a6630bdd0a1a")
(define fresh-implementation "2a9f3d00530a8c3c182948b4a2604c458a9bd13e")
(define (find-planning-file dir rel n)
  (cond
    [(zero? n) #f]
    [(file-exists? (build-path dir rel)) (build-path dir rel)]
    [else (find-planning-file (simplify-path (build-path dir "..")) rel (sub1 n))]))
(define (find-manifest dir n)
  (find-planning-file dir relative n))
(define manifest (or (find-manifest here 6) (error 'test "manifest not found")))
(define fresh-manifest
  (or (find-planning-file here ".planning/v10307-research/STAGE-A-MANIFEST-v5.json" 6)
      (error 'test "fresh manifest not found")))
(define fresh-auth
  (or (find-planning-file here ".planning/v10307-research/STAGE-A-FRESH-AUTHORIZATION.json" 6)
      (error 'test "fresh authorization not found")))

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

(test-case "fresh manifest v5 validates with separate allocation ceilings"
  (parameterize ([current-stage-a-head base-head])
    (define-values (m digest auth backend) (validate-fresh-manifest! fresh-manifest))
    (check-equal? digest fresh-sha)
    (check-equal? (hash-ref m 'schema) "q-v10307-stage-a-manifest-v5")
    (check-equal? (hash-ref (hash-ref m 'ceilings) 'total_tokens) 400000)
    (check-equal? (hash-ref (hash-ref m 'ceilings) 'physical_provider_requests) 60)
    (check-true (hash-ref (hash-ref m 'prior_consumption) 'new_allocation_separate))
    (check-equal? (hash-ref (hash-ref m 'prior_consumption) 'unresolved_harness_rows) 7)
    (check-equal? (hash-ref (hash-ref m 'prior_consumption) 'unresolved_encumbered_tokens) 777168)
    (check-true (hash-ref auth 'fresh_allocation))
    (check-equal? (hash-ref backend 'reasoning_effort) "low")))

(test-case "tampered fresh manifest fails closed on hash"
  (define bad
    (hash-update (call-with-input-file fresh-manifest read-json)
                 'ceilings
                 (lambda (caps) (hash-set caps 'total_tokens 400001))))
  (define tmp (make-temporary-file "v10307-fresh-manifest-~a.json"))
  (call-with-output-file tmp
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json bad o)
                           (newline o)))
  (check-not-equal? (manifest-sha256 tmp) fresh-sha)
  (check-exn exn:fail? (lambda () (validate-fresh-manifest! tmp)))
  (delete-file tmp))

(test-case "valid fresh authorization satisfies the 24-hour gate"
  (parameterize ([current-stage-a-fresh-auth-path fresh-auth]
                 [current-stage-a-head fresh-implementation])
    (define r (load-fresh-authorization!))
    (check-equal? (hash-ref r 'manifest_sha256) fresh-sha)
    (check-equal? (hash-ref r 'qualified_implementation_sha256) fresh-implementation)
    (check-true (hash-ref r 'separate_new_allocation))
    (check-equal? (hash-ref (hash-ref r 'net_ceilings) 'total_tokens) 400000)
    (check-equal? (hash-ref (hash-ref r 'historical_accounting) 'preserve_encumbered_tokens) 777168)))

(test-case "tampered or stale fresh authorization fails closed"
  (define valid (call-with-input-file fresh-auth read-json))
  (define bad-records
    (list (hash-set valid 'manifest_sha256 (string-append fresh-sha "x"))
          (hash-set valid 'qualified_implementation_sha256 base-head)
          (hash-set valid 'expiry_utc "2026-12-17T14:59:48Z")))
  (for ([bad (in-list bad-records)])
    (define tmp (make-temporary-file "v10307-fresh-auth-~a.json"))
    (call-with-output-file tmp
                           #:exists 'truncate/replace
                           (lambda (o)
                             (write-json bad o)
                             (newline o)))
    (check-exn exn:fail?
               (lambda ()
                 (parameterize ([current-stage-a-fresh-auth-path tmp]
                                [current-stage-a-head fresh-implementation])
                   (load-fresh-authorization!))))
    (delete-file tmp)))

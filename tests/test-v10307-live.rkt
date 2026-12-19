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
                  current-stage-a-fresh-auth-path
                  validate-final-manifest!
                  run-stage-a!
                  current-stage-a-credential-loader
                  consume-final-authorization!
                  current-stage-a-final-auth-path
                  current-stage-a-final-review-path
                  current-stage-a-final-consumption-path
                  current-stage-a-clock
                  provision-campaign!)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-live-authorization))

(define-runtime-path here ".")
(define base-head "e8afc91c091da6c770c66b52fd678f05b51c3227")
(define sha "f84ce493b94c8443fe65cf111cb20037c34345a1ec1a84cf1c4c7a43752f211a")
(define relative ".planning/v10307-research/STAGE-A-MANIFEST.json")
(define fresh-sha "f812c6cd61497fb8b8b78243490f8e963fc628f7a325350af307a6630bdd0a1a")
(define fresh-implementation "2a9f3d00530a8c3c182948b4a2604c458a9bd13e")
(define final-implementation "8840130425a45fdda419cc6a7bf77cc53e75db03")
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
(define final-manifest
  (or (find-planning-file here ".planning/v10307-research/STAGE-A-MANIFEST-FINAL.json" 6)
      (error 'test "final manifest not found")))
(define final-auth
  (or (find-planning-file here ".planning/v10307-research/STAGE-A-FINAL-AUTHORIZATION.json" 6)
      (error 'test "final authorization not found")))

;; Pin all authorization-expiry checks to a time inside every reviewed grant
;; window so legacy deterministic tests do not decay with wall-clock time.
(current-stage-a-clock 1797609588)

(define (write-text-file path text)
  (call-with-output-file path #:exists 'truncate/replace (lambda (o) (display text o))))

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
  (parameterize ([current-stage-a-head fresh-implementation]
                 [current-stage-a-fresh-auth-path fresh-auth])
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
  (check-exn exn:fail?
             (lambda ()
               (parameterize ([current-stage-a-fresh-auth-path fresh-auth]
                              [current-stage-a-head fresh-implementation])
                 (validate-fresh-manifest! tmp))))
  (delete-file tmp))

(test-case "valid fresh authorization satisfies the 24-hour gate"
  (parameterize ([current-stage-a-fresh-auth-path fresh-auth]
                 [current-stage-a-head fresh-implementation])
    (define r (load-fresh-authorization! #:manifest fresh-manifest))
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
                   (load-fresh-authorization! #:manifest fresh-manifest))))
    (delete-file tmp)))

(test-case "final reviewed authorization validates and binds the manifest"
  (define digest (manifest-sha256 final-manifest))
  (define review-path (make-temporary-file "v10307-final-review-~a.md"))
  (write-text-file review-path (format "Decision: APPROVED\nbound manifest ~a\n" digest))
  (define auth0 (call-with-input-file final-auth read-json))
  (define auth
    (hash-update auth0
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-final-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (define consumption (make-temporary-file "v10307-final-consume-~a.json"))
  (delete-file consumption)
  (dynamic-wind void
                (lambda ()
                  (define-values (m sha rec backend)
                    (parameterize ([current-stage-a-final-auth-path auth-path]
                                   [current-stage-a-final-review-path review-path]
                                   [current-stage-a-final-consumption-path consumption]
                                   [current-stage-a-head final-implementation])
                      (validate-final-manifest! final-manifest)))
                  (check-equal? sha digest)
                  (check-equal? (hash-ref (hash-ref rec 'historical_accounting) 'unresolved_rows) 8)
                  (check-equal? (hash-ref (hash-ref rec 'historical_accounting) 'encumbered_tokens)
                                888192)
                  (check-true (hash-ref (hash-ref m 'prior_consumption) 'new_allocation_separate))
                  (check-equal? (hash-ref backend 'reasoning_effort) "low")
                  (parameterize ([current-stage-a-final-auth-path auth-path]
                                 [current-stage-a-final-consumption-path consumption]
                                 [current-stage-a-head final-implementation])
                    (consume-final-authorization! sha)
                    (check-true (file-exists? consumption))
                    (check-exn exn:fail? (lambda () (consume-final-authorization! sha)))))
                (lambda ()
                  (for ([p (in-list (list review-path auth-path consumption))])
                    (when (file-exists? p)
                      (delete-file p))))))

(test-case "credential failure before dispatch leaves the final authorization unconsumed"
  (define digest (manifest-sha256 final-manifest))
  (define review-path (make-temporary-file "v10307-preflight-review-~a.md"))
  (write-text-file review-path (format "Decision: APPROVED\nbound manifest ~a\n" digest))
  (define auth
    (hash-update (call-with-input-file final-auth read-json)
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-preflight-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (define consumption (make-temporary-file "v10307-preflight-consume-~a.json"))
  (delete-file consumption)
  (define workspace (make-temporary-file "v10307-preflight-ws-~a"))
  (delete-file workspace)
  (make-directory workspace)
  (define loader-calls 0)
  (dynamic-wind void
                (lambda ()
                  (check-exn exn:fail?
                             (lambda ()
                               (parameterize ([current-stage-a-final-auth-path auth-path]
                                              [current-stage-a-final-review-path review-path]
                                              [current-stage-a-final-consumption-path consumption]
                                              [current-stage-a-head final-implementation]
                                              [current-stage-a-credential-loader
                                               (lambda (model)
                                                 (set! loader-calls (add1 loader-calls))
                                                 (error 'credential
                                                        "unavailable in execution environment"))])
                                 (run-stage-a! #:workspace workspace #:manifest final-manifest))))
                  (check-equal? loader-calls 1)
                  (check-false (file-exists? consumption)))
                (lambda ()
                  (for ([p (in-list (list review-path auth-path consumption))])
                    (when (file-exists? p)
                      (delete-file p)))
                  (when (directory-exists? workspace)
                    (delete-directory/files workspace)))))

(test-case "campaign ledgers are provisioned before the final authorization is consumed"
  (define digest (manifest-sha256 final-manifest))
  (define review-path (make-temporary-file "v10307-ledger-review-~a.md"))
  (write-text-file review-path (format "Decision: APPROVED\nbound manifest ~a\n" digest))
  (define auth
    (hash-update (call-with-input-file final-auth read-json)
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-ledger-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (define consumption (make-temporary-file "v10307-ledger-consume-~a.json"))
  (delete-file consumption)
  (define workspace (make-temporary-file "v10307-ledger-ws-~a"))
  (delete-file workspace)
  (make-directory workspace)
  (define observed-ledgers '())
  (dynamic-wind
   void
   (lambda ()
     (check-exn exn:fail?
                (lambda ()
                  (parameterize ([current-stage-a-final-auth-path auth-path]
                                 [current-stage-a-final-review-path review-path]
                                 [current-stage-a-final-consumption-path consumption]
                                 [current-stage-a-head final-implementation]
                                 [current-stage-a-credential-loader
                                  (lambda (model)
                                    ;; At credential time both sealed ledgers must already
                                    ;; exist with private permissions, before consumption.
                                    (set! observed-ledgers
                                          (for/list ([key (in-list '("C1-W-BF-AB-1" "C1-W-BF-BA-2"))])
                                            (define ledger (build-path workspace key "campaign.json"))
                                            (and (file-exists? ledger)
                                                 (= #o600
                                                    (bitwise-and
                                                     #o7777
                                                     (file-or-directory-permissions ledger 'bits))))))
                                    (error 'credential "stop before dispatch"))])
                    (run-stage-a! #:workspace workspace #:manifest final-manifest))))
     (check-equal? observed-ledgers (list #t #t))
     (check-false (file-exists? consumption)))
   (lambda ()
     (for ([p (in-list (list review-path auth-path consumption))])
       (when (file-exists? p)
         (delete-file p)))
     (when (directory-exists? workspace)
       (delete-directory/files workspace)))))

(test-case "inside-source campaign workspace leaves the final authorization unconsumed"
  (define digest (manifest-sha256 final-manifest))
  (define review-path (make-temporary-file "v10307-root-review-~a.md"))
  (write-text-file review-path (format "Decision: APPROVED\nbound manifest ~a\n" digest))
  (define auth
    (hash-update (call-with-input-file final-auth read-json)
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-root-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (define consumption (make-temporary-file "v10307-root-consume-~a.json"))
  (delete-file consumption)
  (define workspace (build-path here "root-preflight-inside-source"))
  (when (directory-exists? workspace)
    (delete-directory workspace))
  (define loader-calls 0)
  (dynamic-wind void
                (lambda ()
                  (check-exn exn:fail?
                             (lambda ()
                               (parameterize ([current-stage-a-final-auth-path auth-path]
                                              [current-stage-a-final-review-path review-path]
                                              [current-stage-a-final-consumption-path consumption]
                                              [current-stage-a-head final-implementation]
                                              [current-stage-a-credential-loader
                                               (lambda (model)
                                                 (set! loader-calls (add1 loader-calls))
                                                 "unused")])
                                 (run-stage-a! #:workspace workspace #:manifest final-manifest))))
                  (check-equal? loader-calls 0)
                  (check-false (file-exists? consumption))
                  (check-false (directory-exists? workspace)))
                (lambda ()
                  (for ([p (in-list (list review-path auth-path consumption))])
                    (when (file-exists? p)
                      (delete-file p))))))

(test-case "non-absolute and checkout-nested workspaces leave the final authorization unconsumed"
  (define digest (manifest-sha256 final-manifest))
  (define review-path (make-temporary-file "v10307-checkout-review-~a.md"))
  (write-text-file review-path (format "Decision: APPROVED\nbound manifest ~a\n" digest))
  (define auth
    (hash-update (call-with-input-file final-auth read-json)
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-checkout-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (define consumption (make-temporary-file "v10307-checkout-consume-~a.json"))
  (delete-file consumption)
  (define fake-checkout (make-temporary-file "v10307-checkout-~a" 'directory))
  (file-or-directory-permissions fake-checkout #o700)
  (call-with-output-file (build-path fake-checkout ".git")
                         #:exists 'truncate/replace
                         (lambda (o) (display "gitdir: nowhere\n" o)))
  (define relative-workspace "relative-stage-a-workspace")
  (when (directory-exists? relative-workspace)
    (delete-directory/files relative-workspace))
  (define checkout-workspace (build-path fake-checkout "stage-a"))
  (define loader-calls 0)
  (for ([workspace (in-list (list relative-workspace checkout-workspace))])
    (check-exn exn:fail?
               (lambda ()
                 (parameterize ([current-stage-a-final-auth-path auth-path]
                                [current-stage-a-final-review-path review-path]
                                [current-stage-a-final-consumption-path consumption]
                                [current-stage-a-head final-implementation]
                                [current-stage-a-credential-loader (lambda (model)
                                                                     (set! loader-calls
                                                                           (add1 loader-calls))
                                                                     "unused")])
                   (run-stage-a! #:workspace workspace #:manifest final-manifest))))
    (check-false (file-exists? consumption)))
  (check-equal? loader-calls 0)
  (check-false (directory-exists? relative-workspace))
  (check-false (directory-exists? checkout-workspace))
  (for ([p (in-list (list review-path auth-path consumption))])
    (when (file-exists? p)
      (delete-file p)))
  (delete-directory/files fake-checkout))

(test-case "final authorization with mismatched review binding fails closed"
  (define review-path (make-temporary-file "v10307-final-review-~a.md"))
  (write-text-file review-path "Decision: APPROVED\nbound manifest not-the-manifest\n")
  (define auth
    (hash-update (call-with-input-file final-auth read-json)
                 'review
                 (lambda (rv) (hash-set rv 'review_sha256 (manifest-sha256 review-path)))))
  (define auth-path (make-temporary-file "v10307-final-auth-~a.json"))
  (call-with-output-file auth-path
                         #:exists 'truncate/replace
                         (lambda (o)
                           (write-json auth o)
                           (newline o)))
  (dynamic-wind void
                (lambda ()
                  (check-exn exn:fail?
                             (lambda ()
                               (parameterize ([current-stage-a-final-auth-path auth-path]
                                              [current-stage-a-final-review-path review-path]
                                              [current-stage-a-head final-implementation])
                                 (validate-final-manifest! final-manifest)))))
                (lambda ()
                  (for ([p (in-list (list review-path auth-path))])
                    (when (file-exists? p)
                      (delete-file p))))))

(test-case "campaign provisioning is idempotent across a preflight and a live run"
  (define root (make-temporary-file "v10307-provision-~a" 'directory))
  (file-or-directory-permissions root #o700)
  (dynamic-wind void
                (lambda ()
                  (provision-campaign! root "C1-W-BF-AB-1")
                  (define ledger (build-path root "C1-W-BF-AB-1" "campaign.json"))
                  (check-true (file-exists? ledger))
                  (define before (call-with-input-file ledger port->string))
                  ;; A non-consuming preflight may already have initialized the ledger.
                  ;; The real run must reload it, not attempt to initialize it again.
                  (provision-campaign! root "C1-W-BF-AB-1")
                  (check-equal? (call-with-input-file ledger port->string) before))
                (lambda () (delete-directory/files root))))

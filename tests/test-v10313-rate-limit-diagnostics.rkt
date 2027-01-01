#lang racket

;; @covers llm/rate-limit-diagnostics.rkt
;; @covers llm/http-helpers.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @speed fast
;; @suite default
;; @boundary unit

(require json
         racket/file
         racket/list
         racket/runtime-path
         rackunit
         "helpers/v10311-loopback.rkt"
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-campaign-permit-hook)
         (only-in "../llm/provider-errors.rkt" provider-error provider-error-context)
         (only-in "../llm/http-helpers.rkt" build-network-failure-context)
         (only-in "../llm/rate-limit-diagnostics.rkt"
                  provider-rate-limit-categories
                  extract-provider-rate-limit-metadata)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  provider-rate-limit-metadata
                  transport-failure-stage))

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

(define (body code)
  (if code
      (jsexpr->bytes (hasheq 'error
                             (hasheq 'code code 'message "raw provider text must never be retained")))
      #""))

(test-case "distinct rate-limit categories map from allowlisted provider error codes"
  (check-equal? (provider-rate-limit-categories "quota_exceeded") "quota-exceeded")
  (check-equal? (provider-rate-limit-categories "insufficient_quota") "quota-exceeded")
  (check-equal? (provider-rate-limit-categories "concurrency_limit_exceeded") "concurrency-limit")
  (check-equal? (provider-rate-limit-categories "too_many_concurrent_requests") "concurrency-limit")
  (check-equal? (provider-rate-limit-categories "rate_limit_exceeded") "request-rate-limit")
  (check-equal? (provider-rate-limit-categories "rpm_limit_exceeded") "request-rate-limit")
  (check-equal? (provider-rate-limit-categories "risk_control") "risk-control")
  (check-equal? (provider-rate-limit-categories "unrecognized_code") "unclassified")
  (check-false (provider-rate-limit-categories #f)))

(test-case "429 metadata captures bounded allowlisted code, category, Retry-After and x-ratelimit numbers"
  (define m
    (extract-provider-rate-limit-metadata
     #:status 429
     #:headers '("HTTP/1.1 429 Too Many Requests" "Retry-After: 17"
                                                  "x-ratelimit-remaining: 0"
                                                  "x-ratelimit-limit: 100"
                                                  "x-ratelimit-reset: 1798360000"
                                                  "Authorization: Bearer sk-secret-value"
                                                  "Set-Cookie: session=secret")
     #:body (body "concurrency_limit_exceeded")))
  (check-equal? (hash-ref m 'http-status) 429)
  (check-equal? (hash-ref m 'provider-error-code) "concurrency_limit_exceeded")
  (check-equal? (hash-ref m 'rate-limit-category) "concurrency-limit")
  (check-equal? (hash-ref m 'retry-after-ms) 17000)
  (check-equal? (hash-ref m 'x-ratelimit-remaining) 0)
  (check-equal? (hash-ref m 'x-ratelimit-limit) 100)
  (check-equal? (hash-ref m 'x-ratelimit-reset) 1798360000)
  (check-equal? (hash-ref m 'metadata-status) "complete")
  (define serialized (with-output-to-string (lambda () (write m))))
  (check-false (regexp-match?
                #px"(?i:sk-secret|session=secret|raw provider text|Authorization|Set-Cookie)"
                serialized)))

(test-case "missing metadata stays unavailable instead of inventing a category or delay"
  (define m (extract-provider-rate-limit-metadata #:status 429 #:headers '() #:body #""))
  (check-equal? (hash-ref m 'http-status) 429)
  (check-false (hash-ref m 'provider-error-code))
  (check-false (hash-ref m 'rate-limit-category))
  (check-false (hash-ref m 'retry-after-ms #f))
  (check-false (hash-ref m 'x-ratelimit-remaining #f))
  (check-equal? (hash-ref m 'metadata-status) "missing"))

(test-case "malformed responses and oversized codes never leak or raise"
  (define cases
    (list (cons #"not-json" "malformed")
          (cons (jsexpr->bytes (hasheq 'error (hasheq 'message "quota_exceeded"))) "missing-code")
          (cons (jsexpr->bytes (hasheq 'error (hasheq 'code 12345 'message "secret")))
                "malformed-code")
          (cons (jsexpr->bytes (hasheq 'error (hasheq 'code (make-string 200 #\a)))) "malformed-code")
          (cons (jsexpr->bytes (hasheq 'error (hasheq 'code "bad/sym;secret"))) "malformed-code")))
  (for ([item (in-list cases)])
    (define payload (car item))
    (define expected (cdr item))
    (define m
      (extract-provider-rate-limit-metadata
       #:status 429
       #:headers '("Retry-After: not-a-number" "x-ratelimit-remaining: remaining"
                                               "Authorization: Bearer sk-secret")
       #:body payload))
    (check-equal? (hash-ref m 'http-status) 429)
    (check-false (hash-ref m 'retry-after-ms #f))
    (check-false (hash-ref m 'x-ratelimit-remaining #f))
    (check-false (hash-ref m 'rate-limit-category))
    (check-not-false (member (hash-ref m 'metadata-status) (list expected "malformed"))
                     (format "payload case ~a status ~a" expected (hash-ref m 'metadata-status)))
    (define serialized (with-output-to-string (lambda () (write m))))
    (check-false (regexp-match? #px"(?i:sk-secret|not-a-number|remaining|not-json|bad/sym)"
                                serialized))))

(test-case "HTTP helper propagates only allowlisted metadata into structured failure context"
  (define ctx
    (build-network-failure-context #:kind 'http-status
                                   #:status 429
                                   #:headers '("Retry-After: 30" "Authorization: Bearer sk-secret")
                                   #:body (body "quota_exceeded")))
  (check-equal? (hash-ref ctx 'retry-after-ms) 30000)
  (check-equal? (hash-ref ctx 'provider-error-code) "quota_exceeded")
  (check-equal? (hash-ref ctx 'rate-limit-category) "quota-exceeded")
  (check-false (regexp-match? #px"(?i:sk-secret|raw provider text)"
                              (with-output-to-string (lambda () (write ctx)))))
  ;; Status is optional by contract; default #f must never raise.
  (check-false (hash-ref (build-network-failure-context #:kind 'http-status) 'metadata-status #f))
  (check-equal? (hash-ref (extract-provider-rate-limit-metadata #:status 429
                                                                #:headers '("Retry-After: 2.5")
                                                                #:body (body "rate_limit_exceeded"))
                          'retry-after-ms)
                2500))

(test-case "campaign accounting exposes only allowlisted fields from provider-error context"
  (define e
    (provider-error "429: raw provider text sk-secret"
                    (current-continuation-marks)
                    (hasheq 'http-status
                            429
                            'provider-error-code
                            "rate_limit_exceeded"
                            'rate-limit-category
                            "request-rate-limit"
                            'retry-after-ms
                            17000
                            'x-ratelimit-remaining
                            0
                            'response-headers
                            '("Retry-After: 17"))
                    'rate-limit
                    429))
  (check-equal? (transport-failure-stage e) "http-rate-limit")
  (define meta (provider-rate-limit-metadata e))
  (check-equal? (hash-ref meta 'rate-limit-category) "request-rate-limit")
  (check-equal? (hash-ref meta 'retry-after-ms) 17000)
  (check-equal? (hash-ref meta 'x-ratelimit-remaining) 0)
  (check-false (hash-has-key? meta 'response-headers))
  (check-false (regexp-match? #px"(?i:sk-secret|raw provider text|Retry-After: 17)"
                              (with-output-to-string (lambda () (write meta)))))
  (check-equal? (provider-rate-limit-metadata
                 (provider-error "429" (current-continuation-marks) (hasheq) 'rate-limit 429))
                (hasheq 'metadata-status "missing")))

(define (fresh-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir) (format "q-v10313-rl-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (run-429-rehearsal fault)
  (define root (fresh-path "ws"))
  (make-directory* root)
  (define out (fresh-path "report.json"))
  (define ids (box '()))
  (with-handlers ([exn:fail? (lambda (_) (void))])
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
                               #:consumption-record (fresh-path "consume.json")
                               #:out out
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:faults (hasheq 1 fault)
     #:id-box ids))
  (define ledger-files
    (for/list ([d (in-list (if (directory-exists? root)
                               (directory-list root)
                               '()))]
               #:when (file-exists? (build-path root d "campaign.json")))
      (build-path root d "campaign.json")))
  (define rows
    (append* (map (lambda (p) (hash-ref (call-with-input-file p read-json) 'attempts '()))
                  ledger-files)))
  (list out rows))

(test-case "deterministic offline 429 settlement propagates bounded metadata and preserves fail-closed accounting"
  (match-define (list out rows) (run-429-rehearsal 'http-429))
  (define failed-row
    (first (filter (lambda (r) (equal? (hash-ref r 'failure-stage #f) "http-rate-limit")) rows)))
  (check-equal? (hash-ref failed-row 'diagnostic-class #f) "provider-response")
  (check-equal? (hash-ref failed-row 'provider-error-code #f) "concurrency_limit_exceeded")
  (check-equal? (hash-ref failed-row 'rate-limit-category #f) "concurrency-limit")
  (check-equal? (hash-ref failed-row 'retry-after-ms #f) 17000)
  (check-equal? (hash-ref failed-row 'x-ratelimit-remaining #f) 0)
  (check-false (hash-has-key? failed-row 'response-headers))
  (define serialized
    (with-output-to-string
     (lambda () (write (list rows (and (file-exists? out) (call-with-input-file out read-json)))))))
  (check-false (regexp-match? #px"(?i:raw provider text|sk-secret|authorization:)" serialized))

  (match-define (list out2 rows2) (run-429-rehearsal 'http-429-missing-metadata))
  (define failed-row2
    (first (filter (lambda (r) (equal? (hash-ref r 'failure-stage #f) "http-rate-limit")) rows2)))
  (check-false (hash-ref failed-row2 'provider-error-code #f))
  (check-false (hash-ref failed-row2 'rate-limit-category #f))
  (check-false (hash-ref failed-row2 'retry-after-ms #f))

  (match-define (list out3 rows3) (run-429-rehearsal 'http-429-malformed))
  (define failed-row3
    (first (filter (lambda (r) (equal? (hash-ref r 'failure-stage #f) "http-rate-limit")) rows3)))
  (check-false (hash-ref failed-row3 'provider-error-code #f))
  (check-false (hash-ref failed-row3 'rate-limit-category #f))
  (check-false (hash-ref failed-row3 'retry-after-ms #f))
  (check-equal? (hash-ref failed-row3 'metadata-status #f) "malformed")
  (check-equal? (length (filter (lambda (r) (equal? (hash-ref r 'failure-stage #f) "http-rate-limit"))
                                rows3))
                1)
  (define serialized3
    (with-output-to-string
     (lambda ()
       (write (list rows3 (and (file-exists? out3) (call-with-input-file out3 read-json)))))))
  (check-false (regexp-match? #px"(?i:not-json-secret|garbage)" serialized3)))

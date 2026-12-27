#lang racket/base

;; llm/rate-limit-diagnostics.rkt — bounded, allowlisted provider 429 metadata.
;;
;; Extracts only fixed-token categories, bounded error codes, parsed
;; Retry-After milliseconds and numeric x-ratelimit values from an HTTP 429.
;; Raw response bodies, messages, header lines, credentials and sensitive
;; headers are never retained or returned. Missing metadata stays unavailable;
;; malformed responses are classified without raising or leaking payload text.

(require racket/list
         racket/string
         json)

(provide RATE-LIMIT-DIAGNOSTIC-KEYS
         provider-rate-limit-categories
         extract-provider-rate-limit-metadata)

;; Allowlisted diagnostic keys safe for durable redacted reports.
(define RATE-LIMIT-DIAGNOSTIC-KEYS
  '(http-status
    provider-error-code
    rate-limit-category
    retry-after-ms
    x-ratelimit-limit
    x-ratelimit-remaining
    x-ratelimit-reset
    metadata-status))

;; Fixed, pre-registered mapping from bounded provider error codes to
;; distinct rate-limit categories. Unrecognized codes stay 'unclassified';
;; absent codes stay #f (never guessed from free-form provider text).
(define CODE-CATEGORIES
  '(("quota_exceeded" . "quota-exceeded")
    ("insufficient_quota" . "quota-exceeded")
    ("quota_exhausted" . "quota-exceeded")
    ("credit_limit_exceeded" . "quota-exceeded")
    ("usage_limit_reached" . "quota-exceeded")
    ("concurrency_limit_exceeded" . "concurrency-limit")
    ("too_many_concurrent_requests" . "concurrency-limit")
    ("concurrent_request_limit" . "concurrency-limit")
    ("rate_limit_exceeded" . "request-rate-limit")
    ("too_many_requests" . "request-rate-limit")
    ("rpm_limit_exceeded" . "request-rate-limit")
    ("request_rate_limit" . "request-rate-limit")
    ("risk_control" . "risk-control")
    ("account_restricted" . "risk-control")
    ("policy_violation" . "risk-control")))

(define safe-code-rx #px"^[A-Za-z0-9_.-]{1,32}$")
(define retry-after-seconds-rx #px"^[ \t]*([0-9]{1,9})(?:[.]([0-9]{1,3}))?[ \t]*$")
(define ratelimit-num-rx #px"^x-ratelimit-(limit|remaining|reset):[ \t]*([0-9]{1,15})[ \t]*$")

(define (provider-rate-limit-categories code)
  (and (string? code)
       (let ([hit (assoc code CODE-CATEGORIES)])
         (if hit (cdr hit) "unclassified"))))

(define (safe-code v)
  (and (string? v)
       (<= 1 (string-length v) 32)
       (regexp-match? safe-code-rx v)
       v))

(define (bounded-retry-after-ms headers)
  (for/or ([h (in-list headers)])
    (define m (regexp-match #px"(?i:^retry-after:)[ \t]*(.*)$" (string-trim h)))
    (and m
         (let ([s (cadr m)])
           (define num (regexp-match retry-after-seconds-rx s))
           (and num
                (let* ([whole (string->number (cadr num))]
                       [frac (and (cddr num) (caddr num))]
                       [ms (+ (* 1000 whole)
                              (if frac
                                  (string->number
                                   (substring (string-append frac "000") 0 3))
                                  0))])
                  (and (<= 0 ms 86400000) ms)))))))

(define (bounded-ratelimit-numbers headers)
  (for/fold ([h (hasheq)] [seen? #f])
            ([line (in-list (if (list? headers) headers '()))])
    (define m (regexp-match ratelimit-num-rx (string-trim line)))
    (if m
        (values
         (hash-set h (string->symbol (format "x-ratelimit-~a" (cadr m)))
                   (string->number (caddr m)))
         #f)
        (values h
                (or seen?
                    (and (regexp-match? #px"(?i:^x-ratelimit-)" line) #t))))))

(define (extract-code-from-body body)
  ;; Returns (values code status) where status is 'ok | 'missing-code | 'malformed.
  (cond
    [(not body) (values #f 'missing-code)]
    [(not (bytes? body)) (values #f 'malformed)]
    [(zero? (bytes-length body)) (values #f 'missing-code)]
    [else
     (with-handlers ([exn:fail? (lambda (_) (values #f 'malformed))])
       (define j (bytes->jsexpr body))
       (if (not (hash? j))
           (values #f 'malformed)
           (let* ([err (hash-ref j 'error #f)]
                  [err (and (hash? err) err)]
                  [raw (or (and err (hash-ref err 'code #f))
                           (and err (hash-ref err 'type #f))
                           (hash-ref j 'code #f))])
             (cond
               [(not raw) (values #f 'missing-code)]
               [(safe-code raw) (values raw 'ok)]
               [else (values #f 'malformed)]))))]))

;; extract-provider-rate-limit-metadata :
;;   #:status exact-nonnegative-integer?
;;   #:headers (listof string?)
;;   #:body (or/c bytes? #f)
;;   [#:retry-after-ms (or/c exact-nonnegative-integer? #f)]
;;   -> hash?
(define (extract-provider-rate-limit-metadata #:status status
                                              #:headers [headers '()]
                                              #:body [body #f]
                                              #:retry-after-ms [retry-after-override #f])
  (if (not (= status 429))
      (hasheq 'metadata-status "not-applicable")
      (let-values ([(code body-status) (extract-code-from-body body)]
                   [(ratelimit-values ratelimit-malformed?) (bounded-ratelimit-numbers headers)])
        (let* ([hs (if (list? headers) headers '())]
               [category (provider-rate-limit-categories code)]
               [retry-ms (or retry-after-override (bounded-retry-after-ms hs))]
               [present? (or code retry-ms (pair? (hash-keys ratelimit-values)))]
               [status-label
                (cond
                  [(eq? body-status 'malformed) "malformed"]
                  [(and (null? hs)
                        (or (not body) (and (bytes? body) (zero? (bytes-length body)))))
                   "missing"]
                  [ratelimit-malformed? "malformed"]
                  [(and (pair? hs) (not retry-ms)
                        (for/or ([h (in-list hs)]) (regexp-match? #px"(?i:^retry-after:)" h)))
                   "malformed"]
                  [(and code retry-ms (hash-has-key? ratelimit-values 'x-ratelimit-remaining))
                   "complete"]
                  [present? "partial"]
                  [else "missing"])]
               [base (hasheq 'http-status 429
                             'provider-error-code code
                             'rate-limit-category category
                             'retry-after-ms retry-ms
                             'metadata-status status-label)])
          (for/fold ([h base])
                    ([k '(x-ratelimit-limit x-ratelimit-remaining x-ratelimit-reset)])
            (if (hash-has-key? ratelimit-values k)
                (hash-set h k (hash-ref ratelimit-values k))
                h))))))

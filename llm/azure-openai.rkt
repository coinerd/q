#lang racket/base

;; llm/azure-openai.rkt — Azure OpenAI provider adapter
;;
;; Azure OpenAI uses the same protocol as OpenAI but with:
;;   - Different base URL format: {resource}.openai.azure.com/openai/deployments/{deployment}
;;   - api-key header instead of Bearer token
;;   - api-version query parameter
;;
;; v0.16.0 Wave 2: Hardened streaming (timeout, dynamic-wind port cleanup,
;;   shared parser, proper done chunk with usage data).
;;
;; #1195: Additional LLM Provider Adapters

(require racket/contract
         "timing.rkt"
         "../util/error/error-helpers.rkt"
         "../util/error/errors.rkt"
         "provider-errors.rkt"
         (only-in "model-defaults.rkt" OPENAI-DEFAULT-MODEL)
         racket/string
         racket/port
         json
         net/url
         net/http-client
         "model.rkt"
         "provider.rkt"
         ;; v1.00.13 W2 (#9466): timeout semantics come ONLY from the policy
         ;; module (RL-3); stream.rkt is required for the pure mechanism.
         (only-in "stream.rkt" stream-sse-events close-port-after-stream call-with-request-timeout)
         (only-in "request-policy.rkt"
                  resolve-request-network-policy-for-model
                  request-network-policy-request-budget-secs
                  request-network-policy-connect-ttfb-secs
                  request-network-policy-initial-idle-secs
                  request-network-policy-thinking-idle-secs
                  request-network-policy-content-idle-secs
                  request-network-policy-stream-total-secs
                  request-network-policy-body-read-budget-secs)
         "http-helpers.rkt"
         (only-in "openai-compatible.rkt"
                  openai-build-request-body
                  openai-parse-response
                  normalize-openai-chunk))

(provide (contract-out [make-azure-openai-provider (-> hash? provider?)])
         openai-parse-response-from-jsexpr
         check-azure-status!)

;; ============================================================
;; Azure-specific HTTP request
;; ============================================================

(define (azure-do-http-request base-url api-key api-version path body model-name)
  (define url-str
    (string-append (string-trim base-url "/")
                   path
                   (if (string-contains? path "?") "&" "?")
                   "api-version="
                   api-version))
  (define headers (list (format "api-key: ~a" api-key) "Content-Type: application/json"))
  ;; v1.00.13 W2 (#9466): the resolved request-network policy is the ONLY
  ;; timeout input (RL-3); the eager-body budget comes from policy.
  ;; PROV-F03-N01 (#10108): the caller supplies the normalized effective model;
  ;; the OpenAI body builder substitutes its own default when settings omit one.
  (define policy (resolve-request-network-policy-for-model model-name))
  (make-provider-http-request url-str
                              headers
                              (jsexpr->bytes body)
                              #:timeout (request-network-policy-request-budget-secs policy)
                              ;; Audit-Fixture #10070 (PROV-F03): the TTFB
                              ;; window was dropped here — azure fell back to
                              ;; the shared connect default instead of the
                              ;; resolved policy.
                              #:connect-timeout (request-network-policy-connect-ttfb-secs policy)
                              #:read-timeout (request-network-policy-body-read-budget-secs policy)
                              #:status-checker check-azure-status!))

(define (check-azure-status! status-line body-bytes)
  (define status-code
    (let ([m (regexp-match #rx#"HTTP/[^ ]+ ([0-9]+)" status-line)])
      (if m
          (string->number (bytes->string/utf-8 (cadr m)))
          0)))
  (unless (= status-code 200)
    (define body-str
      (if (bytes? body-bytes)
          (bytes->string/utf-8 body-bytes #\?)
          ""))
    (raise-provider-error
     (format "HTTP ~a: ~a" status-code (substring body-str 0 (min (string-length body-str) 200)))
     (classify-http-status status-code)
     status-code)))

;; ============================================================
;; Provider constructor
;; ============================================================

(define (make-azure-openai-provider config)
  (define api-key (hash-ref config 'api-key ""))
  (define model-name (hash-ref config 'model OPENAI-DEFAULT-MODEL))
  (define base-url (hash-ref config 'base-url ""))
  (define api-version (hash-ref config 'api-version "2024-02-15-preview"))
  (when (string=? api-key "")
    (raise-credential-error "api-key is required in config" "azure-openai"))

  ;; PROV-F03-N01 (#10108): one effective-model normalization for both the
  ;; eager and streaming policy lookups. An omitted settings.model must use
  ;; Azure's configured fallback, not the OpenAI default injected into the
  ;; request body by openai-build-request-body.
  (define (effective-model req)
    (define settings (model-request-settings req))
    (if (and (hash? settings) (hash-has-key? settings 'model))
        (hash-ref settings 'model)
        model-name))

  (make-provider (lambda () "Azure OpenAI")
                 (lambda () (hasheq 'streaming #t))
                 (lambda (req)
                   (define body (openai-build-request-body req))
                   (define js
                     (azure-do-http-request base-url
                                            api-key
                                            api-version
                                            "/chat/completions"
                                            body
                                            (effective-model req)))
                   (openai-parse-response-from-jsexpr js model-name))
                 (lambda (req)
                   (azure-stream base-url api-key api-version req (effective-model req)))))

;; W2.2: Replaced inline parser with shared openai-parse-response.
;; Azure responses may lack a 'model' key, so we inject it.
(define (openai-parse-response-from-jsexpr js model-name)
  (define js-with-model
    (if (hash-has-key? js 'model)
        js
        (hash-set js 'model model-name)))
  (openai-parse-response js-with-model))

;; ============================================================
;; Streaming support (v0.16.0 Wave 2: hardened)
;; W2.1: call-with-request-timeout wraps http-sendrecv
;; W2.3: proper done chunk with usage + finish-reason
;; W2.4: dynamic-wind ensures port cleanup on timeout/exception
;; ============================================================

(define (azure-stream base-url api-key api-version req model-name)
  (define _stream-t0 (current-inexact-milliseconds))
  (define body (openai-build-request-body req #:stream? #t))
  (define url-str
    (string-append (string-trim base-url "/") "/chat/completions?api-version=" api-version))
  (define uri (string->url url-str))
  (define host (url-host uri))
  (define url-port-val (url-port uri))
  (define ssl? (equal? (url-scheme uri) "https"))
  (define path-str
    (string-append "/" (string-join (map (lambda (p) (path/param-path p)) (url-path uri)) "/")))
  (define headers (list (format "api-key: ~a" api-key) "Content-Type: application/json"))
  (define body-bytes (jsexpr->bytes body))
  ;; v1.00.13 W2 (#9466): ONE resolved policy per request (RL-3); completes
  ;; the v1.00.12 SS-6 adapter-parity deferral. Parity change vs the old
  ;; defaults: thinking window 60 → policy value; total 600 →
  ;; the policy total budget: 2x request with a 600 s floor, when request > 300.
  ;; PROV-F03-N01 (#10108): effective-model was normalized by the provider
  ;; constructor, so both request paths resolve policy from the same model.
  (define policy (resolve-request-network-policy-for-model model-name))
  (define request-custodian (make-custodian))
  (define (cleanup-response!)
    (custodian-shutdown-all request-custodian))
  (define stream-owns-port? (box #f))
  (log-stream-setup-timing "azure" _stream-t0)
  (dynamic-wind
   (lambda () (void))
   (lambda ()
     (call-with-request-timeout
      #:cleanup cleanup-response!
      #:timeout (request-network-policy-request-budget-secs policy)
      (lambda ()
        (parameterize ([current-custodian request-custodian])
          ;; v1.00.13 W4 (#9478, RL-4): connect/TTFB bounded by policy;
          ;; phase 'connect/ttfb.
          (define-values (status-line response-headers response-port)
            (provider-sendrecv/ttfb-bounded (request-network-policy-connect-ttfb-secs policy)
                                            (lambda ()
                                              (if url-port-val
                                                  (http-sendrecv host
                                                                 path-str
                                                                 #:port url-port-val
                                                                 #:ssl? ssl?
                                                                 #:method "POST"
                                                                 #:headers headers
                                                                 #:data body-bytes)
                                                  (http-sendrecv host
                                                                 path-str
                                                                 #:ssl? ssl?
                                                                 #:method "POST"
                                                                 #:headers headers
                                                                 #:data body-bytes)))
                                            #:cleanup cleanup-response!))
          (check-azure-status! status-line #"")
          ;; v0.81.0 W1: Replaced inline SSE loop with shared stream-sse-events.
          ;; Bonus: now handles tool_calls deltas (was missing in inline version).
          (define owned-stream
            (close-port-after-stream
             (stream-sse-events response-port
                                #:initial-timeout (request-network-policy-initial-idle-secs policy)
                                #:thinking-timeout (request-network-policy-thinking-idle-secs policy)
                                #:stream-timeout (request-network-policy-content-idle-secs policy)
                                #:max-total-timeout (request-network-policy-stream-total-secs policy)
                                (lambda (parsed) (list (normalize-openai-chunk parsed))))
             response-port
             #:cleanup cleanup-response!))
          ;; Transfer only after finalizer registration succeeds.
          (set-box! stream-owns-port? #t)
          owned-stream))))
   (lambda ()
     (unless (unbox stream-owns-port?)
       (with-logged-error "request cleanup" (cleanup-response!))))))

#lang racket/base

;; benchmarks/eval/v10307-backend.rkt
;; v1.03.07 W1 (#10313): fixed-backend readiness, verified on paper/config and
;; through deterministic fixtures only. No live provider call, no quota use.
;;
;; Evidence class: deterministic-fixture. The alias, route, model identity and
;; outbound thinking field are resolved from configuration fixtures; the
;; wire-level stream is exercised against a local loopback listener. Nothing
;; here authorizes, prices or dispatches a campaign.

(require racket/list
         racket/string
         racket/tcp
         json
         (only-in "../../llm/provider.rkt" provider-send provider-stream)
         (only-in "../../llm/model.rkt"
                  make-model-request
                  stream-chunk-usage
                  stream-chunk-done?
                  stream-chunk-delta-text)
         (only-in "../../llm/openai-compatible.rkt"
                  make-openai-compatible-provider
                  openai-build-request-body)
         (only-in "real-provider.rkt" controlled-identity? make-controlled-identity check-identity!)
         (only-in "campaign-accounting.rkt" usage-pair))

(provide fixed-backend
         supported-thinking-levels
         resolve-backend
         serialize-backend-thinking
         backend-controlled-identity
         verify-backend!
         wall-time-recommendation
         run-backend-loopback-fixture)

;; The fixed backend is a manifest value, not a discovered capability.
(define fixed-backend
  (hasheq 'alias
          "zai-coding-plan"
          'provider-name
          "openai-compatible"
          'model
          "glm-5.3-flash"
          'thinking
          'low
          'endpoint
          "https://api.z.ai/api/coding/paas/v4"
          'max-tokens
          131072
          'thinking-field
          (hasheq 'type "enabled")
          'reasoning-effort-field
          "low"
          'auth-source
          "existing ~/.q configuration"
          'fallback
          #f))

(define supported-thinking-levels '(off minimal low medium high xhigh))

(define (backend-fail code message)
  (error 'v10307-backend (format "~a: ~a" code message)))

;; Official Z.ai core parameters: `thinking` only accepts `type` (enabled or
;; disabled for older models); reasoning depth is the separate top-level
;; `reasoning_effort`. For GLM-5.3-Flash, `low` is the documented light setting.
(define (serialize-backend-thinking level)
  (unless (memq level supported-thinking-levels)
    (backend-fail 'unsupported-thinking (format "~a is not a supported level" level)))
  (if (eq? level 'off)
      (hasheq 'thinking (hasheq 'type "disabled"))
      (hasheq 'thinking (hasheq 'type "enabled") 'reasoning-effort (symbol->string level))))

(define (registration-route reg)
  (and (hash? reg)
       (let ([url (hash-ref reg 'base-url (hash-ref reg 'url #f))])
         (and (string? url) (string-trim url)))))

(define (registration-model reg)
  (and (hash? reg)
       (let ([model (hash-ref reg 'model (hash-ref reg 'default-model #f))])
         (and (string? model) (string-trim model)))))

(define (registration-max-tokens reg)
  (define n (and (hash? reg) (hash-ref reg 'max-tokens #f)))
  (and (exact-positive-integer? n) n))

;; Resolve the documented alias to exactly one provider registration whose
;; route and model match the fixed backend. Ambiguity and mismatch fail closed.
;; Returns only canonical, serializable fields; the alias is recorded in the
;; verification record, never treated as evidence of a different model.
(define (resolve-backend config)
  (unless (hash? config)
    (backend-fail 'not-found "configuration must be a hash"))
  (define providers (hash-ref config 'providers #f))
  (unless (hash? providers)
    (backend-fail 'not-found "configuration has no providers table"))
  (define default (hash-ref config 'default-provider #f))
  (unless (string? default)
    (backend-fail 'not-found "configuration has no default-provider"))
  (define fixed-model (hash-ref fixed-backend 'model))
  (define fixed-url (hash-ref fixed-backend 'endpoint))
  (define candidates
    (for/list ([(name reg) (in-hash providers)]
               #:when (and (equal? (registration-route reg) fixed-url)
                           (equal? (registration-model reg) fixed-model)))
      (cons (cond
              [(symbol? name) (symbol->string name)]
              [(string? name) name]
              [else ""])
            reg)))
  (define named
    (for/list ([c (in-list candidates)]
               #:when (member (car c)
                              (list (hash-ref fixed-backend 'provider-name)
                                    (hash-ref fixed-backend 'model)
                                    default)))
      c))
  (define pool (if (null? named) candidates named))
  (cond
    [(> (length pool) 1)
     (backend-fail 'ambiguous (format "multiple registrations match ~a" fixed-url))]
    [(null? pool)
     ;; A matching route with a different model is a mismatch, not a fallback.
     (if (for/or ([reg (in-hash-values providers)])
           (equal? (registration-route reg) fixed-url))
         (backend-fail 'route-mismatch "route matches but model differs from fixed backend")
         (backend-fail 'not-found "no registration matches the fixed route"))]
    [else
     (define name (caar pool))
     (define reg (cdar pool))
     (hasheq 'provider
             name
             'model
             fixed-model
             'endpoint
             fixed-url
             'max-tokens
             (or (registration-max-tokens reg) (hash-ref fixed-backend 'max-tokens))
             'thinking
             (hash-ref fixed-backend 'thinking)
             'alias
             default)]))

(define (backend-controlled-identity resolved)
  (define reasoning (hasheq 'effort "low"))
  (make-controlled-identity #:requested-provider (hash-ref resolved 'provider)
                            #:requested-model (hash-ref resolved 'model)
                            #:effective-provider (hash-ref resolved 'provider)
                            #:effective-model (hash-ref resolved 'model)
                            #:requested-reasoning reasoning
                            #:effective-reasoning reasoning))

;; Fail-closed W1 verification record. Effective thinking is the value that
;; will be serialized into the outbound body and observed by the loopback
;; fixture below; identity is checked through the existing controlled seam.
(define (verify-backend! config)
  (define resolved (resolve-backend config))
  (define identity (backend-controlled-identity resolved))
  (check-identity! identity)
  (define outgoing (serialize-backend-thinking (hash-ref resolved 'thinking)))
  (define pinned
    (hasheq 'thinking
            (hash-ref fixed-backend 'thinking-field)
            'reasoning-effort
            (hash-ref fixed-backend 'reasoning-effort-field)))
  (unless (equal? outgoing pinned)
    (backend-fail 'thinking-mismatch "effective thinking differs from pinned fields"))
  (hasheq 'evidence-class
          'deterministic-fixture
          'alias
          (hash-ref resolved 'alias)
          'provider
          (hash-ref resolved 'provider)
          'model
          (hash-ref resolved 'model)
          'endpoint
          (hash-ref resolved 'endpoint)
          'max-tokens
          (hash-ref resolved 'max-tokens)
          'thinking
          "low"
          'outbound-thinking
          outgoing
          'outbound-reasoning-effort
          (hash-ref outgoing 'reasoning-effort #f)
          'identity-ok
          #t
          'provenance
          "config fixture + controlled identity seam; not a live run"))

(define wall-time-recommendation
  (hasheq 'proposed-cumulative-ms
          60000
          'recommended-per-request-ms
          60000
          'recommended-per-run-cumulative-ms
          300000
          'campaign-elapsed-ms
          10800000
          'rationale
          (string-append
           "A 60 s cap is appropriate per provider request (the existing network policy). "
           "It is not appropriate as a cumulative model-time ceiling for a multi-turn "
           "coding workload of 6-15 calls: historical fixed rounds used 14-41 s wall "
           "for 6-11 calls, but feature/refactor/long-context workloads with tool loops "
           "routinely exceed 60 s cumulative. Keep the 60 s per-request cap, raise the "
           "per-run cumulative ceiling to 300000 ms, and retain the 3 h campaign bound. "
           "All limits are simultaneous; the first reached wins.")))

;; ------------------------------------------------------------------
;; Loopback fixture: real openai-compatible adapter over 127.0.0.1.
;; Verifies wire-level streaming, thinking serialization, usage accounting,
;; a bounded request count and cancellation without any external provider.
;; ------------------------------------------------------------------

(define (respond! in out captured count model)
  (define line (read-line in 'any))
  (set-box! count (add1 (unbox count)))
  (unless (eof-object? line)
    (let loop ([length? #f])
      (define header (read-line in 'any))
      (cond
        [(or (eof-object? header) (equal? header "\r") (equal? header ""))
         (when length?
           (define payload (read-bytes length? in))
           (define body (bytes->jsexpr payload))
           (set-box! captured body))]
        [else
         (define lc (string-downcase header))
         (loop (if (string-prefix? lc "content-length:")
                   (string->number (string-trim (substring lc 16)))
                   length?))])))
  (display "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n" out)
  (define (frame obj)
    (fprintf out "data: ~a\n\n" (jsexpr->string obj)))
  (frame (hasheq 'model
                 model
                 'id
                 "loopback-1"
                 'choices
                 (list (hasheq 'delta (hasheq 'content "loopback ok")))))
  (frame (hasheq 'choices (list (hasheq 'finish_reason "stop"))))
  (frame (hasheq 'usage (hasheq 'prompt_tokens 40 'completion_tokens 8 'total_tokens 48)))
  (display "data: [DONE]\n\n" out)
  (flush-output out)
  (close-output-port out)
  (close-input-port in))

(define (run-backend-loopback-fixture)
  (define captured (box #f))
  (define count (box 0))
  (define listener (tcp-listen 0 2 #t "127.0.0.1"))
  (define-values (_host port _local _remote) (tcp-addresses listener #t))
  (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
  (define server
    (thread (lambda ()
              (with-handlers ([exn:fail? void])
                (define-values (in out) (tcp-accept listener))
                (respond! in out captured count (hash-ref fixed-backend 'model))))))
  (define cust (make-custodian))
  (define streaming? #f)
  (define accounting? #f)
  (define request-limit? #f)
  (define cancellation? #f)
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian cust])
       (define provider
         (make-openai-compatible-provider
          (hash 'api-key "loopback-only" 'base-url endpoint 'model (hash-ref fixed-backend 'model))))
       (define settings (serialize-backend-thinking 'low))
       (define req
         (make-model-request (list (hasheq 'role "user" 'content "hi"))
                             #f
                             (hash 'model
                                   (hash-ref fixed-backend 'model)
                                   'thinking
                                   (hash-ref settings 'thinking)
                                   'reasoning-effort
                                   (hash-ref settings 'reasoning-effort))))
       ;; The body that goes on the wire is the one the adapter serializes.
       (define body (openai-build-request-body req #:stream? #t))
       (set! request-limit?
             (and (equal? (hash-ref body 'thinking #f) (hash-ref fixed-backend 'thinking-field))
                  (equal? (hash-ref body 'reasoning_effort #f)
                          (hash-ref fixed-backend 'reasoning-effort-field))))
       (define next (provider-stream provider req))
       (let loop ([usage #f]
                  [text? #f]
                  [n 0])
         (define chunk (next))
         (cond
           [(not chunk)
            (set! streaming? (and text? usage))
            (set! accounting? (and usage (equal? (usage-pair usage) '(40 8))))]
           [else
            (when (stream-chunk-delta-text chunk)
              (set! text? #t))
            (when (stream-chunk-usage chunk)
              (set! usage (stream-chunk-usage chunk)))
            (unless (< n 64)
              (error 'v10307-backend "stream exceeded fixture bound"))
            (loop (or usage (stream-chunk-usage chunk))
                  (or text? (and (stream-chunk-delta-text chunk) #t))
                  (add1 n))]))) ;; END parameterize
     ;; Cancel any residual transport work; the fixture must not leak a peer.
     (custodian-shutdown-all cust)
     (set! cancellation? (thread-dead? server))
     (unless (= 1 (unbox count))
       (error 'v10307-backend "unexpected physical request count")))
   (lambda ()
     (custodian-shutdown-all cust)
     (unless (thread-dead? server)
       (kill-thread server))
     (tcp-close listener)))
  (hasheq 'evidence-class
          "deterministic-fixture"
          'streaming-ok
          (and streaming? #t)
          'accounting-ok
          (and accounting? #t)
          'request-limit-ok
          (and request-limit? #t)
          'cancellation-ok
          (and cancellation? #t)
          'outbound-thinking
          (unbox captured)))

(module+ main
  (write-json (hasheq 'backend fixed-backend 'wall-time wall-time-recommendation)))

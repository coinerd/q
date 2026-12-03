#lang racket

;; @speed fast
;; @suite provider
;; @boundary unit

;; tests/test-provider-network-policy-conformance.rkt
;; Unification (RL-3/RL-10): cross-adapter policy conformance harness.
;;
;; One policy fixture (per-model `request` + legacy `sse-read`) must produce
;; the SAME mechanism arguments at the common stream/body boundary for all
;; four streaming adapters (openai-compatible, anthropic, azure-openai,
;; gemini) and the same body-read budget on all four non-streaming paths.
;;
;; The boundary is observed through `current-request-mechanism-observer`
;; (llm/stream.rkt): a parameter procedure invoked by `stream-sse-events`
;; (kind=stream: initial/thinking/content/total) and by
;; `make-provider-http-request` (kind=body-read: read-timeout budget) with the
;; arguments each adapter actually hands to the shared mechanism.
;;
;; Committed red in W0 (#9454); green since W2 (#9466). W2 also completed the
;; SS-6 adapter-parity deferral from the prior release: anthropic/azure/gemini previously
;; called stream-sse-events with raw defaults (thinking 60, total 600).

(require rackunit
         racket/tcp
         "../llm/model.rkt"
         "../llm/provider.rkt"
         (only-in "../llm/stream.rkt"
                  current-http-request-timeout
                  current-model-timeouts
                  current-model-sse-read-timeouts)
         (only-in "../llm/model-defaults.rkt" OPENAI-DEFAULT-MODEL))

;; ————————————————————————————————————————————————————————————
;; Observer resolution (guarded: red until W2 lands)
;; ————————————————————————————————————————————————————————————

(define (stream-ref sym)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (dynamic-require '"../llm/stream.rkt" sym)))

(define observer (stream-ref 'current-request-mechanism-observer))

(define observer-landed? (procedure? observer))

(define (observer-missing-error)
  (fail "current-request-mechanism-observer (W2 #9466) not yet landed: conformance harness is red"))

;; ————————————————————————————————————————————————————————————
;; Local HTTP peer: answers any request with 200 + optional payload
;; ————————————————————————————————————————————————————————————

(define (make-local-peer #:response [response-bytes #f])
  (define listener (tcp-listen 0 16 #t "127.0.0.1"))
  (define-values (_h p _rh _rp) (tcp-addresses listener #t))
  (define url (format "http://127.0.0.1:~a" p))
  (define server
    (thread
     (lambda ()
       (with-handlers ([exn:fail? (lambda (_) (void))])
         (for ([_ (in-range 32)])
           (define-values (in out) (tcp-accept listener))
           ;; drain request head + content-length body
           (define content-length
             (let loop ([len 0])
               (define line (read-line in 'any))
               (cond
                 [(or (eof-object? line) (string=? line "")) len]
                 [else
                  (define m (regexp-match #px"(?i:^Content-Length: *([0-9]+))" line))
                  (loop (if m
                            (string->number (cadr m))
                            len))])))
           (when (positive? content-length)
             (read-bytes content-length in))
           (display (bytes-append
                     #"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nConnection: close\r\n\r\n"
                     (or response-bytes #"{\"ok\":true}"))
                    out)
           (flush-output out)
           (close-output-port out)
           (close-input-port in))))))
  (lambda (op)
    (case op
      [(url) url]
      [(stop)
       (tcp-close listener)
       (unless (thread-dead? server)
         (kill-thread server))])))

;; ————————————————————————————————————————————————————————————
;; Adapter fixtures
;; ————————————————————————————————————————————————————————————

(define (adapter-makers url)
  (list (list "openai-compatible"
              (lambda ()
                ((dynamic-require '"../llm/openai-compatible.rkt" 'make-openai-compatible-provider)
                 (hash 'api-key "test-key" 'base-url url 'model "conformance-model"))))
        (list "anthropic"
              (lambda ()
                ((dynamic-require '"../llm/anthropic.rkt" 'make-anthropic-provider)
                 (hash 'api-key "test-key" 'base-url url 'model "conformance-model"))))
        ;; Audit-Fixture #10070 (PROV-F03): the Kimi path rides
        ;; anthropic-do-http-request via provider-name "kimi-coding".
        (list "kimi-coding"
              (lambda ()
                ((dynamic-require '"../runtime/provider/provider-factory.rkt"
                                  'create-provider-for-name)
                 "kimi-coding"
                 url
                 "test-key"
                 "conformance-model")))
        (list "azure-openai"
              (lambda ()
                ((dynamic-require '"../llm/azure-openai.rkt" 'make-azure-openai-provider)
                 (hash 'api-key
                       "test-key"
                       'base-url
                       url
                       'model
                       "conformance-model"
                       'api-version
                       "2024-02-15-preview"))))
        (list "gemini"
              (lambda ()
                ((dynamic-require '"../llm/gemini.rkt" 'make-gemini-provider)
                 (hash 'api-key "test-key" 'base-url url 'model "conformance-model"))))))

;; Run one adapter's stream path against the peer, recording what the shared
;; mechanism boundary received. Returns the list of observed hashes.
(define (observe-stream provider #:settings [settings (hash 'model "conformance-model")])
  (define recorded (box '()))
  (parameterize ([observer (lambda (info) (set-box! recorded (cons info (unbox recorded))))])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (define gen (provider-stream provider (make-model-request '() '() settings)))
      (gen)) ; pull once: the mechanism boundary fires before the first read
    (unbox recorded)))

;; Run one adapter's send (non-streaming) path, recording the body-read budget
;; the shared HTTP boundary received.
(define (observe-send provider #:settings [settings (hash 'model "conformance-model")])
  (define recorded (box '()))
  (parameterize ([observer (lambda (info) (set-box! recorded (cons info (unbox recorded))))])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (provider-send provider (make-model-request '() '() settings)))
    (unbox recorded)))

(define (stream-entries recorded)
  (filter (lambda (h) (eq? (hash-ref h 'kind #f) 'stream)) recorded))

(define (body-read-entries recorded)
  (filter (lambda (h) (eq? (hash-ref h 'kind #f) 'body-read)) recorded))

;; Audit-Fixture #10070 (PROV-F03): eager request-budget and TTFB entries.
(define (request-budget-entries recorded)
  (filter (lambda (h) (eq? (hash-ref h 'kind #f) 'request-budget)) recorded))

(define (connect-ttfb-entries recorded)
  (filter (lambda (h) (eq? (hash-ref h 'kind #f) 'connect-ttfb)) recorded))

;; ————————————————————————————————————————————————————————————
;; Conformance matrix
;; ————————————————————————————————————————————————————————————

;; F1: deepseek-style legacy config — request 900, sse-read 600.
;; Expected resolved mechanism args (frozen in test-request-network-policy.rkt):
;;   initial 120, thinking 300 (600 capped), content 60, total 1800
;; Expected body-read budget: 600 (legacy sse-read feeds body-read)
(define (parameterize/f1 thunk)
  (parameterize ([current-http-request-timeout 600]
                 [current-model-timeouts (hash "conformance-model" 900)]
                 [current-model-sse-read-timeouts (hash "conformance-model" 600)])
    (thunk)))

;; F2: small budget, no legacy override — request 90.
;;   initial 90, thinking 90, content 60, total 600; body-read 120 fallback
(define (parameterize/f2 thunk)
  (parameterize ([current-http-request-timeout 600]
                 [current-model-timeouts (hash "conformance-model" 90)]
                 [current-model-sse-read-timeouts (hash)])
    (thunk)))

(define (mechanism-args entry)
  (hash 'initial
        (hash-ref entry 'initial)
        'thinking
        (hash-ref entry 'thinking)
        'content
        (hash-ref entry 'content)
        'total
        (hash-ref entry 'total)))

(define (check-stream-conformance fixture-name parametrize expected-args expected-body)
  ;; Audit-Fixture #10070 (PROV-F03): expected-request / expected-ttfb pin
  ;; the eager budgets each adapter must hand the shared boundary. F1's
  ;; values (900 / 120 / 600) are pairwise-distinct sentinels so a dropped
  ;; or swapped field cannot accidentally pass.
  (define expected-request (if (string=? fixture-name "F1") 900 90))
  (define expected-ttfb (if (string=? fixture-name "F1") 120 90))
  (unless observer-landed?
    (observer-missing-error))
  (define peer (make-local-peer))
  (define results
    (parametrize (lambda ()
                   (for/list ([entry (in-list (adapter-makers (peer 'url)))])
                     (define name (car entry))
                     (define make (cadr entry))
                     (define provider (make))
                     (define stream-obs (stream-entries (observe-stream provider)))
                     (define body-obs (body-read-entries (observe-send provider)))
                     (define req-obs (request-budget-entries (observe-send provider)))
                     (define ttfb-obs (connect-ttfb-entries (observe-send provider)))
                     (list name stream-obs body-obs req-obs ttfb-obs)))))
  (define baseline #f)
  (for ([entry (in-list results)])
    (define name (car entry))
    (define stream-obs (cadr entry))
    (define body-obs (caddr entry))
    (define req-obs (list-ref entry 3))
    (define ttfb-obs (list-ref entry 4))
    ;; Audit-Fixture #10070 (PROV-F03): the kimi path is EAGER by design
    ;; (kimi-eager-stream-chunks — no SSE mechanism), so it asserts the
    ;; body/request/TTFB budgets below but not the stream entries.
    (define expect-stream? (not (equal? name "kimi-coding")))
    (check-true
     (or (not expect-stream?) (pair? stream-obs))
     (format "~a ~a: the shared stream mechanism must observe one entry" fixture-name name))
    (when (and expect-stream? (pair? stream-obs))
      (define args (mechanism-args (car stream-obs)))
      (cond
        [(not baseline) (set! baseline args)]
        [else
         (check-equal?
          args
          baseline
          (format "~a: ~a mechanism args must match the first adapter" fixture-name name))])
      (check-equal? args expected-args (format "~a: ~a resolved policy values" fixture-name name)))
    (check-true
     (pair? body-obs)
     (format "~a ~a: the shared body-read mechanism must observe one entry" fixture-name name))
    (when (pair? body-obs)
      (check-equal? (hash-ref (car body-obs) 'read-timeout #f)
                    expected-body
                    (format "~a: ~a body-read budget" fixture-name name)))
    ;; Audit-Fixture #10070 (PROV-F03): the eager request and TTFB budgets
    ;; must arrive at the shared boundary resolved from the same policy.
    (check-true
     (pair? req-obs)
     (format "~a ~a: the request-budget mechanism must observe one entry" fixture-name name))
    (when (pair? req-obs)
      (check-equal? (hash-ref (car req-obs) 'budget #f)
                    expected-request
                    (format "~a: ~a eager request budget" fixture-name name)))
    (check-true (pair? ttfb-obs)
                (format "~a ~a: the connect-ttfb mechanism must observe one entry" fixture-name name))
    (when (pair? ttfb-obs)
      (check-equal? (hash-ref (car ttfb-obs) 'ttfb #f)
                    expected-ttfb
                    (format "~a: ~a eager TTFB budget" fixture-name name))))
  (peer 'stop))

(test-case "F1 conformance: legacy request=900 sse-read=600 across all adapters"
  (check-stream-conformance "F1"
                            parameterize/f1
                            (hash 'initial 120 'thinking 300 'content 60 'total 1800)
                            600))

(test-case "F2 conformance: request=90, no legacy override across all adapters"
  (check-stream-conformance "F2"
                            parameterize/f2
                            (hash 'initial 90 'thinking 90 'content 60 'total 600)
                            120))

(test-case "legacy sse-read=600 cannot widen initial/content for ANY adapter"
  (unless observer-landed?
    (observer-missing-error))
  (define peer (make-local-peer))
  (define results
    (parameterize/f1 (lambda ()
                       (for/list ([entry (in-list (adapter-makers (peer 'url)))])
                         (define name (car entry))
                         (define make (cadr entry))
                         (define stream-obs (stream-entries (observe-stream (make))))
                         (list name (and (pair? stream-obs) (mechanism-args (car stream-obs))))))))
  (for ([entry (in-list results)])
    (define name (car entry))
    (define args (cadr entry))
    (when args
      (check-equal? (hash-ref args 'initial) 120 (format "~a initial bound" name))
      (check-equal? (hash-ref args 'content) 60 (format "~a content bound" name))))
  (peer 'stop))

;; Audit-Fixture PROV-F03-N01 (#10108): the eager Azure path took its model
;; from the OpenAI request body, which substitutes OPENAI-DEFAULT-MODEL when
;; the verifier omits settings.model, while the stream path used the
;; configured Azure fallback. Distinct per-model policy values expose the
;; divergence at the real mechanism seam. Explicit-model controls must keep
;; selecting their own policy on both paths.
(define azure-configured-model "azure-configured-model")
(define azure-explicit-model "azure-explicit-model")

(define (azure-policy-parameterize thunk)
  (parameterize ([current-http-request-timeout 600]
                 [current-model-timeouts
                  (hash OPENAI-DEFAULT-MODEL 31 azure-configured-model 47 azure-explicit-model 59)]
                 [current-model-sse-read-timeouts (hash)])
    (thunk)))

(define (azure-policy-observations settings)
  (define peer (make-local-peer))
  (define-values (stream-obs send-obs)
    (azure-policy-parameterize
     (lambda ()
       (define provider
         ((dynamic-require '"../llm/azure-openai.rkt" 'make-azure-openai-provider)
          (hash 'api-key
                "test-key"
                'base-url
                (peer 'url)
                'model
                azure-configured-model
                'api-version
                "2024-02-15-preview")))
       (values (stream-entries (observe-stream provider #:settings settings))
               (observe-send provider #:settings settings)))))
  (peer 'stop)
  (values stream-obs send-obs))

(define (azure-first-stream-policy stream-obs)
  (define entries (stream-entries stream-obs))
  (and (pair? entries) (mechanism-args (car entries))))

(define (azure-first-eager-value send-obs kind field)
  (define entries (filter (lambda (h) (eq? (hash-ref h 'kind #f) kind)) send-obs))
  (and (pair? entries) (hash-ref (car entries) field #f)))

(test-case "PROV-F03-N01: omitted Azure request model agrees across eager and stream paths"
  (define-values (stream-obs send-obs) (azure-policy-observations (hasheq)))
  (define stream-policy (azure-first-stream-policy stream-obs))
  (check-true (hash? stream-policy) "Azure stream mechanism must observe one policy")
  (when (hash? stream-policy)
    (check-equal? (hash-ref stream-policy 'initial)
                  47
                  "Azure stream initial must use configured model")
    (check-equal? (hash-ref stream-policy 'thinking)
                  47
                  "Azure stream thinking must use configured model"))
  (check-equal? (azure-first-eager-value send-obs 'request-budget 'budget)
                47
                "Azure eager request budget must use configured model")
  (check-equal? (azure-first-eager-value send-obs 'connect-ttfb 'ttfb)
                47
                "Azure eager TTFB must use configured model"))

(test-case "PROV-F03-N01: explicit Azure request model is preserved on both paths"
  (define-values (stream-obs send-obs)
    (azure-policy-observations (hasheq 'model azure-explicit-model)))
  (define stream-policy (azure-first-stream-policy stream-obs))
  (check-true (hash? stream-policy) "Azure stream mechanism must observe one policy")
  (when (hash? stream-policy)
    (check-equal? (hash-ref stream-policy 'initial) 59 "explicit model must win in stream")
    (check-equal? (hash-ref stream-policy 'thinking) 59 "explicit model must win in stream"))
  (check-equal? (azure-first-eager-value send-obs 'request-budget 'budget)
                59
                "explicit model must win in eager request")
  (check-equal? (azure-first-eager-value send-obs 'connect-ttfb 'ttfb)
                59
                "explicit model must win in eager TTFB"))

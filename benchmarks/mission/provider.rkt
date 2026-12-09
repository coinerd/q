#lang racket/base

;; benchmarks/mission/provider.rkt — deterministic scripted provider for
;; end-to-end mission benchmarks.
;;
;; Wraps q's provider interface (gen:provider) with:
;;   - a fixed response script consumed in order (deterministic missions);
;;   - per-call timing (monotonic) separating provider-wait from q-local work;
;;   - request counting and usage accounting.
;;
;; The script is a list of turn specs. Each spec is a list of items:
;;   (list 'text "...")
;;   (list 'tools (list (list "read" (hasheq 'path "...")) ...))
;;   (list 'usage (hasheq 'inputTokens N 'outputTokens M))
;; Response content is OpenAI-shaped: text items plus tool_call items. The
;; streaming path emits the same content as stream chunks so the production
;; stream reducer sees identical traffic as a real provider.

(require racket/generator
         json
         racket/contract
         (only-in racket/list append* last)
         (only-in "../../llm/provider.rkt" make-provider)
         (only-in "../../llm/model.rkt" make-model-response make-stream-chunk)
         racket/port
         racket/string)

(provide (contract-out
          [make-scripted-provider
           (->* ((listof (listof (cons/c symbol? any/c)))) (#:name string?) scripted-provider?)]
          [scripted-provider? (-> any/c boolean?)]
          [provider-call-count (-> scripted-provider? exact-nonnegative-integer?)]
          [provider-wait-ms (-> scripted-provider? inexact?)]
          [provider-call-records (-> scripted-provider? (listof hash?))]
          [provider-input-tokens (-> scripted-provider? exact-nonnegative-integer?)]
          [provider-output-tokens (-> scripted-provider? exact-nonnegative-integer?)]
          [sanitize-provider-preview (-> string? string?)]
          [scripted-provider-impl (-> scripted-provider? any/c)]))

(struct scripted-provider (impl state) #:transparent)

;; Internal mutable state: remaining script, call records, counters.
(struct prov-state
        (script-box ; box of (listof turn-spec), consumed head-first
         fallback-box ; last turn spec, repeated on exhaustion
         records-box ; box of (listof hash): index t-start t-end wait-ms
         count-box ; box of exact nonnegative integer
         in-tok-box ; box of exact nonnegative integer
         out-tok-box ; box of exact nonnegative integer
         name))

(define default-usage (hasheq 'inputTokens 100 'outputTokens 20))

;; Provider previews are sanitized, bounded descriptions of the request and
;; response. They are evidence of the scripted boundary, not raw bodies.
;; pregexp (not regexp) is required for bounded repetition in Racket.
(define preview-secret-pattern
  #px"(?i:(api[-_]?key|apikey|secret|password|passphrase|credential|authorization|bearer)\\s*[:=]?\\s*[^\\s]{0,64}|[A-Za-z0-9_-]{32,})")
(define preview-bearer-pattern #px"(?i:\\bBearer\\s+\\S+)")
(define preview-max-chars 160)

(define (sanitize-provider-preview s)
  (define redacted
    (regexp-replace* preview-secret-pattern
                     (regexp-replace* preview-bearer-pattern s "[redacted]")
                     "[redacted]"))
  (if (<= (string-length redacted) preview-max-chars)
      redacted
      (string-append (substring redacted 0 preview-max-chars) "...")))

(define (bounded-preview v)
  (sanitize-provider-preview (with-output-to-string (lambda () (write v)))))

;; spec-usage : turn-spec -> usage hash
(define (spec-usage spec)
  (for/fold ([acc default-usage])
            ([item (in-list spec)]
             #:when (and (pair? item) (eq? (car item) 'usage)))
    (cadr item)))

;; spec-has-tools? : turn-spec -> boolean
(define (spec-has-tools? spec)
  (for/or ([item (in-list spec)])
    (eq? (car item) 'tools)))

;; Tool-call ids must be unique across provider turns: the harness matches
;; started/completed events by id, and a repeated id would collapse separate
;; tool windows into one. `prefix` is the provider call ordinal.
(define (tool-call-item name tc i prefix)
  (hasheq 'type
          "tool_call"
          'id
          (format "call-~a-~a-~a" name prefix i)
          'name
          (list-ref tc 0)
          'arguments
          (jsexpr->string (list-ref tc 1))))

;; tool-call stream delta for one scripted tool call
(define (tool-call-delta tc i prefix)
  (make-stream-chunk
   #f
   (hasheq 'index
           i
           'id
           (format "call-turn-~a-~a" prefix i)
           'function
           (hasheq 'name (list-ref tc 0) 'arguments (jsexpr->string (list-ref tc 1))))
   #f
   #f))

;; spec->response : turn-spec string? exact-nonnegative-integer?
;;                 -> (values content usage stop-reason)
(define (spec->response spec name prefix)
  (define grouped
    (for/list ([item (in-list spec)])
      (cond
        [(eq? (car item) 'text) (list (hasheq 'type "text" 'text (cadr item)))]
        [(eq? (car item) 'tools)
         (for/list ([tc (in-list (cadr item))]
                    [i (in-naturals)])
           (tool-call-item name tc i prefix))]
        [else '()])))
  (values (append* grouped) (spec-usage spec) (if (spec-has-tools? spec) 'tool-calls 'stop)))

;; spec->chunks : turn-spec exact-nonnegative-integer? -> (listof stream-chunk)
(define (spec->chunks spec prefix)
  (define grouped
    (for/list ([item (in-list spec)])
      (cond
        [(eq? (car item) 'text) (list (make-stream-chunk (cadr item) #f #f #f))]
        [(eq? (car item) 'tools)
         (for/list ([tc (in-list (cadr item))]
                    [i (in-naturals)])
           (tool-call-delta tc i prefix))]
        [else '()])))
  (append (append* grouped)
          (list (make-stream-chunk #f
                                   #f
                                   (spec-usage spec)
                                   #t
                                   #:finish-reason (if (spec-has-tools? spec) 'tool-calls 'stop)))))

(define (record-usage! st usage)
  (set-box! (prov-state-in-tok-box st)
            (+ (unbox (prov-state-in-tok-box st))
               (hash-ref usage 'inputTokens (hash-ref usage 'input_tokens 0))))
  (set-box! (prov-state-out-tok-box st)
            (+ (unbox (prov-state-out-tok-box st))
               (hash-ref usage 'outputTokens (hash-ref usage 'output_tokens 0)))))

(define (record-call! st t0 t1 request-preview response-preview)
  (set-box! (prov-state-count-box st) (add1 (unbox (prov-state-count-box st))))
  (set-box! (prov-state-records-box st)
            (cons (hasheq 'index
                          (unbox (prov-state-count-box st))
                          't-start
                          t0
                          't-end
                          t1
                          'wait-ms
                          (- t1 t0)
                          'request-preview
                          request-preview
                          'response-preview
                          response-preview)
                  (unbox (prov-state-records-box st)))))

(define (make-scripted-provider script #:name [name "scripted-bench"])
  (define st
    (prov-state (box script)
                (box (if (null? script)
                         '()
                         (last script)))
                (box '())
                (box 0)
                (box 0)
                (box 0)
                name))
  (define (next-spec!)
    (define remaining (unbox (prov-state-script-box st)))
    (cond
      [(null? remaining) (unbox (prov-state-fallback-box st))]
      [else
       (define spec (car remaining))
       (set-box! (prov-state-script-box st) (cdr remaining))
       (set-box! (prov-state-fallback-box st) spec)
       spec]))
  ;; Spawned children inherit the parent provider struct. Their responses must
  ;; be addressed by the request, otherwise a timing-dependent child turn can
  ;; consume a parent script slot and make mission outcomes nondeterministic.
  ;; The child role prompt marker is unique to subagent sessions; the task text
  ;; supplies the deterministic child index.
  (define (child-spec req)
    (define rendered (with-output-to-string (lambda () (write req))))
    (and (string-contains? rendered "You are a focused assistant executing a specific delegated task")
         (let ([m (regexp-match #rx"Child task ([0-9]+)" rendered)])
           (and m
                (list (list 'text
                            (format "Child ~a done: notes summarize the service API."
                                    (string->number (cadr m)))))))))
  (define (spec-for-request! req)
    (or (child-spec req) (next-spec!)))
  (define impl
    (make-provider (lambda () name)
                   (lambda () (hasheq 'streaming #t 'token-counting #t))
                   (lambda (req)
                     (define prefix (unbox (prov-state-count-box st)))
                     (define spec (spec-for-request! req))
                     (define-values (content usage stop) (spec->response spec name prefix))
                     (record-usage! st usage)
                     (define t0 (current-inexact-milliseconds))
                     (define resp (make-model-response content usage name stop))
                     (define t1 (current-inexact-milliseconds))
                     (record-call! st t0 t1 (bounded-preview req) (bounded-preview content))
                     resp)
                   (lambda (req)
                     (define prefix (unbox (prov-state-count-box st)))
                     (define spec (spec-for-request! req))
                     (define chunks (spec->chunks spec prefix))
                     (record-usage! st (spec-usage spec))
                     (define t0 (current-inexact-milliseconds))
                     (generator ()
                                (for ([ch (in-list chunks)])
                                  (yield ch))
                                (record-call! st
                                              t0
                                              (current-inexact-milliseconds)
                                              (bounded-preview req)
                                              (bounded-preview chunks))
                                (yield #f)))))
  (scripted-provider impl st))

(define (provider-call-count sp)
  (unbox (prov-state-count-box (scripted-provider-state sp))))

(define (provider-wait-ms sp)
  (exact->inexact (for/sum ([r
                             (in-list (unbox (prov-state-records-box (scripted-provider-state sp))))])
                           (hash-ref r 'wait-ms))))

;; Records newest-first internally; expose oldest-first.
(define (provider-call-records sp)
  (reverse (unbox (prov-state-records-box (scripted-provider-state sp)))))

(define (provider-input-tokens sp)
  (unbox (prov-state-in-tok-box (scripted-provider-state sp))))

(define (provider-output-tokens sp)
  (unbox (prov-state-out-tok-box (scripted-provider-state sp))))

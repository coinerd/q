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
         (only-in "../../llm/model.rkt" make-model-response make-stream-chunk model-request-messages)
         (only-in "../../llm/provider-errors.rkt" raise-provider-error)
         racket/port
         racket/string)

(provide (contract-out [make-scripted-provider
                        (->* ((listof (listof (cons/c symbol? any/c))))
                             (#:name string? #:child-scripts (or/c (hash/c string? hash?) #f))
                             scripted-provider?)]
                       [scripted-provider? (-> any/c boolean?)]
                       [provider-call-count (-> scripted-provider? exact-nonnegative-integer?)]
                       [provider-wait-ms (-> scripted-provider? inexact?)]
                       [provider-preview-ms (-> scripted-provider? inexact?)]
                       [provider-call-records (-> scripted-provider? (listof hash?))]
                       [provider-input-tokens (-> scripted-provider? exact-nonnegative-integer?)]
                       [provider-output-tokens (-> scripted-provider? exact-nonnegative-integer?)]
                       [sanitize-provider-preview (-> string? string?)]
                       [scripted-provider-impl (-> scripted-provider? any/c)]
                       [current-request-child-scripts (parameter/c (hash/c string? hash?))]))

(struct scripted-provider (impl state) #:transparent)

;; Request-addressed child scripts (v1.02.07 W0, issue #10211).
;; Optional registry mapping worker keys (strings) to worker descriptors
;; (hasheq 'role string-or-#f 'entries entry-list). A request is addressed
;; only when its system message is child-shaped AND a user message contains
;; the key; the key's nth entry is then served — per key,
;; call-count-addressed — so child sessions never consume parent script
;; slots even with non-default role prompts. Entries are turn-specs, or
;; failure specs (lists whose car is 'collab-fail) that raise a
;; deterministic provider error with recorded attempt accounting. An empty
;; registry (the default) preserves v1.02.06 behavior exactly: marker +
;; "Child task N" addressing, then parent slots.
(define current-request-child-scripts (make-parameter (hasheq)))

;; A failure spec is (list 'collab-fail category message) with category
;; 'rate-limit (429, transient, retried within budget) or 'unavailable
;; (404-shaped, non-transient, single attempt).
(define (collab-failure-spec? entry)
  (and (pair? entry) (symbol? (car entry)) (eq? (car entry) 'collab-fail)))

;; Internal mutable state: remaining script, call records, counters.
(struct prov-state
        (script-box ; box of (listof turn-spec), consumed head-first
         fallback-box ; last turn spec, repeated on exhaustion
         records-box ; box of (listof hash): index t-start t-end wait-ms child-key
         count-box ; box of exact nonnegative integer
         in-tok-box ; box of exact nonnegative integer
         out-tok-box ; box of exact nonnegative integer
         name
         child-scripts ; hash key -> (listof entry), immutable
         child-counts-box)) ; box of hash key -> exact nonnegative integer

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

;; Preview serialization is harness bookkeeping, not provider latency and not
;; q-local reasoning work. Time it at each call boundary and expose it as a
;; separate metric so the q-local attribution can be corrected downstream.
(define (call-previews req response)
  (define t0 (current-inexact-milliseconds))
  (define req-preview (bounded-preview req))
  (define response-preview (bounded-preview response))
  (define ms (- (current-inexact-milliseconds) t0))
  (values req-preview response-preview ms))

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

(define (record-call! st t0 t1 request-preview response-preview [child-key #f] [preview-ms 0.0])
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
                          response-preview
                          'child-key
                          child-key
                          'preview-ms
                          preview-ms)
                  (unbox (prov-state-records-box st)))))

;; Deterministic scripted failure: rate-limit maps to HTTP 429 (transient,
;; retried within the caller's budget); unavailable maps to a 404-shaped
;; auth-category error (non-transient, single attempt). Attempts are visible
;; as provider call records with the failing child-key.
(define (raise-collab-failure! spec)
  (define category (cadr spec))
  (define message
    (if (>= (length spec) 3)
        (caddr spec)
        "scripted collaboration failure"))
  (cond
    [(eq? category 'rate-limit) (raise-provider-error message 'rate-limit 429)]
    [(eq? category 'unavailable) (raise-provider-error message 'auth 404)]
    [else (raise-provider-error message 'server 500)]))

(define (make-scripted-provider script
                                #:name [name "scripted-bench"]
                                #:child-scripts [child-scripts (current-request-child-scripts)])
  (define st
    (prov-state (box script)
                (box (if (null? script)
                         '()
                         (last script)))
                (box '())
                (box 0)
                (box 0)
                (box 0)
                name
                child-scripts
                (box (hasheq))))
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
  ;; v1.02.07 W0: registry entries are (hasheq 'role string-or-#f 'entries
  ;; list). A request is a child request for key K only when its system
  ;; message is child-shaped (the default child marker, or exactly the key's
  ;; pinned role string) AND a user-role message contains K. Parent requests
  ;; replay their own tool-call arguments in assistant messages, so matching
  ;; must never scan assistant messages — otherwise a parent turn after a
  ;; spawn would be hijacked by the registry. Failure specs raise a
  ;; deterministic provider error; call records carry the child-key for
  ;; supervisor/worker accounting. The legacy "Child task N" behavior is
  ;; preserved when no registry key matches.
  (define (first-system-content msgs)
    (for/first ([m (in-list msgs)]
                #:when (and (hash? m) (equal? (hash-ref m 'role #f) "system"))
                #:when (string? (hash-ref m 'content #f)))
      (hash-ref m 'content)))
  (define (user-contains? msgs needle)
    (for/or ([m (in-list msgs)]
             #:when (and (hash? m) (equal? (hash-ref m 'role #f) "user"))
             #:when (string? (hash-ref m 'content #f)))
      (string-contains? (hash-ref m 'content) needle)))
  (define (address-request! req)
    (define rendered (with-output-to-string (lambda () (write req))))
    (define registry (or (prov-state-child-scripts st) (hasheq)))
    (define msgs (model-request-messages req))
    (define sys (first-system-content msgs))
    ;; A pinned role's resolved prompt is child-shaped when the role string
    ;; appears in the system message (the default marker check covers
    ;; unpinned children). Containment is case-insensitive so registered
    ;; role prompts whose capitalization differs from the pin string still
    ;; match; it stays robust to prompt composition (blackboard context,
    ;; skill-content fallbacks).
    (define sys-lower (and sys (string-downcase sys)))
    (define (child-shaped? v)
      (and sys-lower
           (or (string-contains? sys-lower
                                 "you are a focused assistant executing a specific delegated task")
               (and (hash-ref v 'role #f)
                    (string-contains? sys-lower (string-downcase (hash-ref v 'role #f)))))))
    (define registry-key
      (for/first ([(k v) (in-hash registry)]
                  #:when (and (hash? v) (child-shaped? v) (user-contains? msgs k)))
        k))
    (cond
      [registry-key
       (define counts (unbox (prov-state-child-counts-box st)))
       (define n (hash-ref counts registry-key 0))
       (set-box! (prov-state-child-counts-box st) (hash-set counts registry-key (add1 n)))
       (define script (hash-ref (hash-ref registry registry-key (hasheq)) 'entries '()))
       ;; Persistent scripted failure: a declared failure mode fails EVERY
       ;; call for that key, so caller retry budgets exhaust deterministically
       ;; (v1.02.06 precedent: persistent quota ends retry-exhausted).
       (define failure-entry (findf collab-failure-spec? script))
       (define entry
         (cond
           [failure-entry failure-entry]
           [(< n (length script)) (list-ref script n)]
           [else (list (list 'text (format "Worker ~a done." registry-key)))]))
       (values entry registry-key)]
      [(and (string-contains? rendered
                              "You are a focused assistant executing a specific delegated task")
            (regexp-match #rx"Child task ([0-9]+)" rendered))
       =>
       (lambda (m)
         (values (list (list 'text
                             (format "Child ~a done: notes summarize the service API."
                                     (string->number (cadr m)))))
                 (string-append "child-task-" (cadr m))))]
      [else (values (next-spec!) #f)]))
  (define (serve-request! req)
    (define-values (entry child-key) (address-request! req))
    (cond
      [(collab-failure-spec? entry)
       (define t0 (current-inexact-milliseconds))
       (define t1 t0)
       (define-values (req-preview entry-preview preview-ms) (call-previews req entry))
       (record-call! st t0 t1 req-preview entry-preview child-key preview-ms)
       (raise-collab-failure! entry)]
      [else (values entry child-key)]))
  (define impl
    (make-provider
     (lambda () name)
     (lambda () (hasheq 'streaming #t 'token-counting #t))
     (lambda (req)
       (define prefix (unbox (prov-state-count-box st)))
       (define-values (spec child-key) (serve-request! req))
       (define-values (content usage stop) (spec->response spec name prefix))
       (record-usage! st usage)
       (define t0 (current-inexact-milliseconds))
       (define resp (make-model-response content usage name stop))
       (define t1 (current-inexact-milliseconds))
       (define-values (req-preview content-preview preview-ms) (call-previews req content))
       (record-call! st t0 t1 req-preview content-preview child-key preview-ms)
       resp)
     (lambda (req)
       (define prefix (unbox (prov-state-count-box st)))
       (define-values (spec child-key) (serve-request! req))
       (define chunks (spec->chunks spec prefix))
       (record-usage! st (spec-usage spec))
       (define t0 (current-inexact-milliseconds))
       (generator ()
                  (for ([ch (in-list chunks)])
                    (yield ch))
                  (define t1 (current-inexact-milliseconds))
                  (define-values (req-preview chunk-preview preview-ms) (call-previews req chunks))
                  (record-call! st t0 t1 req-preview chunk-preview child-key preview-ms)
                  (yield #f)))))
  (scripted-provider impl st))

(define (provider-call-count sp)
  (unbox (prov-state-count-box (scripted-provider-state sp))))

(define (provider-wait-ms sp)
  (exact->inexact (for/sum ([r
                             (in-list (unbox (prov-state-records-box (scripted-provider-state sp))))])
                           (hash-ref r 'wait-ms))))

(define (provider-preview-ms sp)
  (exact->inexact (for/sum ([r
                             (in-list (unbox (prov-state-records-box (scripted-provider-state sp))))])
                           (hash-ref r 'preview-ms 0.0))))

;; Records newest-first internally; expose oldest-first.
(define (provider-call-records sp)
  (reverse (unbox (prov-state-records-box (scripted-provider-state sp)))))

(define (provider-input-tokens sp)
  (unbox (prov-state-in-tok-box (scripted-provider-state sp))))

(define (provider-output-tokens sp)
  (unbox (prov-state-out-tok-box (scripted-provider-state sp))))

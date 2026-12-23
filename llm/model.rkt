#lang racket/base
;; STABILITY: public

;; llm/model.rkt — normalized model request/response types
;;
;; Provides canonical structs for LLM interactions:
;;   - model-request: messages + tools + settings
;;   - model-response: content parts + usage + model + stop-reason
;;   - stream-chunk: delta-text/delta-tool-call/usage/done?
;;   - tool-call-intent: unified AST for provider tool-call data
;;
;; MIGRATION NOTE (v0.85.1, C2-07):
;; Reverted from #lang typed/racket to #lang racket/base with explicit contracts.
;; Previous TR annotations used `Any` for most fields — zero compile-time safety.
;; Plain contracts provide better runtime guarantees and faster compilation.

(require racket/contract
         racket/match)

;; ============================================================
;; Contracts
;; ============================================================

(define message-list/c (listof hash?))
(define tool-list/c (or/c (listof hash?) #f))
(define settings/c (or/c hash? #f))
(define usage/c (or/c hash? #f))
(define stop-reason/c (or/c symbol? #f))
(define finish-reason/c (or/c string? symbol? #f))

;; ============================================================
;; model-request
;; ============================================================

(struct model-request (messages tools settings) #:transparent)

(define (make-model-request messages tools settings)
  (model-request messages tools settings))

(define (model-request->jsexpr req)
  (define h
    (hasheq 'messages
            (model-request-messages req)
            'settings
            (or (model-request-settings req) (hasheq))))
  (if (model-request-tools req)
      (hash-set h 'tools (model-request-tools req))
      h))

(define (jsexpr->model-request h)
  (define msgs (hash-ref h 'messages #f))
  (unless (list? msgs)
    (error 'jsexpr->model-request "messages must be a list, got: ~a" msgs))
  (define tools (hash-ref h 'tools #f))
  (unless (or (list? tools) (not tools))
    (error 'jsexpr->model-request "tools must be a list or #f, got: ~a" tools))
  (define settings (hash-ref h 'settings #f))
  (unless (or (hash? settings) (not settings))
    (error 'jsexpr->model-request "settings must be a hash or #f, got: ~a" settings))
  (make-model-request msgs tools settings))

;; ============================================================
;; model-response
;; ============================================================

(struct model-response (content usage model stop-reason provenance) #:transparent)

(define (make-model-response content usage model stop-reason #:provenance [provenance #f])
  (model-response content usage model stop-reason provenance))

(define (model-response->jsexpr resp)
  (define base
    (hasheq 'content
            (model-response-content resp)
            'usage
            (or (model-response-usage resp) (hasheq))
            'model
            (model-response-model resp)
            'stopReason
            (let ([sr (model-response-stop-reason resp)])
              (if sr
                  (symbol->string sr)
                  ""))))
  (define prov (model-response-provenance resp))
  (if (and prov (hash? prov) (not (hash-empty? prov)))
      (hash-set base 'provenance prov)
      base))

(define (jsexpr->model-response h)
  (define content (hash-ref h 'content #f))
  (unless (list? content)
    (error 'jsexpr->model-response "content must be a list, got: ~a" content))
  (define model-val (hash-ref h 'model #f))
  (unless (string? model-val)
    (error 'jsexpr->model-response "model must be a string, got: ~a" model-val))
  (make-model-response content
                       (let ([u (hash-ref h 'usage #f)])
                         (if (hash? u)
                             u
                             (hasheq)))
                       model-val
                       (let ([sr (hash-ref h 'stopReason #f)])
                         (if sr
                             (string->symbol sr)
                             #f))
                       #:provenance (hash-ref h 'provenance #f)))

;; ============================================================
;; stream-chunk
;; ============================================================

(struct stream-chunk (delta-text delta-tool-call delta-thinking usage done? finish-reason)
  #:transparent)

;; Preserve the public six-field constructor, match patterns and plain chunks.
;; Transport provenance is separate from usage, including on text-only frames.
(struct attributed-chunk stream-chunk (provenance)
  #:transparent
  #:property prop:custom-write
  (lambda (_ out _mode) (display "#<stream-chunk>" out)))
(provide stream-chunk-provenance)
(define (stream-chunk-provenance c)
  (and (attributed-chunk? c) (attributed-chunk-provenance c)))

;; A single SSE frame may carry multiple indexed tool-call deltas. Keep every
;; delta in wire order without projecting away sibling calls; the plain
;; six-field stream-chunk remains the single-delta shape used by all existing
;; callers, and delta-tool-call is the first delta in the frame.
(struct multi-tool-chunk attributed-chunk (delta-tool-calls)
  #:transparent
  #:property prop:custom-write
  (lambda (_ out _mode) (display "#<stream-chunk>" out)))
(define (stream-chunk-tool-call-deltas c)
  (cond
    [(multi-tool-chunk? c) (multi-tool-chunk-delta-tool-calls c)]
    [(stream-chunk-delta-tool-call c)
     =>
     (lambda (d) (list d))]
    [else '()]))

(define (make-stream-chunk delta-text
                           delta-tool-call
                           usage
                           done?
                           #:delta-thinking [delta-thinking #f]
                           #:finish-reason [finish-reason #f]
                           #:delta-tool-calls [delta-tool-calls #f]
                           #:provenance [provenance #f])
  (when delta-tool-calls
    (unless (and provenance
                 (pair? delta-tool-calls)
                 (andmap hash? delta-tool-calls)
                 (equal? (car delta-tool-calls) delta-tool-call))
      (error 'make-stream-chunk "invalid tool-call delta batch")))
  (if provenance
      (if delta-tool-calls
          (multi-tool-chunk delta-text
                            delta-tool-call
                            delta-thinking
                            usage
                            done?
                            finish-reason
                            provenance
                            delta-tool-calls)
          (attributed-chunk delta-text
                            delta-tool-call
                            delta-thinking
                            usage
                            done?
                            finish-reason
                            provenance))
      (stream-chunk delta-text delta-tool-call delta-thinking usage done? finish-reason)))

;; ============================================================
;; tool-call-intent — unified AST for provider tool-call data
;; ============================================================

(struct tool-call-intent (id name arguments) #:transparent)

(define (make-tool-call-intent id name arguments)
  (tool-call-intent id name arguments))

(define (tool-call-intent->hash tci)
  (hasheq 'type
          "tool-call"
          'id
          (tool-call-intent-id tci)
          'name
          (tool-call-intent-name tci)
          'arguments
          (tool-call-intent-arguments tci)))

(define (hash->tool-call-intent h)
  (define id0 (hash-ref h 'id #f))
  (define name0 (hash-ref h 'name #f))
  (define args0 (hash-ref h 'arguments #f))
  (tool-call-intent (if (string? id0) id0 "")
                    (if (string? name0) name0 "")
                    (if (hash? args0)
                        args0
                        (hasheq))))

;; validate-tool-call-intent! — shared shadow-validation for provider tool-call hashes.
;; Round-trips through tool-call-intent to detect name loss and logs a warning on mismatch.
(define (validate-tool-call-intent! tc-hash provider-name)
  (define tci (hash->tool-call-intent tc-hash))
  (define round-trip (tool-call-intent->hash tci))
  (unless (equal? (hash-ref tc-hash 'name) (hash-ref round-trip 'name))
    (log-warning "tool-call-intent shadow mismatch in ~a: ~a vs ~a"
                 provider-name
                 (hash-ref tc-hash 'name)
                 (hash-ref round-trip 'name))))

;; ============================================================
;; Provide with contracts
;; ============================================================

;; Struct types (predicates + accessors)
;; Struct type model-request (predicate + accessors)
(provide model-request
         model-request?
         model-request-messages
         model-request-tools
         model-request-settings
         ;; Struct type model-response (predicate + accessors)
         model-response
         model-response?
         model-response-content
         model-response-usage
         model-response-model
         model-response-stop-reason
         model-response-provenance
         ;; Struct type stream-chunk (predicate + accessors)
         stream-chunk
         stream-chunk?
         stream-chunk-delta-text
         stream-chunk-delta-tool-call
         stream-chunk-delta-thinking
         stream-chunk-usage
         stream-chunk-done?
         stream-chunk-finish-reason
         stream-chunk-tool-call-deltas
         ;; Struct type tool-call-intent (predicate + accessors)
         tool-call-intent
         tool-call-intent?
         tool-call-intent-id
         tool-call-intent-name
         tool-call-intent-arguments

         ;; Constructors with contracts
         (contract-out [make-model-request (-> message-list/c tool-list/c settings/c model-request?)]
                       [model-request->jsexpr (-> model-request? hash?)]
                       [jsexpr->model-request (-> hash? model-request?)]
                       [make-model-response
                        (->* (message-list/c usage/c string? stop-reason/c)
                             (#:provenance (or/c hash? #f))
                             model-response?)]
                       [model-response->jsexpr (-> model-response? hash?)]
                       [jsexpr->model-response (-> hash? model-response?)]
                       [make-stream-chunk
                        (->* ((or/c string? #f) (or/c hash? #f) (or/c hash? #f) boolean?)
                             (#:delta-thinking (or/c string? #f)
                              #:finish-reason finish-reason/c
                              #:delta-tool-calls (or/c #f (and/c pair? (listof hash?)))
                              #:provenance (or/c hash? #f))
                             stream-chunk?)]
                       [make-tool-call-intent (-> string? string? hash? tool-call-intent?)]
                       [tool-call-intent->hash (-> tool-call-intent? hash?)]
                       [hash->tool-call-intent (-> hash? tool-call-intent?)])
         validate-tool-call-intent!)

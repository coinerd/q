#lang racket/base
;; runtime/memory/conclusion-bridge.rkt — Persist high-value conclusions to memory
;; STABILITY: evolving
;;
;; GAP-10: On session termination, evaluate task conclusions and persist
;; high-value ones (decisions, patterns) as project-scoped memory items.

(require (only-in "types.rkt" memory-item memory-result? memory-result-ok?)
         (only-in "backends/helpers.rkt" current-iso-8601)
         (only-in "protocol.rkt" gen:store-memory!)
         (only-in "../context-assembly/task-conclusion.rkt"
                  task-conclusion
                  task-conclusion-id
                  task-conclusion-text
                  task-conclusion-category
                  task-conclusion-relevance-tags
                  ;; R99a: shared frozen recognizer + provenance classification
                  provenance-kind?))

(provide current-conclusion-to-memory-bridge-enabled
         persist-high-value-conclusions!
         high-value-categories
         ;; R99a: shared no-promotion classifier (recognition-based exclusion)
         high-value-conclusion?)

(define current-conclusion-to-memory-bridge-enabled (make-parameter #f))

;; GAP-L v0.97.12: Excluded 'test-result' — too common for auto-persistence.
;; Facts, decisions, and patterns are high-value enough for project-scoped memory.
(define high-value-categories '(decision pattern fact))

;; R99a (BUG-0099): no-promotion rule. Recognized legacy deterministic
;; fallbacks (frozen tag+auto-id+"[Auto] " signature) and future internal
;; 'provenance records are NEVER promoted to high-value semantic memory.
;; Valid LLM facts are unaffected: only the exact frozen fallback signature is
;; excluded (tag-only or known-prefix alone is insufficient), so ambiguous or
;; LLM-authored records still export.
(define (high-value-conclusion? c)
  (and (memq (task-conclusion-category c) high-value-categories)
       (not (provenance-kind? c))))

;; #10107: only an affirmative backend acknowledgment counts as persisted.
;; The structured memory-result is authoritative; legacy hash-shaped mock
;; results use their 'ok flag, and any other value is a nonthrowing failure.
(define (store-acknowledged? result)
  (cond
    [(memory-result? result) (memory-result-ok? result)]
    [(hash? result) (and (hash-ref result 'ok #f) #t)]
    [else #f]))

;; Returns (listof (cons conclusion-id acknowledged?)) for the high-value
;; conclusions actually attempted, so callers advance dedup only for stores
;; the backend acknowledged (#10107).
(define (persist-high-value-conclusions! conclusions
                                         #:backend backend
                                         #:session-id session-id
                                         #:project-root [project-root "."])
  (when (and (current-conclusion-to-memory-bridge-enabled) backend)
    (for/list ([c (in-list conclusions)]
               #:when (high-value-conclusion? c))
      (define item
        (memory-item (format "conc_~a" (task-conclusion-id c))
                     'semantic
                     'project
                     (task-conclusion-text c)
                     ;; Required metadata: source, session-id, project-root, tags, origin-tool-call-id
                     (hasheq 'source
                             'conclusion-bridge
                             'session-id
                             session-id
                             'project-root
                             project-root
                             'original-conclusion-id
                             (task-conclusion-id c)
                             'category
                             (task-conclusion-category c)
                             'tags
                             (task-conclusion-relevance-tags c)
                             'origin-tool-call-id
                             (format "bridge_~a" (task-conclusion-id c)))
                     ;; Required validity: sensitivity, confidence, supersedes
                     (hasheq 'sensitivity 'public 'confidence 0.8 'supersedes '())
                     (current-iso-8601)
                     (current-iso-8601)))
      (define result (gen:store-memory! backend item))
      (cons (task-conclusion-id c) (store-acknowledged? result)))))

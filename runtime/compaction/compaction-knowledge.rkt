#lang racket/base
;; runtime/compaction/compaction-knowledge.rkt — v1.02.08 W3 (#10220)
;;
;; Feature-gated bridges that keep task knowledge through compaction and
;; memory staleness. Both are pure: callers own persistence, budgets and
;; observe/inject separation. No new format, no new budget, no second owner.

(require racket/dict
         racket/list
         racket/string
         "../context-assembly/summary-entities.rkt"
         "../memory/types.rkt"
         (only-in "../memory/hybrid-recall.rkt" parse-iso-8601)
         "../task-memory/workspace-revision.rkt"
         (only-in "../settings-query.rkt" v103-session-flag))

(provide entity-preservation-enabled?
         memory-staleness-filter-enabled?
         preserve-summary-entities
         filter-stale-memory-items)

(define (flag? cfg key)
  (and cfg
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (eq? #t (v103-session-flag cfg key)))))

(define (entity-preservation-enabled? cfg)
  (flag? cfg 'compaction-entity-preservation-enabled?))

(define (memory-staleness-filter-enabled? cfg)
  (flag? cfg 'memory-staleness-filter-enabled?))

;; Append only entities the structured summarizer dropped. Owned paths and
;; definitions come from the existing entity extractor; the appendix uses the
;; existing renderer so format and budget behavior stay unchanged.
(define (preserve-summary-entities summary-text messages)
  (define entities (extract-key-entities messages))
  (define missing (check-entity-preservation entities summary-text))
  (string-append summary-text (entity-preservation-appendix missing)))

;; Exclude expired, sensitive and superseded items. When a workspace revision
;; is supplied, also exclude items whose observed artifact generation is
;; stale. Scope isolation remains the caller's existing policy.
(define (filter-stale-memory-items items workspace-revision now-seconds)
  ;; Keep the superseder, drop the item it names in `supersedes`.
  (define fresh
    (filter (lambda (i) (not (stale-memory-item? i workspace-revision now-seconds))) items))
  (define superseded-ids
    (for*/list ([item (in-list fresh)]
                [v (in-list (let ([v (hash-ref (memory-item-validity item) 'supersedes #f)])
                              (cond
                                [(list? v) v]
                                [v (list v)]
                                [else '()])))])
      v))
  (for/list ([item (in-list fresh)]
             #:when (not (member (memory-item-id item) superseded-ids)))
    item))

(define (stale-memory-item? item revision now-seconds)
  (define validity (memory-item-validity item))
  (define metadata (memory-item-metadata item))
  (define expires (hash-ref validity 'expires-at #f))
  (define sensitive (hash-ref validity 'sensitivity #f))
  (define path (and (hash? metadata) (hash-ref metadata 'path #f)))
  (define observed (and (hash? metadata) (hash-ref metadata 'observed-generation #f)))
  (or (and (string? expires)
           (let ([sec (with-handlers ([exn:fail? (lambda (_) #f)])
                        (parse-iso-8601 expires))])
             (and sec (<= sec now-seconds))))
      (and sensitive
           (memq (if (symbol? sensitive)
                     sensitive
                     (string->symbol (format "~a" sensitive)))
                 '(secret sensitive private confidential)))
      (and revision
           path
           (string? path)
           (integer? observed)
           (workspace-revision-stale? revision path observed))))

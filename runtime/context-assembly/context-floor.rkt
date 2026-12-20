#lang racket/base

;; runtime/context-assembly/context-floor.rkt — Core tiered context building
;; v0.76.0 W2: Extracted from serialization.rkt

(require racket/contract
         racket/list
         racket/match
         racket/string
         (only-in "../../util/content/content-parts.rkt" make-text-part)
         (only-in "../../util/message/message.rkt"
                  message
                  message?
                  message-id
                  message-parent-id
                  message-kind
                  message-role
                  message-content
                  message-meta-safe
                  make-message)
         (only-in "../../util/content/content-parts.rkt" text-part text-part? text-part-text)
         (only-in "../../util/hook-types.rkt" hook-result-action hook-result-payload))

(provide tiered-context
         tiered-context?
         tiered-context-tier-a
         tiered-context-tier-b
         tiered-context-tier-c
         make-tiered-context/ordered
         tiered-context-cache
         tiered-context-cache?
         tiered-context-cache-source
         tiered-context-cache-tier-b-count
         tiered-context-cache-tier-c-count
         tiered-context-cache-ws-messages
         tiered-context-cache-compaction?
         tiered-context-cache-tc
         tiered-context-cache-unpinned-prefix
         unpinned-source-prefix
         same-message-list?
         extend-tiered-context
         build-tiered-context
         tiered-context->message-list
         build-tiered-context-with-hooks
         compute-dynamic-tier-b-count
         context-assembly-payload
         context-assembly-payload?
         context-assembly-payload-tier-a-messages
         context-assembly-payload-tier-b-messages
         context-assembly-payload-tier-c-messages
         context-assembly-payload-max-tokens
         context-assembly-payload-metadata
         payload->tiered-context
         tiered-context->payload
         gsd-progress-message?
         tiered-context-with-tier-a)

;; Default tier boundaries
(define DEFAULT-TIER-B-COUNT 20)
(define DEFAULT-TIER-C-COUNT 4)

;; v0.45.6 (SAL-03): Dynamic Tier C sizing
(define (compute-tier-c-count total-messages)
  (min 12 (max 4 (quotient total-messages 50))))

(provide (contract-out [compute-tier-c-count
                        (-> exact-nonnegative-integer? exact-nonnegative-integer?)]))

;; v0.28.21 W4: Dynamic Tier-B sizing
(define (compute-dynamic-tier-b-count total-messages)
  (min 50 (max 20 (quotient total-messages 10))))

;; Context assembly hook payload
(struct context-assembly-payload (tier-a-messages tier-b-messages tier-c-messages max-tokens metadata)
  #:transparent)

;; Retention tier and provider protocol order are independent concerns. Keep
;; ordering metadata out of the public three-field struct so constructor and
;; match compatibility remain unchanged.
(struct tiered-context (tier-a tier-b tier-c) #:transparent)

(define provider-order-by-context (make-weak-hasheq))
(define PROVIDER-ORDER-METADATA-KEY 'q:provider-message-order)

(define (tiered-context-ordered tc)
  (hash-ref provider-order-by-context tc #f))

(define (make-tiered-context/ordered tier-a tier-b tier-c ordered)
  (define tc (tiered-context tier-a tier-b tier-c))
  (hash-set! provider-order-by-context tc ordered)
  tc)

(define (message-key m)
  (if (message? m)
      (message-id m)
      m))

(define (deduplicate/messages messages)
  (define seen (make-hash))
  (for/list ([m (in-list messages)]
             #:unless (hash-ref seen (message-key m) #f)
             #:do [(hash-set! seen (message-key m) #t)])
    m))

(define deduplicate/identity deduplicate/messages)

;; Retention tiers may classify messages out of chronology. Reconstruct selected
;; persisted messages in source order, then add genuinely injected records once.
(define (provider-ordered-messages source tier-a tier-b tier-c)
  (define selected (deduplicate/messages (append tier-a tier-b tier-c)))
  (define selected-keys (make-hash))
  (for ([m (in-list selected)])
    (hash-set! selected-keys (message-key m) #t))
  ;; One pass over source builds both the membership map needed for injected
  ;; records and the selected, deduplicated source-order prefix. The previous
  ;; two independent full-source walks were pure redundant work.
  (define source-keys (make-hash))
  (define from-source-seen (make-hash))
  (define from-source-rev '())
  (for ([m (in-list source)])
    (define key (message-key m))
    (hash-set! source-keys key #t)
    (when (and (hash-ref selected-keys key #f) (not (hash-ref from-source-seen key #f)))
      (hash-set! from-source-seen key #t)
      (set! from-source-rev (cons m from-source-rev))))
  (define from-source (reverse from-source-rev))
  (define injected
    (for/list ([m (in-list selected)]
               #:unless (hash-ref source-keys (message-key m) #f)
               ;; A standalone tool result has no assistant tool-call pair and
               ;; is invalid provider protocol. Working-set tool records that
               ;; belong to history are already retained through from-source.
               #:unless (and (message? m) (eq? (message-role m) 'tool)))
      m))
  (define-values (leading-system conversation)
    (splitf-at from-source (lambda (m) (eq? (message-kind m) 'system-instruction))))
  (append leading-system injected conversation))

(define (payload->tiered-context payload)
  (define tc
    (tiered-context (context-assembly-payload-tier-a-messages payload)
                    (context-assembly-payload-tier-b-messages payload)
                    (context-assembly-payload-tier-c-messages payload)))
  (define original-ordered
    (hash-ref (context-assembly-payload-metadata payload) PROVIDER-ORDER-METADATA-KEY #f))
  (when original-ordered
    ;; Hooks may add, remove, or reclassify tier records. Reconcile amended
    ;; membership against the original protocol order.
    (hash-set! provider-order-by-context
               tc
               (provider-ordered-messages original-ordered
                                          (tiered-context-tier-a tc)
                                          (tiered-context-tier-b tc)
                                          (tiered-context-tier-c tc))))
  tc)

(define (tiered-context->payload tc max-tokens [metadata (hasheq)])
  (define ordered (tiered-context-ordered tc))
  (context-assembly-payload (tiered-context-tier-a tc)
                            (tiered-context-tier-b tc)
                            (tiered-context-tier-c tc)
                            max-tokens
                            (if ordered
                                (hash-set metadata PROVIDER-ORDER-METADATA-KEY ordered)
                                metadata)))

;; v1.02.02 W1: the progress pattern is immutable; compile it once instead of
;; once per message. The pattern and predicate decision order are unchanged.
(define gsd-progress-pattern
  (regexp (string-append "wave [0-9]+ (marked complete|is complete|done)"
                         "|PLAN\\.md.*(updated|created|written)"
                         "|STATE\\.md.*(updated|created|written)"
                         "|HANDOFF\\.json.*(written|updated)"
                         "|milestone.*complete"
                         "|review.*(APPROVED|REQUEST_CHANGES)")))

;; gsd-progress-message? : message? -> boolean?
;; Detects messages that should be pinned to tier-a (GSD progress indicators).
(define (gsd-progress-message? m)
  (or (hash-ref (message-meta-safe m) 'gsd-pin #f)
      (hash-ref (message-meta-safe m) 'gsd-execution-instruction #f)
      (and (memq (message-role m) '(tool assistant))
           (let ([txt (string-join (for/list ([part (message-content m)]
                                              #:when (text-part? part))
                                     (text-part-text part)))])
             (and (non-empty-string? txt) (regexp-match? gsd-progress-pattern txt))))))

;; build-tiered-context : (listof message?) -> tiered-context?
;; Partitions messages into three tiers:
;;   tier-a: system instructions, pinned user messages, GSD progress, compaction summaries, working-set
;;   tier-b: recent regular messages (sliding window)
;;   tier-c: oldest regular messages (sliding window)
(define (build-tiered-context messages
                              #:tier-b-count [tier-b-count #f]
                              #:tier-c-count [tier-c-count DEFAULT-TIER-C-COUNT]
                              #:working-set-messages [ws-messages '()]
                              #:trace [trace-cb #f])
  (when trace-cb
    (trace-cb 'start (hasheq 'total (length messages))))
  (define-values (compaction-summaries regular-msgs)
    (partition (lambda (m) (eq? (message-kind m) 'compaction-summary)) messages))
  (cond
    [(pair? compaction-summaries)
     ;; Compaction already bounded this context. Preserve its protocol order
     ;; exactly: summary, verbatim kept window, then the new user prompt.
     (define ordered (provider-ordered-messages messages messages '() ws-messages))
     (when trace-cb
       (trace-cb
        'partition
        (hasheq 'tier-a (length ordered) 'tier-b 0 'tier-c 0 'gsd-pinned 0 'compaction-ordered? #t)))
     (define unique-ordered (deduplicate/identity ordered))
     (make-tiered-context/ordered unique-ordered '() '() unique-ordered)]
    [else
     (define-values (gsd-pinned regular) (partition gsd-progress-message? regular-msgs))
     ;; A protected tool result is not a valid provider record by itself.
     ;; Preserve assistant parents for both GSD-pinned and working-set results.
     (define protected-tool-results (deduplicate/messages (append gsd-pinned ws-messages)))
     (define protected-parent-ids
       (for/list ([m (in-list protected-tool-results)]
                  #:when (and (eq? (message-role m) 'tool) (message-parent-id m)))
         (message-parent-id m)))
     (define-values (protected-parents regular-without-protected-parents)
       (partition (lambda (m) (member (message-id m) protected-parent-ids)) regular))
     (define-values (sys-protected unpinned-raw)
       (partition (lambda (m) (eq? (message-kind m) 'system-instruction))
                  regular-without-protected-parents))
     ;; UNIVERSAL PINNING: Pin ALL user messages to Tier A, not just the first.
     (define-values (pinned-user unpinned)
       (partition (lambda (m) (eq? (message-role m) 'user)) unpinned-raw))
     (define total (length unpinned))
     (define effective-tier-b (or tier-b-count (compute-dynamic-tier-b-count total)))
     (define effective-tier-c
       (if (= tier-c-count DEFAULT-TIER-C-COUNT)
           (compute-tier-c-count total)
           tier-c-count))
     (define tier-c-size (min effective-tier-c total))
     (define tier-c
       (if (> tier-c-size 0)
           (take-right unpinned tier-c-size)
           '()))
     (define remaining-after-c
       (if (> tier-c-size 0)
           (drop-right unpinned tier-c-size)
           unpinned))
     (define remaining-count (length remaining-after-c))
     (define tier-b-size (min effective-tier-b remaining-count))
     (define tier-b
       (if (> tier-b-size 0)
           (take-right remaining-after-c tier-b-size)
           '()))
     (define tier-a (append sys-protected pinned-user protected-parents gsd-pinned ws-messages))
     (when trace-cb
       (trace-cb 'partition
                 (hasheq 'tier-a
                         (length tier-a)
                         'tier-b
                         (length tier-b)
                         'tier-c
                         (length tier-c)
                         'gsd-pinned
                         (length gsd-pinned))))
     (make-tiered-context/ordered tier-a
                                  tier-b
                                  tier-c
                                  (provider-ordered-messages messages tier-a tier-b tier-c))]))

;; v1.02.04 W2: cache metadata for a tiered context built from `source`.
;; `extend-tiered-context` can reuse the expensive partitions when `source` is a
;; strict prefix of a later history and all non-history inputs are unchanged.
(struct tiered-context-cache
        (source tier-b-count tier-c-count ws-messages compaction? tc unpinned-prefix)
  #:transparent)

;; v1.03.08 W2: session histories are append-only lists of the same immutable
;; message structs, so `eq?` is the common case and `message-id` equality is the
;; compatibility fallback for callers that rebuild message structs.
(define (same-message? a b)
  (or (eq? a b) (equal? (message-id a) (message-id b))))

(define (same-message-list? a b)
  (and (= (length a) (length b))
       (let loop ([a a]
                  [b b])
         (cond
           [(null? a) #t]
           [(same-message? (car a) (car b)) (loop (cdr a) (cdr b))]
           [else #f]))))

(define (prefix-messages? prefix full)
  (let loop ([p prefix]
             [f full])
    (cond
      [(null? p) #t]
      [(null? f) #f]
      [(same-message? (car p) (car f)) (loop (cdr p) (cdr f))]
      [else #f])))

(define (tail-after-prefix prefix full)
  (let loop ([p prefix]
             [f full])
    (if (null? p)
        f
        (loop (cdr p) (cdr f)))))

;; Compute the non-pinned part of a cached source once, when the cache is
;; created, instead of re-filtering the whole prefix on every incremental hit.
;; `selected-ws` is included because working-set records are pinned in Tier A
;; but remain regular-pool records in the full builder.
(define (unpinned-source-prefix source tc selected-ws)
  (define cached-gsd
    (remove-duplicates (filter gsd-progress-message? (tiered-context-tier-a tc)) #:key message-id))
  (define selected-keys
    (for/hash ([m (in-list
                   (append (tiered-context-tier-b tc) (tiered-context-tier-c tc) cached-gsd))])
      (values (message-key m) #t)))
  (for/list ([m (in-list source)]
             #:unless (hash-ref selected-keys (message-key m) #f))
    m))

(define (extend-tiered-context cache
                               tail
                               #:tier-b-count [tier-b-count #f]
                               #:tier-c-count [tier-c-count DEFAULT-TIER-C-COUNT]
                               #:ws-messages [ws-messages #f])
  (define source (tiered-context-cache-source cache))
  (define cached-ws (tiered-context-cache-ws-messages cache))
  (define selected-ws (or ws-messages cached-ws))
  (cond
    [(or (tiered-context-cache-compaction? cache)
         (not (eq? tier-b-count (tiered-context-cache-tier-b-count cache)))
         (not (eq? tier-c-count (tiered-context-cache-tier-c-count cache)))
         (not (same-message-list? cached-ws selected-ws))
         (findf (lambda (m) (eq? (message-kind m) 'compaction-summary)) tail))
     #f]
    [else
     (define tc (tiered-context-cache-tc cache))
     (define tier-a (tiered-context-tier-a tc))
     (define tier-b (tiered-context-tier-b tc))
     (define tier-c (tiered-context-tier-c tc))
     ;; Tier A may carry a GSD-positive working-set record twice (GSD pin +
     ;; working-set pin). Collapse that duplicate here; the separate ws pin is
     ;; retained below, matching the full builder's Tier A exactly.
     (define cached-gsd (remove-duplicates (filter gsd-progress-message? tier-a) #:key message-id))
     ;; Tier A also contains cheaply reclassifiable protected/user/system
     ;; messages. Only GSD pins and working-set messages must be carried over
     ;; verbatim; the rest re-enter the ordinary partition from `source`.
     ;; Working-set records remain in the regular pool in the full builder;
     ;; they are additionally pinned in Tier A. Removing them here would
     ;; change dynamic tier counts and drop provider-visible records.
     (define unpinned-prefix
       (or (tiered-context-cache-unpinned-prefix cache)
           (unpinned-source-prefix source tc selected-ws)))
     (define cached-regular (append unpinned-prefix tier-b tier-c))
     (define-values (_tail-compaction tail-regular)
       (partition (lambda (m) (eq? (message-kind m) 'compaction-summary)) tail))
     (define-values (tail-gsd tail-regular-2) (partition gsd-progress-message? tail-regular))
     (define combined-gsd (append cached-gsd tail-gsd))
     (define combined-regular (append cached-regular tail-regular-2))
     (define protected-tool-results (deduplicate/messages (append combined-gsd selected-ws)))
     (define protected-parent-ids
       (for/list ([m (in-list protected-tool-results)]
                  #:when (and (eq? (message-role m) 'tool) (message-parent-id m)))
         (message-parent-id m)))
     (define-values (protected-parents regular-without-parents)
       (partition (lambda (m) (member (message-id m) protected-parent-ids)) combined-regular))
     (define-values (sys-protected unpinned-raw)
       (partition (lambda (m) (eq? (message-kind m) 'system-instruction)) regular-without-parents))
     (define-values (pinned-user unpinned)
       (partition (lambda (m) (eq? (message-role m) 'user)) unpinned-raw))
     (define total (length unpinned))
     (define effective-tier-b (or tier-b-count (compute-dynamic-tier-b-count total)))
     (define effective-tier-c
       (if (= tier-c-count DEFAULT-TIER-C-COUNT)
           (compute-tier-c-count total)
           tier-c-count))
     (define tier-c-size (min effective-tier-c total))
     (define new-tier-c
       (if (> tier-c-size 0)
           (take-right unpinned tier-c-size)
           '()))
     (define remaining-after-c
       (if (> tier-c-size 0)
           (drop-right unpinned tier-c-size)
           unpinned))
     (define tier-b-size (min effective-tier-b (length remaining-after-c)))
     (define new-tier-b
       (if (> tier-b-size 0)
           (take-right remaining-after-c tier-b-size)
           '()))
     (define new-tier-a (append sys-protected pinned-user protected-parents combined-gsd selected-ws))
     (define full-history (append source tail))
     (make-tiered-context/ordered
      new-tier-a
      new-tier-b
      new-tier-c
      (provider-ordered-messages full-history new-tier-a new-tier-b new-tier-c))]))

;; build-tiered-context-with-hooks : variant with hook dispatch
(define (build-tiered-context-with-hooks messages
                                         #:hook-dispatcher [hook-dispatcher #f]
                                         #:tier-b-count [tier-b-count #f]
                                         #:tier-c-count [tier-c-count DEFAULT-TIER-C-COUNT]
                                         #:max-tokens [max-tokens 8192]
                                         #:working-set-messages [ws-messages '()])
  (define base-context
    (build-tiered-context messages
                          #:tier-b-count tier-b-count
                          #:tier-c-count tier-c-count
                          #:working-set-messages ws-messages))
  (define effective-tier-b (or tier-b-count (compute-dynamic-tier-b-count (length messages))))
  (define payload
    (tiered-context->payload base-context
                             max-tokens
                             (hasheq 'tier-b-count
                                     effective-tier-b
                                     'tier-c-count
                                     tier-c-count
                                     'total-messages
                                     (length messages))))
  (if hook-dispatcher
      (let ([result (hook-dispatcher 'context-assembly payload)])
        (match (hook-result-action result)
          ['block
           (define reason (hook-result-payload result))
           (raise (exn:fail (format "Context assembly blocked by hook: ~a"
                                    (if reason reason "no reason given"))
                            (current-continuation-marks)))]
          ['amend
           (define amended-payload (hook-result-payload result))
           (values (payload->tiered-context amended-payload) result)]
          ['pass (values base-context result)]
          [_ (values base-context result)]))
      (values base-context #f)))

(define (tiered-context->message-list tc)
  (or (tiered-context-ordered tc)
      (append (tiered-context-tier-a tc) (tiered-context-tier-b tc) (tiered-context-tier-c tc))))

;; Replace Tier A while preserving the base context's provider chronology.
;; Newly injected state/system records are prepended once; retained records keep
;; their original position from the base context.
(define (tiered-context-with-tier-a tc new-tier-a)
  (define base-ordered (tiered-context->message-list tc))
  (define base-keys
    (for/hash ([m (in-list base-ordered)])
      (values (message-key m) #t)))
  (define injected
    (for/list ([m (in-list (deduplicate/messages new-tier-a))]
               #:unless (hash-ref base-keys (message-key m) #f))
      m))
  (make-tiered-context/ordered new-tier-a
                               (tiered-context-tier-b tc)
                               (tiered-context-tier-c tc)
                               (append injected base-ordered)))

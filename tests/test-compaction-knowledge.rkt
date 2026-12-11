#lang racket
;; @covers runtime/compaction/compaction-knowledge.rkt
;; @speed fast  ;; @suite default
;; @boundary unit
;; v1.02.08 W3 (#10220): entity preservation and task-aware staleness.

(require rackunit
         "../runtime/compaction/compaction-knowledge.rkt"
         "../runtime/memory/types.rkt"
         (only-in "../runtime/compaction/compactor.rkt"
                  compact-history
                  compaction-result->message-list)
         (only-in "../util/message/message.rkt" make-message message-content)
         (only-in "../util/content/content-parts.rkt" make-text-part text-part-text))

(define (make-text-message text)
  (make-message (format "msg-~a" text)
                #f
                'user
                'user-message
                (list (make-text-part text))
                0
                (hasheq)))

(define (make-test-memory id validity)
  (memory-item id
               'semantic
               'session
               (format "content ~a" id)
               (hasheq)
               validity
               "2024-01-01T00:00:00Z"
               "2024-01-01T00:00:00Z"))

(test-case "entity preservation appends only missing owned paths"
  (define messages
    (list (make-text-message "Edit runtime/compaction/compactor.rkt and runtime/memory/policy.rkt")))
  (define summary "Summary mentions runtime/memory/policy.rkt only.")
  (define preserved (preserve-summary-entities summary messages))
  (check-true (string-contains? preserved "runtime/compaction/compactor.rkt"))
  (check-true (string-contains? preserved "Key Entities Referenced"))
  (check-equal?
   (preserve-summary-entities "all: runtime/compaction/compactor.rkt runtime/memory/policy.rkt"
                              messages)
   "all: runtime/compaction/compactor.rkt runtime/memory/policy.rkt"))

(test-case "gates default off"
  (check-false (entity-preservation-enabled? '()))
  (check-false (memory-staleness-filter-enabled? '()))
  (check-true (entity-preservation-enabled? (hasheq 'compaction-entity-preservation-enabled? #t))))

(test-case "live compaction preserves entities only when opted in"
  (define messages
    (for/list ([i (in-range 12)])
      (make-message (format "m-~a" i)
                    #f
                    'user
                    'user-message
                    (list (make-text-part (format "turn ~a: edit runtime/compaction/compactor.rkt"
                                                  i)))
                    i
                    (hasheq))))
  (define (summary-of r)
    (define sm (car (message-content (car (compaction-result->message-list r)))))
    (if (string? sm)
        sm
        (text-part-text sm)))
  (define on (summary-of (compact-history messages #:preserve-entities? #t)))
  (define off (summary-of (compact-history messages)))
  (check-true (string-contains? on "runtime/compaction/compactor.rkt"))
  (check-false (string-contains? off "Key Entities Referenced")))

(test-case "staleness filter drops expired, sensitive and superseded items"
  (define items
    (list (make-test-memory "expired" (hasheq 'expires-at "2000-01-01T00:00:00Z"))
          (make-test-memory "sensitive" (hasheq 'sensitivity 'secret))
          (make-test-memory "old" (hasheq))
          (make-test-memory "new" (hasheq 'supersedes "old"))))
  (check-equal? (map memory-item-id (filter-stale-memory-items items #f (current-seconds))) '("new")))

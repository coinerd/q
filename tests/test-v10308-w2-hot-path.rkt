#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; v1.03.08 W2: incremental context assembly must keep the non-pinned source
;; prefix available on the cache so growing histories do not rescan the whole
;; prefix on every turn.

(require rackunit
         racket/list
         (only-in "../runtime/context-assembly/context-floor.rkt"
                  tiered-context-cache
                  tiered-context-cache-unpinned-prefix
                  unpinned-source-prefix
                  extend-tiered-context
                  build-tiered-context
                  tiered-context->message-list)
         (only-in "../runtime/context-assembly/turn-context.rkt" assemble-context/pure)
         (only-in "../runtime/session/session-config.rkt" hash->session-config)
         (only-in "../util/message/message.rkt"
                  make-message
                  message-id
                  message-role
                  message-kind
                  message-content)
         (only-in "../util/content/content-parts.rkt" make-text-part text-part? text-part-text)
         (only-in "../util/version.rkt" q-version))

(define (msg id role kind parts [parent-id #f])
  (make-message id parent-id role kind parts 0 (hasheq)))

(define (text-message id text [role 'user])
  (msg id role 'message (list (make-text-part text))))

(define cfg-hash (hash 'tier-b-count 20 'tier-c-count 4 'max-tokens 100000 'working-set #f))

(define cfg (hash->session-config cfg-hash))

(define (message-ids tc)
  (map message-id (tiered-context->message-list tc)))

(define base-history
  (append (list (text-message "u1" "first user turn"))
          (for/list ([i (in-range 30)])
            (text-message (format "f~a" i) (format "filler ~a" i)))
          (list (text-message "a1" "first assistant turn" 'assistant))))

(define tail-history
  (for/list ([i (in-range 10)])
    (text-message (format "t~a" i) (format "tail ~a" i) 'assistant)))

(module+ test
  (test-case "cached unpinned prefix is populated from the tiered context"
    (define-values (_messages _hook tc) (assemble-context/pure base-history cfg))
    (define prefix (unpinned-source-prefix base-history tc '()))
    (check-true (pair? prefix))
    (define cache (tiered-context-cache base-history 20 4 '() #f tc prefix))
    (check-equal? (map message-id (tiered-context-cache-unpinned-prefix cache))
                  (map message-id prefix)))

  (test-case "precomputed prefix yields the same incremental context as full build"
    (define-values (_messages _hook tc) (assemble-context/pure base-history cfg))
    (define prefix (unpinned-source-prefix base-history tc '()))
    (define cache (tiered-context-cache base-history 20 4 '() #f tc prefix))
    (define extended (extend-tiered-context cache tail-history #:tier-b-count 20 #:tier-c-count 4))
    (check-true (and extended #t))
    (define expected
      (build-tiered-context (append base-history tail-history) #:tier-b-count 20 #:tier-c-count 4))
    (check-equal? (message-ids extended) (message-ids expected)))

  (test-case "session cache stays identical across a large appended history"
    (define session (box 'w2-session))
    (define large-base
      (for/list ([i (in-range 200)])
        (text-message (format "b~a" i) (format "base ~a" i))))
    (define large-tail
      (for/list ([i (in-range 50)])
        (text-message (format "x~a" i) (format "extra ~a" i) 'assistant)))
    (define-values (first _first-hook _first-tc)
      (assemble-context/pure large-base cfg #:session session))
    (define grown-history (append large-base large-tail))
    (define-values (cached-messages _cached-hook _cached-tc)
      (assemble-context/pure grown-history cfg #:session session))
    (define-values (fresh-messages _fresh-hook _fresh-tc) (assemble-context/pure grown-history cfg))
    (check-equal? (map message-id cached-messages) (map message-id fresh-messages))
    (define-values (fresh-base-messages _fresh-base-hook _fresh-base-tc)
      (assemble-context/pure large-base cfg #:session #f))
    (check-equal? (map message-id first) (map message-id fresh-base-messages))))

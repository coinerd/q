#lang racket

;; @covers runtime/session-index/mutations.rkt
;; @speed fast
;; @suite default
;; @boundary unit
;; v1.02.02 W3 — linear index folds preserve parent inference, child order and bytes.

(require rackunit
         racket/file
         racket/port
         json
         "../runtime/session-index.rkt"
         "../runtime/session-index/schema.rkt"
         "../runtime/session/session-store.rkt"
         "../util/content/content-parts.rkt"
         "../util/message/message.rkt")

(define (msg id parent role text [kind 'message])
  (make-message id parent role kind (list (make-text-part text)) 0 (hasheq)))

(define (message-jsexprs messages)
  (map message->jsexpr messages))

(define (sidecar-bytes path)
  (call-with-input-file path port->bytes))

(test-case "v10202-w3: parent-less inference uses the previous original message"
  (define tmp (make-temporary-file "v10202-w3-parentless-~a" 'directory))
  (define log-path (build-path tmp "session.jsonl"))
  (define idx-path (build-path tmp "session.index"))
  (define messages
    (list (msg "info" #f 'assistant "session start" 'session-info)
          (msg "a" #f 'user "first")
          (msg "b" #f 'assistant "second")))
  (define idx (build-index-from-messages! messages idx-path))
  (check-equal? (message-parent-id (hash-ref (session-index-by-id idx) "a")) "info")
  (check-equal? (message-parent-id (hash-ref (session-index-by-id idx) "b")) "a")
  (check-equal? (map message-id (hash-ref (session-index-children idx) "info")) (list "a"))
  (check-equal? (map message-id (hash-ref (session-index-children idx) "a")) (list "b"))
  (check-equal? (map message-id (vector->list (session-index-entry-order idx))) (list "info" "a" "b"))
  (define bytes-on-build (sidecar-bytes idx-path))
  (append-entries! log-path messages)
  (define rebuilt (build-index! log-path idx-path))
  (check-equal? (sidecar-bytes idx-path) bytes-on-build)
  (check-equal? (message-jsexprs (vector->list (session-index-entry-order rebuilt)))
                (message-jsexprs (vector->list (session-index-entry-order idx))))
  (delete-directory/files tmp))

(test-case "v10202-w3: explicit multi-child order and load-index are preserved"
  (define tmp (make-temporary-file "v10202-w3-children-~a" 'directory))
  (define idx-path (build-path tmp "session.index"))
  (define messages
    (list* (msg "root" #f 'user "root")
           (for/list ([i (in-range 24)])
             (msg (format "c~a" i) "root" (if (even? i) 'user 'assistant) (format "child ~a" i)))))
  (define idx (build-index-from-messages! messages idx-path))
  (check-equal? (map message-id (hash-ref (session-index-children idx) "root"))
                (for/list ([i (in-range 24)])
                  (format "c~a" i)))
  (define loaded (load-index idx-path))
  (check-equal? (map message-id (hash-ref (session-index-children loaded) "root"))
                (for/list ([i (in-range 24)])
                  (format "c~a" i)))
  (check-equal? (message-jsexprs (vector->list (session-index-entry-order loaded)))
                (message-jsexprs (vector->list (session-index-entry-order idx))))
  (check-equal? (bytes->string/utf-8 (sidecar-bytes idx-path))
                (with-output-to-string
                 (lambda ()
                   (define header (hasheq 'type "index-header" 'count (length messages)))
                   (for ([entry (in-list (cons header (message-jsexprs messages)))])
                     (write-json entry)
                     (newline)))))
  (delete-directory/files tmp))

(test-case "v10202-w3: 1000-entry parent-less smoke stays linear and ordered"
  (define tmp (make-temporary-file "v10202-w3-smoke-~a" 'directory))
  (define log-path (build-path tmp "session.jsonl"))
  (define idx-path (build-path tmp "session.index"))
  (define messages
    (for/list ([i (in-range 1000)])
      (msg (format "s~a" i) #f (if (even? i) 'user 'assistant) (format "entry ~a" i))))
  (append-entries! log-path messages)
  (define idx (build-index! log-path idx-path))
  (check-equal? (vector-length (session-index-entry-order idx)) 1000)
  (check-equal? (message-parent-id (hash-ref (session-index-by-id idx) "s999")) "s998")
  (check-equal? (length (hash-ref (session-index-children idx) "s0")) 1)
  (check-equal? (car (hash-ref (session-index-children idx) "s998"))
                (hash-ref (session-index-by-id idx) "s999"))
  (delete-directory/files tmp))

(test-case "v10202-w3: serialization failure preserves existing sidecar bytes"
  (define tmp (make-temporary-file "v10202-w3-failure-~a" 'directory))
  (define idx-path (build-path tmp "session.index"))
  (call-with-output-file idx-path
                         (lambda (out) (display "sentinel" out))
                         #:mode 'text
                         #:exists 'truncate)
  (define before (sidecar-bytes idx-path))
  (define bad-message
    (make-message "bad"
                  #f
                  'user
                  'message
                  (list (make-text-part "x"))
                  0
                  (hasheq 'not-json (vector 1))))
  (check-exn exn:fail? (lambda () (build-index-from-messages! (list bad-message) idx-path)))
  (check-equal? (sidecar-bytes idx-path) before)
  (check-equal? (map path->string (directory-list tmp)) (list "session.index"))
  (delete-directory/files tmp))

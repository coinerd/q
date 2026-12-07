#lang racket

;; tests/test-session-index-decode-reuse.rkt — v1.02 milestone W2-A (#10152).
;;
;; Pins the decode-reuse contract: building the session index from
;; already-decoded messages (build-index-from-messages!) produces an index
;; identical to the path-based build-index!, which decodes internally.
;; The lifecycle resume path relies on this equivalence to decode the
;; durable log once and share it between index construction and the
;; history pre-load.

(require rackunit
         racket/file
         (only-in "../util/message/message.rkt" make-message)
         (only-in "../util/content/content-parts.rkt" make-text-part)
         (only-in "../runtime/session/session-store.rkt" append-entry! load-session-log)
         (only-in "../runtime/session-index.rkt"
                  build-index!
                  build-index-from-messages!
                  session-index-by-id
                  session-index-children
                  session-index-entry-order))

(define tmp-root (make-temporary-file "q-decode-reuse-~a" 'directory))

(define (make-log! n)
  (define log-path (build-path tmp-root (format "log-~a.jsonl" n)))
  (for ([i (in-range n)])
    (append-entry! log-path
                   (make-message (format "m~a" i)
                                 (and (> i 0) (format "m~a" (- i 1)))
                                 (if (even? i) 'user 'assistant)
                                 'message
                                 (list (make-text-part (format "entry ~a" i)))
                                 i
                                 (hasheq))))
  log-path)

(define (index-shape idx)
  ;; Compare the meaningful index content (by-id, children, entry order);
  ;; the struct's internal semaphore/active-leaf box are excluded.
  (list (session-index-by-id idx)
        (session-index-children idx)
        (vector->list (session-index-entry-order idx))))

(test-case "build-index-from-messages! equals build-index! on the same log"
  (define log-path (make-log! 25))
  (define idx-path-a (build-path tmp-root "idx-a.json"))
  (define idx-path-b (build-path tmp-root "idx-b.json"))
  (define from-path (build-index! log-path idx-path-a))
  (define from-messages (build-index-from-messages! (load-session-log log-path) idx-path-b))
  (check-equal? (index-shape from-path) (index-shape from-messages))
  ;; and the saved sidecar files are byte-identical
  (check-equal? (file->bytes idx-path-a) (file->bytes idx-path-b)))

(test-case "empty message list produces a valid empty index"
  (define idx-path (build-path tmp-root "idx-empty.json"))
  (define idx (build-index-from-messages! '() idx-path))
  (check-equal? (hash-count (session-index-by-id idx)) 0)
  (check-equal? (vector-length (session-index-entry-order idx)) 0))

(test-case "messages-with-header log: decode once, reuse for both index and history"
  ;; Simulates the lifecycle pattern: one decode serves index construction
  ;; and the history pre-load (previously two decodes).
  (define log-path (make-log! 12))
  (define decoded (load-session-log log-path))
  (check-equal? (length decoded) 12)
  (define idx-path (build-path tmp-root "idx-shared.json"))
  (define idx (build-index-from-messages! decoded idx-path))
  (check-equal? (vector->list (session-index-entry-order idx)) decoded))

;; temp dirs are cleaned by the OS tmp reaper; no teardown needed

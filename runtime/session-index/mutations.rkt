#lang racket/base

;; runtime/session-index/mutations.rkt — append, update, branch, bookmark, persist operations
;;
;; R-6: Session index is now fully immutable — hash-set/hash-update/hash-remove
;; return new hashes; no more mutable hash round-trip.

(require "../../util/error/error-helpers.rkt")
(require racket/contract
         racket/string
         racket/file
         racket/path
         racket/list
         racket/vector
         json
         "../../util/json/json-helpers.rkt"
         (only-in "../../util/content/content-parts.rkt" make-text-part)
         (only-in "../../util/message/message.rkt"
                  message-id
                  message-parent-id
                  message-kind
                  message-role
                  make-message
                  message
                  message?)
         (only-in "../../util/message/message.rkt" message->jsexpr jsexpr->message)
         (only-in "../../util/message/message-helpers.rkt" ensure-parent-dirs!)
         (only-in "../../util/ids.rkt" generate-id)
         (only-in "../../util/json/jsonl.rkt" jsonl-read-all-valid)
         (only-in "../session/session-checkpoint.rkt"
                  session-checkpoint-resume
                  write-session-checkpoint!)
         (only-in "../session/session-store.rkt" load-session-log)
         "schema.rkt"
         "query.rkt"
         "bookmarks.rkt")

(provide (contract-out
          [build-index! (-> path-string? path-string? session-index?)]
          ;; v1.02.01 W2-A (#10152): index construction from already-decoded
          ;; messages (decode-once reuse on the resume/first-prompt path).
          [build-index-from-messages! (-> (listof message?) path-string? session-index?)]
          [load-index (-> path-string? session-index?)]
          [save-index! (-> path-string? session-index? void?)]
          [switch-leaf! (-> session-index? (or/c string? #f) (or/c string? #f))]
          [mark-active-leaf! (-> session-index? (or/c string? #f) (or/c string? #f))]
          [navigate-to-entry! (-> session-index? (or/c string? #f) (or/c navigate-result? #f))]
          [navigate-to-leaf! (-> session-index? (or/c string? #f) (or/c navigate-result? #f))]
          [navigate-next-leaf! (-> session-index? (or/c navigate-result? #f))]
          [navigate-prev-leaf! (-> session-index? (or/c navigate-result? #f))]
          [branch! (-> session-index? (or/c string? #f) (or/c message? #f))]
          [branch-with-summary!
           (-> session-index? (or/c string? #f) string? (values session-index? (or/c message? #f)))]
          [reset-leaf! (-> session-index? void?)]
          [append-to-leaf! (-> session-index? message? (values session-index? message?))]
          [append-to-leaf/pure (-> session-index? message? (values session-index? message?))]))
(provide load-index-with-bookmarks
         (all-from-out "bookmarks.rkt"))

;; ============================================================
;; build-index! / build-index-from-messages!
;; ============================================================

;; v1.02.01 W2-A (#10152): construct the index from ALREADY-DECODED messages
;; so callers that need both the index and the decoded history (session
;; resume/first-prompt path) decode the durable log once instead of twice.
;; The fold is the exact former body of build-index!; the path-based
;; build-index! delegates below, so both entry points produce identical
;; indexes and identical saved sidecar files.
(define (build-index-from-messages! messages index-path)
  ;; One forward fold: the previous ORIGINAL message supplies the inferred
  ;; parent (matching the former list-ref behavior), and child lists are built
  ;; in reverse then reversed once. No quadratic list-ref/append remains.
  (define children-0
    (for/fold ([chd (hash)]) ([msg (in-list messages)])
      (hash-set chd (message-id msg) '())))
  (define-values (by-id children-rev fixed-rev _prev)
    (for/fold ([bid (hash)]
               [chd children-0]
               [fixed '()]
               [prev #f])
              ([msg (in-list messages)])
      (define fixed-msg
        (if (and (not (message-parent-id msg)) prev (not (eq? (message-kind msg) 'session-info)))
            (struct-copy message msg [parent-id (message-id prev)])
            msg))
      (define id (message-id fixed-msg))
      (define pid (message-parent-id fixed-msg))
      (define chd*
        (if (and pid (hash-has-key? chd pid))
            (hash-update chd pid (lambda (lst) (cons fixed-msg lst)))
            chd))
      (values (hash-set bid id fixed-msg) chd* (cons fixed-msg fixed) msg)))
  (define fixed-messages (reverse fixed-rev))
  (define children-final
    (for/hash ([(id lst) (in-hash children-rev)])
      (values id (reverse lst))))
  ;; R-6: Use immutable hashes directly in session-index struct
  (define idx
    (session-index by-id
                   children-final
                   (list->vector fixed-messages)
                   (hash)
                   (box #f)
                   (make-semaphore 1)))
  (save-index! index-path idx)
  idx)

;; Path-based entry point. v1.02.03 W1 (#10180): try incremental checkpoint
;; resume first (validate prefix -> decode only the log tail -> exact
;; extension fold -> sidecar refresh); the fallback is the exact former full
;; rebuild, unchanged. After a successful full rebuild, attempt a guarded
;; checkpoint refresh so the NEXT resume can go incremental — the durable
;; log's hash chain remains the integrity authority, so a checkpoint write
;; failure is only a warning, never a rebuild failure.
(define (build-index! session-path index-path)
  (define-values (idx _messages source) (session-checkpoint-resume session-path index-path))
  (if (eq? source 'checkpoint)
      idx
      (let ([full-idx (build-index-from-messages! (load-session-log session-path) index-path)])
        (with-safe-fallback #f (write-session-checkpoint! session-path index-path full-idx))
        full-idx)))

;; ============================================================
;; Persistence
;; ============================================================

(define (save-index! path idx)
  (define entries (vector->list (session-index-entry-order idx)))
  (define header (hasheq 'type "index-header" 'count (length entries)))
  (define lines (cons header (map message->jsexpr entries)))
  (ensure-parent-dirs! path)
  ;; Stream through a temporary file in the same directory and rename on
  ;; success. This avoids the former full-JSONL string blob while preserving
  ;; the baseline failure behavior: a serialization error leaves the existing
  ;; sidecar untouched.
  (define dir (or (path-only path) (current-directory)))
  (define temp-path (make-temporary-file "q-index-~a.tmp" #f dir))
  (with-handlers ([exn? (lambda (e)
                          (when (file-exists? temp-path)
                            (delete-file temp-path))
                          (raise e))])
    (call-with-output-file temp-path
                           (lambda (out)
                             (for ([entry (in-list lines)])
                               (write-json entry out)
                               (newline out)))
                           #:mode 'text
                           #:exists 'truncate)
    (rename-file-or-directory temp-path path #t)))

(define (load-index path)
  (if (not (file-exists? path))
      (make-empty-index)
      (let ()
        (define raw (jsonl-read-all-valid path))
        (cond
          [(null? raw)
           (fprintf (current-error-port)
                    "WARNING: Session index corrupted and could not be loaded.\n")
           (make-empty-index)]
          [else
           (define entries (map jsexpr->message (cdr raw)))
           ;; R-6: Use immutable hashes throughout — no mutable hash round-trip.
           (define-values (by-id children-0)
             (for/fold ([bid (hash)]
                        [chd (hash)])
                       ([msg (in-list entries)])
               (values (hash-set bid (message-id msg) msg) (hash-set chd (message-id msg) '()))))
           (define children-rev
             (for/fold ([chd children-0]) ([msg (in-list entries)])
               (define pid (message-parent-id msg))
               (if (and pid (hash-has-key? chd pid))
                   (hash-update chd pid (lambda (lst) (cons msg lst)))
                   chd)))
           (define children
             (for/hash ([(id lst) (in-hash children-rev)])
               (values id (reverse lst))))
           ;; R-6: Use immutable hashes directly — no mutable conversion
           (session-index by-id
                          children
                          (list->vector entries)
                          (hash)
                          (box #f)
                          (make-semaphore 1))]))))

;; ============================================================
;; Active leaf
;; ============================================================

(define (switch-leaf! idx entry-id)
  (if (lookup-entry idx entry-id)
      (begin
        (set-box! (session-index-active-leaf-id idx) entry-id)
        entry-id)
      #f))

(define (mark-active-leaf! idx entry-id)
  (if (lookup-entry idx entry-id)
      (begin
        (set-box! (session-index-active-leaf-id idx) entry-id)
        entry-id)
      #f))

;; ============================================================
;; Navigation
;; ============================================================

(define (navigate-to-entry! idx entry-id)
  (define entry (lookup-entry idx entry-id))
  (if (not entry)
      #f
      (let* ([branch (or (get-branch idx entry-id) '())]
             [children (hash-ref (session-index-children idx) entry-id '())]
             [is-leaf (null? children)])
        (set-box! (session-index-active-leaf-id idx) entry-id)
        (navigate-result entry branch children is-leaf))))

(define (navigate-to-leaf! idx entry-id)
  (define result (navigate-to-entry! idx entry-id))
  (if (and result (navigate-result-leaf? result)) result #f))

(define (navigate-next-leaf! idx)
  (define leaves (leaf-nodes idx))
  (if (null? leaves)
      #f
      (let* ([current-id (unbox (session-index-active-leaf-id idx))]
             [leaf-ids (map message-id leaves)]
             [current-pos (if current-id
                              (or (for/first ([id (in-list leaf-ids)]
                                              [i (in-naturals)]
                                              #:when (equal? id current-id))
                                    i)
                                  -1)
                              -1)]
             [next-pos (modulo (add1 current-pos) (length leaves))]
             [next-entry (list-ref leaves next-pos)])
        (navigate-to-entry! idx (message-id next-entry)))))

(define (navigate-prev-leaf! idx)
  (define leaves (leaf-nodes idx))
  (if (null? leaves)
      #f
      (let* ([current-id (unbox (session-index-active-leaf-id idx))]
             [leaf-ids (map message-id leaves)]
             [n (length leaves)]
             [current-pos (if current-id
                              (or (for/first ([id (in-list leaf-ids)]
                                              [i (in-naturals)]
                                              #:when (equal? id current-id))
                                    i)
                                  0)
                              0)]
             [prev-pos (modulo (sub1 current-pos) n)]
             [prev-entry (list-ref leaves prev-pos)])
        (navigate-to-entry! idx (message-id prev-entry)))))

;; ============================================================
;; Branch operations
;; ============================================================

(define (branch! idx entry-id)
  (define entry (lookup-entry idx entry-id))
  (cond
    [(not entry) #f]
    [else
     (set-box! (session-index-active-leaf-id idx) entry-id)
     entry]))

(define (branch-with-summary! idx entry-id summary-text)
  (define entry (branch! idx entry-id))
  (cond
    [(not entry) (values idx #f)]
    [else
     (define summary-msg
       (make-message (string-append "bs-" (generate-id))
                     entry-id
                     'system
                     'branch-summary
                     (list (make-text-part summary-text))
                     (current-seconds)
                     (hasheq 'type "branch-summary" 'from-id entry-id)))
     ;; R-6: append-to-leaf! now returns (values idx entry); capture updated index
     (define-values (new-idx _summary-msg) (append-to-leaf! idx summary-msg))
     (values new-idx summary-msg)]))

(define (reset-leaf! idx)
  (set-box! (session-index-active-leaf-id idx) #f)
  (void))

;; R-6: Pure append computation. Returns (values session-index? message?) using
;; immutable hash operations and WITHOUT mutating the active-leaf box. The caller
;; owns applying the box mutation so alias semantics stay identical to the
;; historical shared-box behavior (see append-to-leaf!).
(define (append-to-leaf/pure idx entry)
  (define parent (active-leaf idx))
  ;; Honor an explicit parent; otherwise attach to the active leaf. Children
  ;; and by-id must describe the same topology.
  (define parent-id (or (message-parent-id entry) (and parent (message-id parent))))
  (define fixed-entry
    (if (and parent-id (not (message-parent-id entry)))
        (struct-copy message entry [parent-id parent-id])
        entry))
  ;; R-6: Use immutable hash-set/hash-update instead of hash-set!/hash-update!
  (define new-by-id (hash-set (session-index-by-id idx) (message-id fixed-entry) fixed-entry))
  (define new-children
    (if parent-id
        (hash-update (session-index-children idx)
                     parent-id
                     (lambda (lst) (append lst (list fixed-entry))))
        (session-index-children idx)))
  (define new-children2 (hash-set new-children (message-id fixed-entry) '()))
  ;; Return updated index with immutable hashes, along with the entry
  (values (session-index new-by-id
                         new-children2
                         (vector-append (session-index-entry-order idx) (vector fixed-entry))
                         (session-index-bookmarks idx)
                         (session-index-active-leaf-id idx)
                         (session-index-bookmark-sem idx))
          fixed-entry))

;; R-6: Returns (values session-index? message?) — immutable hash operations,
;; plus the historical shared active-leaf box mutation.
(define (append-to-leaf! idx entry)
  (define-values (new-idx fixed-entry) (append-to-leaf/pure idx entry))
  (set-box! (session-index-active-leaf-id idx) (message-id fixed-entry))
  (values new-idx fixed-entry))

;; R-6: Use immutable hashes for bookmarks in the index
(define (load-index-with-bookmarks session-path index-path)
  (define idx (load-index index-path))
  (define bookmarks (load-bookmarks session-path))
  (define bm-hash
    (for/fold ([h (hash)]) ([bm (in-list bookmarks)])
      (hash-set h (bookmark-id bm) bm)))
  (session-index (session-index-by-id idx)
                 (session-index-children idx)
                 (session-index-entry-order idx)
                 bm-hash
                 (box #f)
                 (session-index-bookmark-sem idx)))

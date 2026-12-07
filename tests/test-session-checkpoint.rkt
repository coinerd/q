#lang racket

;; tests/test-session-checkpoint.rkt — v1.02.03 W1 (#10180).
;;
;; Pins the incremental session-resume checkpoint contract of
;; runtime/session/session-checkpoint.rkt:
;; - Round-trip equality: a checkpoint resume produces by-id/children/
;;   entry-order equal? to build-index-from-messages! over the same log,
;;   plus the full decoded history in log order.
;; - Sidecar byte identity: unchanged/+10/+1000 tails and every fallback
;;   produce sidecar bytes identical to an independent full rebuild.
;; - Fallbacks: truncated log, replaced log (fork content), corrupt
;;   checkpoint, wrong format version, missing log — each returns
;;   (values #f '() 'full).
;; - Interrupted-write hygiene: a stale q-checkpoint-*.tmp is ignored.
;; - invalidate-session-checkpoint! deletes the checkpoint and is idempotent.

(require rackunit
         racket/file
         racket/path
         racket/vector
         (only-in "../util/message/message.rkt" make-message message-id)
         (only-in "../util/content/content-parts.rkt"
                  make-text-part
                  make-tool-call-part
                  make-tool-result-part
                  make-image-part)
         (only-in "../runtime/session/session-store.rkt" append-entries! load-session-log)
         (only-in "../runtime/session-index.rkt"
                  session-index-by-id
                  session-index-children
                  session-index-entry-order
                  build-index-from-messages!
                  save-index!)
         (only-in "../runtime/session/session-checkpoint.rkt"
                  session-checkpoint-path
                  write-session-checkpoint!
                  session-checkpoint-resume
                  invalidate-session-checkpoint!))

(define tmp-root (make-temporary-file "q-cp-test-~a" 'directory))
(define scenario-counter (box 0))

(define (scenario-dir name)
  (set-box! scenario-counter (add1 (unbox scenario-counter)))
  (define dir (build-path tmp-root (format "~a-~a" (unbox scenario-counter) name)))
  (make-directory dir)
  dir)

;; Varied content: text, tool-call, tool-result, image, meta hash / #f, a
;; session-info marker and an explicit branch parent. parent-id #f for
;; linear messages so the index fold's parent-inference path is exercised.
(define (scenario-msg i)
  (define id (format "m~a" i))
  (define parent
    (cond
      [(= i 0) #f]
      [(= i 10) "m5"] ; branch: explicit parent to an earlier message
      [else (format "m~a" (- i 1))]))
  (define kind (if (= i 20) 'session-info 'message))
  (define content
    (cond
      [(= 0 (modulo i 7))
       (list (make-tool-call-part (format "tc~a" i) "edit" (hasheq 'path (format "f~a.txt" i)))
             (make-tool-result-part (format "tc~a" i) (hasheq 'ok #t 'n i) #f))]
      [(= 0 (modulo i 11))
       (list (make-image-part "image/png" (format "aGVsbG8~a" i) (if (even? i) #f "auto")))]
      [else (list (make-text-part (format "entry ~a — the checkpoint must preserve this text" i)))]))
  (make-message id
                parent
                'user
                kind
                content
                i
                (if (even? i)
                    (hasheq 'k "v")
                    #f)))

(define (make-log! dir name n [start 0])
  (define log-path (build-path dir (format "~a.jsonl" name)))
  (append-entries! log-path
                   (for/list ([i (in-range start (+ start n))])
                     (scenario-msg i)))
  log-path)

;; Full-rebuild reference: index from decoded log + reference sidecar bytes.
(define (full-reference! log-path idx-full-path)
  (build-index-from-messages! (load-session-log log-path) idx-full-path))

;; Assert the checkpoint index matches the reference and the checkpoint
;; sidecar is byte-identical to the freshly rebuilt reference sidecar.
(define (check-equal-to-full! cp-idx cp-msgs full-idx label idx-cp-path idx-full-path)
  (check-equal? (session-index-by-id cp-idx)
                (session-index-by-id full-idx)
                (format "~a: by-id" label))
  (check-equal? (session-index-children cp-idx)
                (session-index-children full-idx)
                (format "~a: children" label))
  (check-equal? (session-index-entry-order cp-idx)
                (session-index-entry-order full-idx)
                (format "~a: entry-order" label))
  (check-equal? cp-msgs
                (vector->list (session-index-entry-order full-idx))
                (format "~a: history" label))
  (check-equal? (file->bytes idx-cp-path)
                (file->bytes idx-full-path)
                (format "~a: sidecar bytes" label)))

;; ── Round-trip + sidecar identity: unchanged / +10 / +1000 tails ──

(test-case "round-trip equality and byte-identical sidecar on empty tail"
  (define dir (scenario-dir "empty-tail"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx) ; production invariant: sidecar + checkpoint co-written
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (check-true (file-exists? (session-checkpoint-path log-path)))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx "empty-tail" idx-cp-path idx-full-path))

(test-case "sidecar byte identity for +10 tail then idempotent second resume"
  (define dir (scenario-dir "tail10"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (append-entries! log-path
                   (for/list ([i (in-range 40 50)])
                     (scenario-msg i)))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx2 "tail10" idx-cp-path idx-full-path)
  ;; Second resume (tail now empty) is idempotent: bytes stay identical.
  (define before (file->bytes idx-cp-path))
  (define-values (cp-idx2 _cp-msgs2 source2) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source2 'checkpoint)
  (check-equal? (session-index-entry-order cp-idx2) (session-index-entry-order full-idx2))
  (check-equal? (file->bytes idx-cp-path) before))

(test-case "sidecar byte identity for +1000 tail"
  (define dir (scenario-dir "tail1000"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (append-entries! log-path
                   (for/list ([i (in-range 40 50)])
                     (scenario-msg i)))
  (define-values (_mid-idx _mid-msgs _mid-source) (session-checkpoint-resume log-path idx-cp-path))
  (append-entries! log-path
                   (for/list ([i (in-range 50 1050)])
                     (scenario-msg i)))
  (define full-idx3 (full-reference! log-path idx-full-path))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx3 "tail1000" idx-cp-path idx-full-path))

(test-case "out-of-order explicit parent inside the tail matches the full fold"
  ;; The full fold pre-seeds every child id before appending; the tail
  ;; extension must reproduce that (child c precedes its explicit parent p2).
  (define dir (scenario-dir "out-of-order"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 10))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (define c
    (make-message "mx-child" "mx-p2" 'user 'message (list (make-text-part "child first")) 1 (hasheq)))
  (define p2
    (make-message "mx-p2" #f 'user 'message (list (make-text-part "explicit parent")) 2 (hasheq)))
  (define m0
    (make-message "mx-late" #f 'user 'message (list (make-text-part "linear tail")) 3 (hasheq)))
  (append-entries! log-path (list c p2 m0))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx2 "out-of-order" idx-cp-path idx-full-path))

;; ── Duplicate id across the checkpoint boundary ──
;; A tail message may repeat an id that already exists in the checkpointed
;; prefix. Production build-index-from-messages! seeds every id ONCE before
;; the fold, so a repeated id does not wipe the accumulated children list;
;; the tail extension must reproduce that exactly (children[d] = (x) with d
;; in the prefix and duplicated in the tail), including by-id mapping the id
;; to the LAST occurrence. The expected index is built with the production
;; function over append(prefix, tail) — never hand-constructed.

(test-case "duplicate tail id across the boundary keeps the finalized prefix children"
  (define dir (scenario-dir "duplicate-id"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  ;; Prefix m0..m5 (linear): children["m4"] = (m5) is finalized in the prefix.
  (define log-path (make-log! dir "session" 6))
  (define full-idx (full-reference! log-path idx-full-path))
  (check-equal? (map message-id (hash-ref (session-index-children full-idx) "m4")) (list "m5"))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  ;; Tail repeats id "m4", then carries a child of "m4": the full rebuild
  ;; must keep children["m4"] = (m5 my) and map by-id["m4"] to the LAST
  ;; occurrence (the tail instance).
  (define d2 (make-message "m4" #f 'user 'message (list (make-text-part "duplicate id")) 6 (hasheq)))
  (define my
    (make-message "my" "m4" 'user 'message (list (make-text-part "child of duplicate")) 7 (hasheq)))
  (append-entries! log-path (list d2 my))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (check-equal? (map message-id (hash-ref (session-index-children full-idx2) "m4")) (list "m5" "my"))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx2 "duplicate-id" idx-cp-path idx-full-path))

(test-case "corrupted line inside the tail: same skip as the full rebuild"
  (define dir (scenario-dir "tail-corrupt"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 10))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (append-entries! log-path
                   (for/list ([i (in-range 10 15)])
                     (scenario-msg i)))
  (with-output-to-file log-path #:exists 'append (lambda () (displayln "{broken json tail")))
  (append-entries! log-path
                   (for/list ([i (in-range 15 20)])
                     (scenario-msg i)))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx2 "tail-corrupt" idx-cp-path idx-full-path))

;; ── Sidecar refresh variants: missing sidecar ──

(test-case "missing sidecar with empty tail is rebuilt byte-identically"
  (define dir (scenario-dir "missing-sidecar"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 20))
  (define full-idx (full-reference! log-path idx-full-path))
  (write-session-checkpoint! log-path idx-cp-path full-idx) ; sidecar absent → records size 0
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx "missing-sidecar" idx-cp-path idx-full-path))

(test-case "missing sidecar with tail falls back to a full sidecar save"
  (define dir (scenario-dir "missing-sidecar-tail"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 20))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (delete-file idx-cp-path)
  (append-entries! log-path
                   (for/list ([i (in-range 20 30)])
                     (scenario-msg i)))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (define-values (cp-idx cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal-to-full! cp-idx cp-msgs full-idx2 "missing-sidecar-tail" idx-cp-path idx-full-path))

;; ── Fallbacks: each returns 'full; the documented caller fallback (a full
;; rebuild via build-index-from-messages!) then yields sidecar bytes identical
;; to an independent reference rebuild of the same log. ──

;; Rebuild through the caller fallback path and against an independent
;; reference; assert equal indexes and byte-identical sidecars.
(define (check-caller-full-fallback! log-path idx-cp-path reference-path label)
  (define rebuilt (build-index-from-messages! (load-session-log log-path) idx-cp-path))
  (define reference (build-index-from-messages! (load-session-log log-path) reference-path))
  (check-equal? (session-index-entry-order rebuilt)
                (session-index-entry-order reference)
                (format "~a: rebuilt entry-order" label))
  (check-equal? (file->bytes idx-cp-path)
                (file->bytes reference-path)
                (format "~a: rebuilt sidecar bytes" label)))

(test-case "truncated log falls back to full"
  (define dir (scenario-dir "truncated"))
  (define idx-cp-path (build-path dir "session.index"))
  (define reference-path (build-path dir "session.index.reference"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path (build-path dir "session.index.full")))
  (save-index! idx-cp-path full-idx)
  (define original-bytes (file->bytes idx-cp-path))
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (define bytes (file->bytes log-path))
  (call-with-output-file log-path
                         (lambda (o)
                           (write-bytes (subbytes bytes 0 (quotient (bytes-length bytes) 2)) o))
                         #:exists 'truncate)
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  (check-equal? _idx #f)
  (check-equal? _msgs '())
  ;; The failed resume left the sidecar untouched.
  (check-equal? (file->bytes idx-cp-path) original-bytes)
  (check-caller-full-fallback! log-path idx-cp-path reference-path "truncated"))

(test-case "replaced log (fork content) falls back to full"
  (define dir (scenario-dir "replaced"))
  (define idx-cp-path (build-path dir "session.index"))
  (define reference-path (build-path dir "session.index.reference"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path (build-path dir "session.index.full")))
  (save-index! idx-cp-path full-idx)
  (define original-bytes (file->bytes idx-cp-path))
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (define replacement (build-path dir "replacement.jsonl"))
  (append-entries! replacement
                   (for/list ([i (in-range 100 145)])
                     (scenario-msg i)))
  (rename-file-or-directory replacement log-path #t)
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  (check-equal? (file->bytes idx-cp-path) original-bytes)
  (check-caller-full-fallback! log-path idx-cp-path reference-path "replaced"))

(test-case "corrupt checkpoint file falls back to full"
  (define dir (scenario-dir "corrupt-cp"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define reference-path (build-path dir "session.index.reference"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (call-with-output-file (session-checkpoint-path log-path)
                         (lambda (o)
                           (display "not-a-checkpoint{{{")
                           o)
                         #:exists 'truncate)
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  (check-caller-full-fallback! log-path idx-cp-path reference-path "corrupt-cp")
  (check-equal? (session-index-entry-order (build-index-from-messages! (load-session-log log-path)
                                                                       (build-path dir
                                                                                   "other.index")))
                (session-index-entry-order full-idx)))

(test-case "wrong checkpoint format version falls back to full"
  (define dir (scenario-dir "wrong-version"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define reference-path (build-path dir "session.index.reference"))
  (define log-path (make-log! dir "session" 40))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  ;; Rewrite the checkpoint with an incompatible version field.
  (define cp-file (session-checkpoint-path log-path))
  (define datum (with-input-from-file cp-file (lambda () (read))))
  (check-true (list? datum))
  (call-with-output-file cp-file
                         (lambda (o)
                           (parameterize ([print-graph #t])
                             (write (list* 'q-session-checkpoint 999 (cddr datum)) o))
                           (newline o))
                         #:exists 'truncate)
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  (check-caller-full-fallback! log-path idx-cp-path reference-path "wrong-version"))

(test-case "missing log falls back to full"
  (define dir (scenario-dir "missing-log"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 10))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (delete-file log-path)
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  (check-equal? _idx #f)
  (check-equal? _msgs '()))

;; ── Interrupted-write hygiene: stale temp files are ignored ──

(test-case "stale checkpoint temp file is ignored by resume and rewrite"
  (define dir (scenario-dir "stale-tmp"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 20))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  ;; Simulate an interrupted write: leftover temp files with garbage.
  (call-with-output-file (build-path dir "q-checkpoint-stale.tmp")
                         (lambda (o)
                           (display "half-written-garbage")
                           o)
                         #:exists 'truncate)
  (call-with-output-file (path-replace-extension log-path #".checkpoint.tmp")
                         (lambda (o)
                           (display "half-written-garbage")
                           o)
                         #:exists 'truncate)
  (define-values (cp-idx _cp-msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'checkpoint)
  (check-equal? (session-index-entry-order cp-idx) (session-index-entry-order full-idx))
  ;; A rewrite still succeeds and ignores the stale temps.
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (define-values (cp-idx2 _m2 source2) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source2 'checkpoint)
  (check-equal? (session-index-entry-order cp-idx2) (session-index-entry-order full-idx)))

;; ── Invalidate ──

(test-case "invalidate-session-checkpoint! deletes the checkpoint idempotently"
  (define dir (scenario-dir "invalidate"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 10))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (check-true (file-exists? (session-checkpoint-path log-path)))
  (invalidate-session-checkpoint! log-path)
  (check-false (file-exists? (session-checkpoint-path log-path)))
  (define-values (_idx _msgs source) (session-checkpoint-resume log-path idx-cp-path))
  (check-eq? source 'full)
  ;; Idempotent: no error on a missing checkpoint.
  (invalidate-session-checkpoint! log-path)
  (check-false (file-exists? (session-checkpoint-path log-path))))

;; ── Cross-session isolation and concurrency smoke ──

(test-case "resuming session A neither reads nor affects session B's checkpoint"
  ;; Two sessions in DIFFERENT temp dirs, identical id space (m0..) so any
  ;; cross-session confusion would surface as a wrong-prefix hit.
  (define dir-a (scenario-dir "iso-a"))
  (define dir-b (scenario-dir "iso-b"))
  (define idx-a-cp (build-path dir-a "session.index"))
  (define idx-b-cp (build-path dir-b "session.index"))
  (define idx-a-full (build-path dir-a "session.index.full"))
  (define idx-b-full (build-path dir-b "session.index.full"))
  (define log-a (make-log! dir-a "session" 30))
  (define log-b (make-log! dir-b "session" 12))
  (define full-a (full-reference! log-a idx-a-full))
  (define full-b (full-reference! log-b idx-b-full))
  (save-index! idx-a-cp full-a)
  (save-index! idx-b-cp full-b)
  (write-session-checkpoint! log-a idx-a-cp full-a)
  (write-session-checkpoint! log-b idx-b-cp full-b)
  (define cp-b-before (file->bytes (session-checkpoint-path log-b)))
  ;; Grow ONLY session A; resume it.
  (append-entries! log-a
                   (for/list ([i (in-range 30 38)])
                     (scenario-msg i)))
  (define full-a2 (full-reference! log-a idx-a-full))
  (define-values (idx-a msgs-a src-a) (session-checkpoint-resume log-a idx-a-cp))
  (check-eq? src-a 'checkpoint)
  (check-equal-to-full! idx-a msgs-a full-a2 "iso-a" idx-a-cp idx-a-full)
  ;; A's resume left B's checkpoint bytes untouched.
  (check-equal? (file->bytes (session-checkpoint-path log-b)) cp-b-before)
  ;; B still resumes from its own checkpoint, unchanged.
  (define-values (idx-b msgs-b src-b) (session-checkpoint-resume log-b idx-b-cp))
  (check-eq? src-b 'checkpoint)
  (check-equal-to-full! idx-b msgs-b full-b "iso-b" idx-b-cp idx-b-full)
  (check-equal? (file->bytes (session-checkpoint-path log-b)) cp-b-before))

(test-case "concurrent resume races produce identical results and leave the log untouched"
  ;; Resume reads the log/checkpoint and is deterministic (the only disk
  ;; write is the derived sidecar refresh, byte-identical per run), so two
  ;; racing threads must agree; callers still serialize via prompt scope.
  (define dir (scenario-dir "race"))
  (define idx-full-path (build-path dir "session.index.full"))
  (define idx-cp-path (build-path dir "session.index"))
  (define log-path (make-log! dir "session" 20))
  (define full-idx (full-reference! log-path idx-full-path))
  (save-index! idx-cp-path full-idx)
  (write-session-checkpoint! log-path idx-cp-path full-idx)
  (append-entries! log-path
                   (for/list ([i (in-range 20 28)])
                     (scenario-msg i)))
  (define full-idx2 (full-reference! log-path idx-full-path))
  (define log-before (file->bytes log-path))
  (define cp-before (file->bytes (session-checkpoint-path log-path)))
  (define r1 (box #f))
  (define r2 (box #f))
  (define (worker! bx)
    (thread (lambda ()
              (define-values (i m s) (session-checkpoint-resume log-path idx-cp-path))
              (set-box! bx (list i m s)))))
  (thread-wait (worker! r1))
  (thread-wait (worker! r2))
  (define idx1 (car (unbox r1)))
  (define msgs1 (cadr (unbox r1)))
  (define idx2 (car (unbox r2)))
  (define msgs2 (cadr (unbox r2)))
  (check-eq? (caddr (unbox r1)) 'checkpoint)
  (check-eq? (caddr (unbox r2)) 'checkpoint)
  ;; equal? on the containers (whole indexes carry fresh semaphores/boxes).
  (check-equal? (session-index-by-id idx1) (session-index-by-id idx2))
  (check-equal? (session-index-children idx1) (session-index-children idx2))
  (check-equal? (session-index-entry-order idx1) (session-index-entry-order idx2))
  (check-equal? msgs1 msgs2)
  (check-equal-to-full! idx1 msgs1 full-idx2 "race" idx-cp-path idx-full-path)
  ;; The durable log and the checkpoint file were not modified by either
  ;; thread (resume is read-only on both; only the sidecar is refreshed).
  (check-equal? (file->bytes log-path) log-before)
  (check-equal? (file->bytes (session-checkpoint-path log-path)) cp-before))

;; ── Cleanup ──

(delete-directory/files tmp-root)

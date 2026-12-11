#lang racket/base

;; runtime/session/session-checkpoint.rkt — incremental session resume
;; checkpoint (v1.02.03 W1, #10180).
;;
;; A checkpoint file per session log (<session>.checkpoint, derived cache
;; state only — safely deletable) caches the DECODED prefix of the durable
;; append-only session log plus the session-index state, so a later resume
;; decodes only the tail appended after the checkpoint instead of the whole
;; log. The durable log's hash chain and repair tooling remain the integrity
;; authority; any validation failure falls back to the exact full rebuild.
;;
;; Checkpoint format: ONE write datum under print-graph #t:
;;   (list 'q-session-checkpoint <version> <prefix-bytes> <anchor-hash>
;;         <count> <sidecar-bytes> <by-id> <children> <entry-order>)
;; where message values are shared PREFAB mirrors (qmsg/qtext/qcall/qresult/
;; qimage) referenced by the same instances across the three containers.
;; Non-prefab production structs cannot round-trip through write/read;
;; prefab mirrors preserve type identity and convert back via constructors.
;;
;; Caller invariant (sidecar body trust): resume refreshes the sidecar by
;; appending tail records to the EXISTING sidecar body when its byte size
;; matches the checkpoint's recorded size — i.e. the body is trusted on byte
;; size alone, with no content re-validation. That is safe only because
;; write-session-checkpoint! is called immediately after save-index! of the
;; SAME index state, so the recorded size pins the sidecar to exactly the
;; checkpointed prefix's serialization. Both production call sites satisfy
;; this: build-index!'s full-rebuild fallback (mutations.rkt) and the close
;; path (agent-session.rkt, freshly rebuilt index right after its sidecar
;; re-save). Any other caller pairing a checkpoint with a sidecar written
;; from different state would break this invariant and must not.
;;
;; Close-path cost: the close path above does a full O(n) index rebuild plus
;; a full O(n) sidecar encode + checkpoint encode per session close. This is
;; bounded (proportional to the session log), runs once per close, and is
;; failure-guarded — close never blocks on or fails because of the derived
;; checkpoint; the durable log's hash chain remains the integrity authority.
;;
;; Concurrency: resume is read-only on the durable log and the checkpoint
;; file (the only disk write is the derived sidecar refresh) and is fully
;; deterministic — racing resumes produce identical results. There is no
;; locking in this module: callers serialize write/resume per session under
;; the session prompt scope / close lock; this module adds no global mutable
;; state and no extra locking.

(require racket/contract
         racket/file
         racket/path
         racket/port
         (only-in racket/list last)
         (only-in racket/vector vector-append vector-map)
         json
         (only-in "../../util/json/jsonl.rkt" jsonl-read-from-port)
         (only-in "../../util/error/error-helpers.rkt" with-safe-fallback)
         (only-in "../../util/message/message.rkt"
                  make-message
                  message
                  message?
                  message-id
                  message-parent-id
                  message-role
                  message-kind
                  message-content
                  message-timestamp
                  message-meta
                  message->jsexpr
                  jsexpr->message)
         (only-in "../../util/content/content-parts.rkt"
                  make-text-part
                  text-part?
                  text-part-text
                  tool-call-part?
                  tool-call-part-id
                  tool-call-part-name
                  tool-call-part-arguments
                  tool-result-part?
                  tool-result-part-tool-call-id
                  tool-result-part-content
                  tool-result-part-is-error?
                  image-part?
                  image-part-mime-type
                  image-part-data
                  image-part-detail
                  make-tool-call-part
                  make-tool-result-part
                  make-image-part)
         (only-in "../session-index/schema.rkt"
                  session-index
                  session-index?
                  session-index-by-id
                  session-index-children
                  session-index-entry-order)
         ;; W1 (#10218): feature-gated durable-checkpoint injection shared with
         ;; the lifecycle prompt path (keeps that budget-capped module small).
         (only-in "../task-memory/task-ledger-store.rkt"
                  task-ledger-enabled?
                  load-task-ledger-events
                  project-checkpoint-from-events
                  checkpoint->message)
         ;; W2 (#10219): the single context-selection authority owns the
         ;; checkpoint decision when opted in; feature-off stays byte-identical.
         (only-in "../context-selection/live-authority.rkt"
                  context-authority-enabled?
                  authority-checkpoint-message
                  authority-decision-trace)
         (only-in "session-types.rkt"
                  agent-session?
                  session->provider-facet
                  session-provider-facet-config
                  session->identity-facet
                  session-identity-facet-session-dir
                  session-identity-facet-session-id))

(provide (contract-out
          ;; Checkpoint file path: same directory as the session log, with
          ;; the extension replaced by .checkpoint.
          [session-checkpoint-path (-> path-string? path?)]
          ;; Write a checkpoint atomically (temp + rename). The caller's
          ;; contract: idx is a freshly built index, equal? to
          ;; build-index-from-messages! over the current log. Any failure
          ;; leaves an existing checkpoint untouched.
          [write-session-checkpoint! (-> path-string? path-string? session-index? void?)]
          ;; Validate + resume. On ANY failure returns (values #f '() 'full)
          ;; and leaves the checkpoint file in place for invalidation.
          [session-checkpoint-resume
           (-> path-string?
               path-string?
               (values (or/c session-index? #f) (listof message?) (or/c 'checkpoint 'full)))]
          ;; Delete the checkpoint file (errors ignored).
          [invalidate-session-checkpoint! (-> path-string? void?)]
          ;; Lifecycle resume helper (v1.02.03 W1): full-decode fallback for
          ;; a missing log or an already-loaded in-memory index; otherwise
          ;; checkpoint-first with guarded invalidation on failure. Calls
          ;; install-index! exactly when the caller must install an index.
          [resume-history+index
           (-> path-string?
               path-string?
               (or/c session-index? #f)
               (-> (listof message?))
               (-> (listof message?) (or/c session-index? #f) void?)
               (listof message?))]))

(provide ledger-checkpoint-context
         ledger-checkpoint-context/trace)

;; W1 (#10218): prepend the bounded active-task checkpoint projected from the
;; session's durable ledger, but only when the feature is opted in. Feature-off
;; returns the untouched base context (byte-identical provider payloads).
(define (ledger-checkpoint-context/trace sess base-context #:config [config-override #f])
  (define cfg
    (or config-override (and sess (session-provider-facet-config (session->provider-facet sess)))))
  (cond
    ;; W2: authority owns the checkpoint decision and reports an additive trace.
    [(context-authority-enabled? cfg)
     (define sid (and sess (session-identity-facet-session-id (session->identity-facet sess))))
     (define events
       (and sess
            (task-ledger-enabled? cfg)
            (load-task-ledger-events (session-identity-facet-session-dir
                                      (session->identity-facet sess)))))
     (define cp
       (if (pair? events)
           (project-checkpoint-from-events events sid (string-append "task:" (or sid "")) sid)
           (project-checkpoint-from-events '() "" "task:" "")))
     (define-values (msg decision)
       (authority-checkpoint-message cp #:messages (or events '()) #:config cfg))
     (values (if msg
                 (cons msg base-context)
                 base-context)
             (authority-decision-trace decision))]
    ;; W1 feature-off path: unchanged bytes, no authority trace.
    [(and sess (task-ledger-enabled? cfg))
     (define dir (session-identity-facet-session-dir (session->identity-facet sess)))
     (define sid (session-identity-facet-session-id (session->identity-facet sess)))
     (define events (load-task-ledger-events dir))
     (define cp
       (and (pair? events)
            (project-checkpoint-from-events events sid (string-append "task:" sid) sid)))
     (values (if cp
                 (cons (checkpoint->message cp) base-context)
                 base-context)
             '())]
    [else (values base-context '())]))

(define (ledger-checkpoint-context sess base-context)
  (define-values (ctx _trace) (ledger-checkpoint-context/trace sess base-context))
  ctx)

(define checkpoint-format-version 1)

;; ── Checkpoint path ──

(define (session-checkpoint-path session-log-path)
  (path-replace-extension (if (string? session-log-path)
                              (string->path session-log-path)
                              session-log-path)
                          #".checkpoint"))

;; ── Boundary chain-hash anchor ──

;; Extract the hash-chain field from one JSONL record line; #f on any failure.
(define (hash-of-line line)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define h (read-json (open-input-string line)))
    (if (hash? h)
        (hash-ref h 'hash #f)
        #f)))

;; Hash-chain field of the complete record ENDING at byte offset end. Reads a
;; bounded 256 KiB BYTES region before end, drops one trailing newline if
;; present, and parses the text after the last remaining newline. #f if not
;; clean. Recomputed on resume: any change to bytes [0, end) of the log
;; (truncation below end is caught by the size check) changes this anchor.
(define (boundary-record-hash log-path end)
  (define cap (max 0 (- end 262144)))
  (call-with-input-file log-path
                        (lambda (in)
                          (file-position in cap)
                          (define region (read-bytes (- end cap) in))
                          (if (bytes? region)
                              (let ()
                                (define body
                                  (if (and (> (bytes-length region) 0)
                                           (= (bytes-ref region (sub1 (bytes-length region))) 10))
                                      (subbytes region 0 (sub1 (bytes-length region)))
                                      region))
                                (define newlines (regexp-match-positions* #"\n" body))
                                (define start
                                  (if (null? newlines)
                                      0
                                      (add1 (car (last newlines)))))
                                (hash-of-line (bytes->string/utf-8 (subbytes body start))))
                              #f))
                        #:mode 'text))

;; ── Prefab mirrors ──
;; Prefab structs round-trip through write/read with type identity, unlike
;; the non-prefab production structs. Mirrors convert back via constructors.

(struct qmsg (id parent role kind parts ts meta) #:prefab)
(struct qtext (text) #:prefab)
(struct qcall (id name args) #:prefab)
(struct qresult (id content err) #:prefab)
(struct qimage (mime data detail) #:prefab)

(define (part->qpart p)
  (cond
    [(text-part? p) (qtext (text-part-text p))]
    [(tool-call-part? p)
     (qcall (tool-call-part-id p) (tool-call-part-name p) (tool-call-part-arguments p))]
    [(tool-result-part? p)
     (qresult (tool-result-part-tool-call-id p)
              (tool-result-part-content p)
              (tool-result-part-is-error? p))]
    [(image-part? p) (qimage (image-part-mime-type p) (image-part-data p) (image-part-detail p))]
    [else p]))

(define (qpart->part p)
  (cond
    [(qtext? p) (make-text-part (qtext-text p))]
    [(qcall? p) (make-tool-call-part (qcall-id p) (qcall-name p) (qcall-args p))]
    [(qresult? p) (make-tool-result-part (qresult-id p) (qresult-content p) (qresult-err p))]
    [(qimage? p) (make-image-part (qimage-mime p) (qimage-data p) (qimage-detail p))]
    [else p]))

(define (message->qmsg m)
  (qmsg (message-id m)
        (message-parent-id m)
        (message-role m)
        (message-kind m)
        (map part->qpart (message-content m))
        (message-timestamp m)
        (message-meta m)))

(define (qmsg->message q)
  (make-message (qmsg-id q)
                (qmsg-parent q)
                (qmsg-role q)
                (qmsg-kind q)
                (map qpart->part (qmsg-parts q))
                (qmsg-ts q)
                (qmsg-meta q)))

;; Structural validation: ONLY the prefab mirror shapes above are accepted;
;; anything else fails validation and the caller falls back to 'full.
(define (qpart-shape? p)
  (or (qtext? p) (qcall? p) (qresult? p) (qimage? p)))

(define (qmsg-shape? m)
  (and (qmsg? m)
       (list? (qmsg-parts m))
       (andmap qpart-shape? (qmsg-parts m))
       (or (hash? (qmsg-meta m)) (not (qmsg-meta m)))))

;; ── Write ──

;; Serialize resume provenance + full index state as ONE shared graph of
;; prefab mirrors (print-graph dedupes messages across by-id/children/order).
;; Written atomically: temp file in the same directory, then rename. Any
;; failure deletes the temp file and leaves an existing checkpoint untouched.
(define (write-session-checkpoint! session-log-path index-path idx)
  (define cp-path (session-checkpoint-path session-log-path))
  (define prefix-bytes (file-size session-log-path))
  (define anchor (boundary-record-hash session-log-path prefix-bytes))
  ;; A missing sidecar records size 0: resume then treats the sidecar as
  ;; "refresh from the validated index" (byte-identical to a full rebuild),
  ;; never as a failure. Callers pass a freshly built index, so in the normal
  ;; path the sidecar was just (re)written by save-index! and exists.
  (define sidecar-size
    (if (file-exists? index-path)
        (file-size index-path)
        0))
  (define dir (or (path-only cp-path) (current-directory)))
  (define tmp (make-temporary-file "q-checkpoint-~a.tmp" #f dir))
  (with-handlers ([exn? (lambda (e)
                          (when (file-exists? tmp)
                            (delete-file tmp))
                          (raise e))])
    (with-output-to-file tmp
                         (lambda ()
                           (define o (current-output-port))
                           ;; Convert each message exactly once; by-id/children/order
                           ;; reference the SAME mirror instances so print-graph
                           ;; emits shared references instead of triplicating.
                           (define mirrors
                             (for/hash ([(k v) (in-hash (session-index-by-id idx))])
                               (values k (message->qmsg v))))
                           (define children
                             (for/hash ([(k v) (in-hash (session-index-children idx))])
                               (values k (map (lambda (m) (hash-ref mirrors (message-id m))) v))))
                           (define order
                             (vector-map (lambda (m) (hash-ref mirrors (message-id m)))
                                         (session-index-entry-order idx)))
                           ;; One datum + print-graph: mirrors are shared across
                           ;; the three containers instead of being written three times.
                           (parameterize ([print-graph #t])
                             (write (list 'q-session-checkpoint
                                          checkpoint-format-version
                                          prefix-bytes
                                          anchor
                                          (vector-length (session-index-entry-order idx))
                                          sidecar-size
                                          mirrors
                                          children
                                          order)
                                    o)
                             (newline o)))
                         #:mode 'text
                         #:exists 'truncate)
    (rename-file-or-directory tmp cp-path #t)))

;; ── Read + structural validation ──

;; Load and structurally validate a checkpoint file; raises (caller maps to
;; fallback) on any structural failure (corrupt/incompatible/foreign shapes).
;; Returns (vector version prefix-bytes anchor count sidecar-size by-id
;; children order).
(define (read-checkpoint cp-path)
  (call-with-input-file
   cp-path
   (lambda (in)
     (define hdr (read in))
     (unless (and (list? hdr) (= (length hdr) 9) (eq? (car hdr) 'q-session-checkpoint))
       (error 'read-checkpoint "bad checkpoint header"))
     (define version (list-ref hdr 1))
     (define prefix-bytes (list-ref hdr 2))
     (define anchor (list-ref hdr 3))
     (define count (list-ref hdr 4))
     (define sidecar-size (list-ref hdr 5))
     (define by-id (list-ref hdr 6))
     (define children (list-ref hdr 7))
     (define order (list-ref hdr 8))
     (unless (and (exact-nonnegative-integer? version)
                  (exact-nonnegative-integer? prefix-bytes)
                  (or (string? anchor) (not anchor))
                  (exact-nonnegative-integer? count)
                  (exact-nonnegative-integer? sidecar-size))
       (error 'read-checkpoint "bad checkpoint provenance"))
     (unless (hash? by-id)
       (error 'read-checkpoint "bad by-id"))
     (unless (hash? children)
       (error 'read-checkpoint "bad children"))
     (unless (vector? order)
       (error 'read-checkpoint "bad entry-order"))
     (unless (= count (vector-length order))
       (error 'read-checkpoint "count/entry-order mismatch"))
     (unless (andmap qmsg-shape? (vector->list order))
       (error 'read-checkpoint "bad entry-order shapes"))
     (unless (andmap qmsg-shape? (hash-values by-id))
       (error 'read-checkpoint "bad by-id shapes"))
     (unless (andmap (lambda (lst) (and (list? lst) (andmap qmsg-shape? lst))) (hash-values children))
       (error 'read-checkpoint "bad children shapes"))
     ;; The writer emits ONE shared graph, so `read` reconstructs the same
     ;; instance (eq?) in by-id, children and entry-order. A non-shared or
     ;; hand-edited checkpoint fails here -> caller falls back to 'full.
     (define (shared-instance? m)
       (eq? (hash-ref by-id (qmsg-id m) #f) m))
     (unless (andmap shared-instance? (vector->list order))
       (error 'read-checkpoint "shared instance mismatch in entry-order"))
     (unless (andmap (lambda (lst) (andmap shared-instance? lst)) (hash-values children))
       (error 'read-checkpoint "shared instance mismatch in children"))
     (vector version prefix-bytes anchor count sidecar-size by-id children order))
   #:mode 'text))

;; ── Sidecar (index) persistence ──
;; save-sidecar! replicates runtime/session-index/mutations.rkt save-index!
;; byte-for-byte (header + one message->jsexpr line per entry, temp + rename)
;; so checkpoint-produced sidecars are byte-identical to a full rebuild. It
;; is duplicated here to avoid a module cycle (mutations.rkt requires this
;; module for build-index!).

(define (atomic-write-temp+rename! path write-to-port)
  (define dir (or (path-only path) (current-directory)))
  (define temp-path (make-temporary-file "q-sidecar-~a.tmp" #f dir))
  (with-handlers ([exn? (lambda (e)
                          (when (file-exists? temp-path)
                            (delete-file temp-path))
                          (raise e))])
    (call-with-output-file temp-path write-to-port #:mode 'text #:exists 'truncate)
    (rename-file-or-directory temp-path path #t)))

(define (save-sidecar! path idx)
  (define entries (vector->list (session-index-entry-order idx)))
  (define header (hasheq 'type "index-header" 'count (length entries)))
  (define lines (cons header (map message->jsexpr entries)))
  (atomic-write-temp+rename! path
                             (lambda (out)
                               (for ([entry (in-list lines)])
                                 (write-json entry out)
                                 (newline out)))))

;; Append-refresh for a validated prefix: the sidecar's current bytes match
;; the checkpoint's recorded byte size, so its body (the prefix records) was
;; written from the same index state and is reused verbatim. The full file
;; must be byte-identical to a full save-sidecar! of the extended index —
;; the header line carries the total record count, so the header is rewritten
;; with the extended count and only the tail records' message->jsexpr lines
;; are serialized fresh; the whole file is published atomically (temp +
;; rename). Byte-identity with a full rebuild is mandatory and preserved.
(define (append-refresh-sidecar! path total-count tail-jsexprs)
  (define old-bytes (file->bytes path))
  (define nl
    (for/first ([b (in-bytes old-bytes)]
                [i (in-naturals)]
                #:when (= b 10))
      i))
  (unless nl
    (error 'append-refresh-sidecar! "sidecar missing header line"))
  (define body (subbytes old-bytes (add1 nl)))
  (atomic-write-temp+rename! path
                             (lambda (out)
                               (write-json (hasheq 'type "index-header" 'count total-count) out)
                               (newline out)
                               (write-bytes body out)
                               (for ([entry (in-list tail-jsexprs)])
                                 (write-json entry out)
                                 (newline out)))))

;; ── Resume ──

;; Decode only log bytes from start to end of file with the production
;; single-pass line reader: invalid lines are skipped and counted with the
;; same warning semantics as load-session-log.
(define (decode-tail log-path start)
  (call-with-input-file
   log-path
   (lambda (in)
     (file-position in start)
     (define-values (raw bad) (jsonl-read-from-port in))
     (when (> bad 0)
       (fprintf (current-error-port)
                "WARNING: Skipped ~a corrupted lines in ~a. Run 'q sessions repair' to fix.\n"
                bad
                log-path))
     (map jsexpr->message raw))
   #:mode 'text))

;; Extend checkpointed index state over the decoded tail with the EXACT
;; build-index-from-messages! semantics, reordered for a checkpointed
;; prefix: tail message ids are seeded into children FIRST, but only when
;; absent (SEED-IF-ABSENT). Production's children-0 pre-seeds every id ONCE
;; over the whole list before the fold, so an out-of-order explicit parent
;; reference inside the tail still receives its child AND a tail message
;; repeating a prefix id does not wipe the prefix's already-finalized
;; children list for that id (duplicate id across the checkpoint boundary);
;; then one fold infers parents from the previous LOG-ORDER original
;; message ('session-info exempt), appends tail messages to existing child
;; lists in log order, and extends entry-order. Appending at the end of the
;; already-final prefix lists reproduces production's cons-then-reverse
;; ordering exactly; prev tracks the previous ORIGINAL message. Also returns
;; the FIXED tail messages (parents inferred) — the index containers and the
;; returned history must agree, as a full rebuild's entry-order does.
(define (extend-index-by-id/children/order by-id children order tail)
  (define children-seeded
    (for/fold ([chd children]) ([msg (in-list tail)])
      (define id (message-id msg))
      ;; Seed-if-absent: never overwrite an existing (prefix-finalized or
      ;; already-seeded) children list for this id — see the comment above.
      (if (hash-has-key? chd id)
          chd
          (hash-set chd id '()))))
  (define prev0 (and (> (vector-length order) 0) (vector-ref order (sub1 (vector-length order)))))
  (define-values (e-by-id e-children e-order e-fixed _prev)
    (for/fold ([bid by-id]
               [chd children-seeded]
               [ord order]
               [fixed '()]
               [prev prev0])
              ([msg (in-list tail)])
      (define fixed-msg
        (if (and (not (message-parent-id msg)) prev (not (eq? (message-kind msg) 'session-info)))
            (struct-copy message msg [parent-id (message-id prev)])
            msg))
      (define id (message-id fixed-msg))
      (define pid (message-parent-id fixed-msg))
      (define chd*
        (if (and pid (hash-has-key? chd pid))
            (hash-update chd pid (lambda (lst) (append lst (list fixed-msg))))
            chd))
      (values (hash-set bid id fixed-msg)
              chd*
              (vector-append ord (vector fixed-msg))
              (cons fixed-msg fixed)
              msg)))
  (values e-by-id e-children e-order (reverse e-fixed)))

;; Validate + resume. On success returns (values index messages 'checkpoint)
;; where messages is (append prefix tail) in log order; on ANY failure
;; returns (values #f '() 'full) and leaves the checkpoint file untouched
;; for later invalidation. See module header for the validation rules.
(define (session-checkpoint-resume session-log-path index-path)
  (define cp-path (session-checkpoint-path session-log-path))
  (with-handlers ([exn:fail? (lambda (_) (values #f '() 'full))])
    (if (not (file-exists? cp-path))
        (values #f '() 'full)
        (let ()
          (define cp (read-checkpoint cp-path))
          (define version (vector-ref cp 0))
          (define prefix-bytes (vector-ref cp 1))
          (define anchor (vector-ref cp 2))
          (define count (vector-ref cp 3))
          (define recorded-sidecar-size (vector-ref cp 4))
          (define cp-by-id (vector-ref cp 5))
          (define cp-children (vector-ref cp 6))
          (define cp-order (vector-ref cp 7))
          ;; Validation: format version, log exists, no truncation, boundary
          ;; chain-hash anchor over the checkpointed prefix matches.
          (unless (= version checkpoint-format-version)
            (error 'session-checkpoint-resume "incompatible checkpoint format"))
          (unless (file-exists? session-log-path)
            (error 'session-checkpoint-resume "log missing"))
          (unless (>= (file-size session-log-path) prefix-bytes)
            (error 'session-checkpoint-resume "log truncated"))
          (unless (equal? (boundary-record-hash session-log-path prefix-bytes) anchor)
            (error 'session-checkpoint-resume "boundary anchor mismatch"))
          ;; Convert mirrors to production structs (entry-order = prefix
          ;; history in log order).
          (define order-msgs (vector-map qmsg->message cp-order))
          (define by-id
            (for/hash ([(k v) (in-hash cp-by-id)])
              (values k (qmsg->message v))))
          (define children
            (for/hash ([(k v) (in-hash cp-children)])
              (values k (map qmsg->message v))))
          ;; Decode ONLY bytes [prefix-bytes, size).
          (define tail (decode-tail session-log-path prefix-bytes))
          ;; Extend with the exact build-index-from-messages! semantics.
          (define-values (e-by-id e-children e-order tail-fixed)
            (extend-index-by-id/children/order by-id children order-msgs tail))
          (define idx (session-index e-by-id e-children e-order (hash) (box #f) (make-semaphore 1)))
          ;; Refresh the sidecar.
          (define sidecar-exists? (file-exists? index-path))
          (define sidecar-matches?
            (and sidecar-exists? (= (file-size index-path) recorded-sidecar-size)))
          (cond
            [(null? tail)
             (cond
               ;; It already matches (validated by the recorded sidecar size).
               [sidecar-matches? (void)]
               ;; Missing sidecar: rewrite from the same index state; the
               ;; result is byte-identical to a full rebuild.
               [(not sidecar-exists?) (save-sidecar! index-path idx)]
               ;; A mismatched sidecar on an unchanged log cannot be trusted:
               ;; fall back to the exact full rebuild.
               [else (error 'session-checkpoint-resume "sidecar size mismatch")])]
            [sidecar-matches?
             ;; Append ONLY the tail records' message->jsexpr lines (header
             ;; count refreshed; see append-refresh-sidecar! above). The
             ;; lines come from the FIXED tail messages (parents inferred)
             ;; so the file is byte-identical to a full rebuild's sidecar.
             (append-refresh-sidecar! index-path
                                      (+ count (length tail))
                                      (map message->jsexpr tail-fixed))]
            [else (save-sidecar! index-path idx)])
          (values idx (append (vector->list order-msgs) tail-fixed) 'checkpoint)))))

;; ── Invalidate ──

(define (invalidate-session-checkpoint! session-log-path)
  (define cp-path (session-checkpoint-path session-log-path))
  (with-handlers ([exn:fail? (lambda (_) (void))])
    (when (file-exists? cp-path)
      (delete-file cp-path))))

;; ── Lifecycle resume helper ──

;; v1.02.03 W1 (#10180): fresh resume (current-index #f) tries the
;; checkpoint path first; on any validation failure invalidate the stale
;; checkpoint (guarded — never fails the fallback) and run the caller-
;; supplied full decode, invoking install-index! with the messages and the
;; resumed index (#f on miss) exactly when the caller must install one.
;; When the log is absent returns empty history; when the caller already
;; holds an in-memory index it runs the caller's full decode directly.
(define (resume-history+index session-log-path index-path current-index load-full! install-index!)
  (cond
    [(not (file-exists? session-log-path)) '()]
    [current-index (load-full!)]
    [else
     (define-values (cp-idx cp-msgs cp-source)
       (session-checkpoint-resume session-log-path index-path))
     (cond
       [(eq? cp-source 'checkpoint)
        (install-index! cp-msgs cp-idx)
        cp-msgs]
       [else
        (with-safe-fallback (void) (invalidate-session-checkpoint! session-log-path))
        (define msgs (load-full!))
        (install-index! msgs #f)
        msgs])]))

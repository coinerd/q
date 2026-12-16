#lang racket/base

;; scripts/extract-replay-fixtures.rkt — v1.03.05 W1 (#10296)
;;
;; Extract bounded, redacted, deterministic replay-fixture envelopes from the
;; local session store. Historical commands are never executed; raw session
;; data never leaves the process — every emitted envelope passes the fail-closed
;; clean scan before being written.
;;
;; Held-out exclusion (binding, owner decision v1.03.05): sessions whose ID
;; falls in the FNV-1a 20% partition are excluded and only counted. The flag
;; `--include-held-out` exists solely for the final read-only evaluation
;; authorized after acceptance criteria freeze.
;;
;; Usage:
;;   racket scripts/extract-replay-fixtures.rkt <corpus-dir> <out-dir> [--limit N] [--include-held-out]
;;
;; Output: <out-dir>/s<fnv1a-hex>.envelope.json + SHA256SUMS

(require racket/cmdline
         racket/file
         racket/format
         racket/list
         racket/path
         racket/string
         json
         (only-in "../util/json/jsonl.rkt" jsonl-read-all-valid)
         (only-in "../benchmarks/eval/replay-fixture.rkt"
                  fnv1a-32
                  held-out-session-id?
                  entries->replay-decisions
                  make-replay-envelope
                  write-replay-envelope!))

(struct session-entries (id entries path))

(define (list-take xs n)
  (for/list ([x (in-list xs)]
             [i (in-naturals)]
             #:when (< i n))
    x))

;; A corpus dir holds one directory per session with session.jsonl inside
;; (the q session-store layout). Files that fail parsing are skipped and
;; counted — never emitted. The corpus is scanned in full; `limit` bounds
;; EXTRACTED sessions (most store sessions are decision-less stubs).
(define (discover-session-entries corpus-dir)
  (define dirs
    (filter directory-exists?
            (map (lambda (p) (build-path corpus-dir p)) (directory-list corpus-dir))))
  (filter values
          (for/list ([d (in-list dirs)])
            (define sp (build-path d "session.jsonl"))
            (and (file-exists? sp)
                 (let ([entries (with-handlers ([exn:fail? (lambda (_) '())])
                                  (jsonl-read-all-valid sp))])
                   (and (pair? entries)
                        (session-entries (path->string (last (explode-path d))) entries sp)))))))

(define (main)
  (define corpus-param (make-parameter #f))
  (define out-dir-param (make-parameter #f))
  (define limit (make-parameter 10))
  (define include-held-out? (make-parameter #f))
  (command-line
   #:program "extract-replay-fixtures"
   #:once-each ["--limit" n "max sessions to extract (default 10)" (limit (string->number n))]
   ["--include-held-out"
    "include the FNV-1a held-out partition — authorized ONLY for the final read-only evaluation after acceptance freeze"
    (include-held-out? #t)]
   #:args (corpus-arg out-arg)
   (corpus-param corpus-arg)
   (out-dir-param out-arg))
  (define corpus-dir (path->complete-path (corpus-param)))
  (define out-dir (path->complete-path (out-dir-param)))
  (define sessions (discover-session-entries corpus-dir))
  (make-directory* out-dir)
  (define extracted (box 0))
  (define excluded-held-out (box 0))
  (define skipped-empty (box 0))
  (define envelope-paths (box '()))
  (for ([s (in-list sessions)])
    (define decisions (entries->replay-decisions (session-entries-entries s)))
    (cond
      [(null? decisions) (set-box! skipped-empty (add1 (unbox skipped-empty)))]
      [(and (not (include-held-out?)) (held-out-session-id? (session-entries-id s)))
       ;; Excluded partition: count only. The raw ID is never emitted; any
       ;; future exclusion report uses the same hashed-ref form as envelopes.
       (set-box! excluded-held-out (add1 (unbox excluded-held-out)))]
      [(>= (unbox extracted) (limit)) (void)]
      [else
       ;; Stable hashed session ref: FNV-1a hex of the directory ID — never
       ;; the raw directory name.
       (define ref (format "s~a" (fnv1a-32 (session-entries-id s))))
       (define env
         (make-replay-envelope #:session-ref ref
                               #:source-session? #t
                               #:held-out-excluded? (not (include-held-out?))
                               #:decision-count (length decisions)
                               #:records decisions))
       (define p (build-path out-dir (string-append ref ".envelope.json")))
       (write-replay-envelope! p env)
       (set-box! envelope-paths (cons p (unbox envelope-paths)))
       (set-box! extracted (add1 (unbox extracted)))]))
  ;; SHA256SUMS over the emitted envelopes (determinism check input).
  (define sums
    (string-join (for/list ([p (in-list (reverse (unbox envelope-paths)))])
                   (format "~a  ~a"
                           (bytes->hex-string (sha256-bytes (file->bytes p)))
                           (path->string (file-name-from-path p))))
                 "\n"))
  (when (pair? (unbox envelope-paths))
    (call-with-output-file (build-path out-dir "SHA256SUMS")
                           #:exists 'replace
                           (lambda (port) (displayln sums port))))
  (printf "extract-replay-fixtures: sessions=~a extracted=~a held-out-excluded=~a decision-less=~a\n"
          (length sessions)
          (unbox extracted)
          (unbox excluded-held-out)
          (unbox skipped-empty)))

(define (bytes->hex-string bs)
  (apply string-append
         (for/list ([b (in-bytes bs)])
           (~a (~r b #:base 16 #:min-width 2 #:pad-string "0")))))

(main)

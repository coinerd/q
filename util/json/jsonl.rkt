#lang racket/base

;;; util/jsonl.rkt — JSONL file helpers (append-only, crash-safe)
;;;
;;; Operations:
;;;   jsonl-append!        — append one jsexpr line
;;;   jsonl-append-entries! — append multiple jsexprs atomically (all-or-nothing)
;;;   jsonl-read-all        — read all lines, error on invalid
;;;   jsonl-read-all-valid  — read only valid lines (skip partial/corrupted)
;;;   jsonl-line-valid?     — check if a line is complete valid JSON

(require racket/contract
         "../error/error-helpers.rkt"
         json
         racket/port
         racket/string
         racket/file
         racket/list
         racket/path)

(provide (contract-out
          [jsonl-append! (->* (path-string? (or/c hash? list?)) (#:format-header? boolean?) void?)]
          [jsonl-write-to-port! (-> output-port? (or/c hash? list?) void?)]
          [jsonl-append-entries! (-> path-string? (listof (or/c hash? list?)) void?)]
          [jsonl-read-from-port (-> input-port? (values (listof hash?) exact-nonnegative-integer?))]
          [jsonl-read-all (-> path-string? (listof hash?))]
          [jsonl-read-all-valid (-> path-string? (listof hash?))]
          [jsonl-read-all-valid-with-count
           (-> path-string? (values (listof hash?) exact-nonnegative-integer?))]
          [jsonl-read-last (->* (path-string?) (exact-positive-integer?) (listof hash?))]
          [jsonl-line-valid? (-> any/c boolean?)]
          [jsonl-format-version exact-positive-integer?]
          [strip-format-header (-> (listof hash?) (listof hash?))]))

;; ── Format versioning (F8) ──

(define jsonl-format-version 1)
(define jsonl-format-header (hasheq '__format "jsonl" 'version jsonl-format-version))

;; ── Line validation ──

(define (jsonl-line-valid? line)
  ;; Returns #t if `line` (a string) is complete, valid JSON.
  ;; Empty/whitespace-only strings return #f.
  (and (string? line)
       (> (string-length (string-trim line)) 0)
       (with-safe-fallback #f (define _ (read-json (open-input-string line))) #t)))

;; ── Append ──

;; M-14: Port-based variant — write a single entry to an output port.
;; Caller manages port lifecycle. Useful for batch writes.
(define (jsonl-write-to-port! out entry)
  (write-json entry out)
  (newline out))

(define (jsonl-append! path entry #:format-header? [add-header? #f])
  ;; Append a single jsexpr as one JSON line to file.
  ;; Creates the file (and parent dirs) if missing.
  ;; When #:format-header? #t and file is new, prepends a format header.
  (ensure-parent-dirs! path)
  (define file-existed? (file-exists? path))
  (call-with-output-file path
                         (lambda (out)
                           (when (and add-header? (not file-existed?))
                             (jsonl-write-to-port! out jsonl-format-header))
                           (jsonl-write-to-port! out entry))
                         #:mode 'text
                         #:exists 'append))

(define (jsonl-append-entries! path entries)
  ;; Append multiple entries atomically (all-or-nothing).
  ;; Builds a single string blob and writes it in one filesystem operation.
  ;; Does nothing if entries is empty (and file doesn't exist yet).
  (when (null? entries)
    (void))
  (unless (null? entries)
    (ensure-parent-dirs! path)
    ;; Build the blob in memory so we write atomically
    (define blob
      (with-output-to-string (lambda ()
                               (for ([entry (in-list entries)])
                                 (write-json entry)
                                 (newline)))))
    ;; Append the blob in one go
    (call-with-output-file path (lambda (out) (display blob out)) #:mode 'text #:exists 'append)))

;; ── Read ──

;; R-01/R-02: Port-based variant — read all valid JSONL lines from an input port.
;; Returns (values valid-list corrupted-count).
(define (jsonl-read-from-port in)
  ;; v1.02.03 W1 (#10180): single-pass decode — each non-empty line is parsed
  ;; exactly once; a failed parse counts as one corrupted line. Outputs are
  ;; identical to the former jsonl-line-valid? + read-json double parse,
  ;; including empty/whitespace-line skipping and corrupted-line counts.
  ;; NOTE: a valid JSON `false` parses to #f, so the sentinel (not #f)
  ;; distinguishes a failed parse from a successfully parsed jsexpr.
  (define invalid (gensym 'jsonl-invalid))
  (define-values (valid corrupted)
    (for/fold ([acc '()]
               [bad 0])
              ([line (in-lines in)])
      (define trimmed (string-trim line))
      (cond
        [(<= (string-length trimmed) 0) (values acc bad)]
        [else
         (define parsed (with-safe-fallback invalid (read-json (open-input-string line))))
         (if (eq? parsed invalid)
             (values acc (add1 bad))
             (values (cons parsed acc) bad))])))
  (values (reverse valid) corrupted))

(define (jsonl-read-all path)
  ;; Read all complete JSONL lines from file.
  ;; Raises exn:fail if any line is invalid JSON.
  ;; Returns '() if file does not exist.
  ;; R-01: Delegates to jsonl-read-from-port for single-source read logic.
  (if (not (file-exists? path))
      '()
      (call-with-input-file
       path
       (lambda (in)
         (define-values (valid corrupted) (jsonl-read-from-port in))
         (when (> corrupted 0)
           (raise (exn:fail (format "jsonl-read-all: ~a corrupted lines in ~a" corrupted path)
                            (current-continuation-marks))))
         valid)
       #:mode 'text)))

(define (jsonl-read-all-valid path)
  ;; Read all valid JSONL lines, skipping partial/corrupted/empty lines.
  ;; Returns '() if file does not exist.
  ;; R-01: Delegates to jsonl-read-from-port for single-source read logic.
  (if (not (file-exists? path))
      '()
      (call-with-input-file path
                            (lambda (in)
                              (define-values (valid _) (jsonl-read-from-port in))
                              valid)
                            #:mode 'text)))

(define (jsonl-read-all-valid-with-count path)
  ;; Read all valid JSONL lines, skipping partial/corrupted/empty lines.
  ;; Returns (values valid-list corrupted-count).
  ;; R-01c: Delegates to jsonl-read-from-port for single-source read logic.
  (if (not (file-exists? path))
      (values '() 0)
      (call-with-input-file path jsonl-read-from-port #:mode 'text)))

(define (jsonl-read-last path [max-lines 1000])
  ;; Read the last `max-lines` valid JSONL lines from file.
  ;; Efficient: seeks from end, reads only the tail.
  ;; Returns '() if file does not exist.
  (if (not (file-exists? path))
      '()
      (call-with-input-file path
                            (lambda (in)
                              ;; For very large files, seek near the end
                              (define sz (file-size path))
                              (when (> sz (* max-lines 2000))
                                ;; Assume ~2KB per line on average; seek to a safe offset
                                (file-position in (max 0 (- sz (* max-lines 4000))))
                                ;; Discard the first partial line after seek
                                (read-line in))
                              ;; Now read remaining lines
                              (define all-lines
                                (for/list ([line (in-lines in)]
                                           #:when (non-empty-string? (string-trim line)))
                                  line))
                              ;; Take only the last max-lines
                              (define tail
                                (if (> (length all-lines) max-lines)
                                    (take-right all-lines max-lines)
                                    all-lines))
                              ;; Parse each line, filter out failures
                              (filter values
                                      (for/list ([line (in-list tail)])
                                        (with-safe-fallback #f
                                                            (read-json (open-input-string line))))))
                            #:mode 'text)))

;; ── Format header detection (F8) ──

(define (strip-format-header entries)
  ;; Remove JSONL format header from a list of entries if present.
  ;; Returns entries unchanged if no header found.
  (if (and (pair? entries)
           (hash? (car entries))
           (equal? (hash-ref (car entries) '__format #f) "jsonl"))
      (cdr entries)
      entries))

;; ── Internal helpers ──

(define (ensure-parent-dirs! path)
  ;; Create parent directories of path if they don't exist.
  (define dir (path-only path))
  (when (and dir (not (directory-exists? dir)))
    (make-directory* dir)))

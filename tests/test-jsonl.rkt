#lang racket

;; @speed fast
;; @suite default
;; @boundary integration

;; BOUNDARY: serialization

(require rackunit
         rackunit/text-ui
         racket/file
         racket/port
         json
         "../util/json/jsonl.rkt")

;; Helper: create a temp file path, clean up after test
(define (with-temp-file proc)
  (define path (make-temporary-file "q-jsonl-test-~a.tmp"))
  (dynamic-wind (lambda () (void))
                (lambda () (proc path))
                (lambda ()
                  (when (file-exists? path)
                    (delete-file path)))))

(define (with-temp-dir proc)
  (define dir (make-temporary-file "q-jsonl-dir-~a"))
  (delete-file dir)
  (make-directory dir)
  (dynamic-wind (lambda () (void))
                (lambda () (proc dir))
                (lambda ()
                  (when (directory-exists? dir)
                    (delete-directory/files dir)))))

(define jsonl-suite
  (test-suite "jsonl tests"

    ;; --- jsonl-line-valid? ---

    (test-case "jsonl: jsonl-line-valid? accepts valid JSON objects"
      (check-true (jsonl-line-valid? "{\"a\":1}"))
      (check-true (jsonl-line-valid? "{\"name\":\"test\",\"value\":42}"))
      (check-true (jsonl-line-valid? "null"))
      (check-true (jsonl-line-valid? "42"))
      (check-true (jsonl-line-valid? "\"hello\""))
      (check-true (jsonl-line-valid? "[1,2,3]")))

    (test-case "jsonl-line-valid? rejects invalid/incomplete JSON"
      (check-false (jsonl-line-valid? ""))
      (check-false (jsonl-line-valid? "{\"a\":"))
      (check-false (jsonl-line-valid? "{\"a\":1"))
      (check-false (jsonl-line-valid? "not json"))
      (check-false (jsonl-line-valid? "{trailing")))

    ;; --- jsonl-append! ---

    (test-case "jsonl-append! creates file if missing"
      (with-temp-dir (lambda (dir)
                       (define path (build-path dir "test.jsonl"))
                       (check-false (file-exists? path))
                       (jsonl-append! path (hasheq 'hello "world"))
                       (check-true (file-exists? path)))))

    (test-case "jsonl-append! appends a single entry"
      (with-temp-file (lambda (path)
                        (jsonl-append! path (hasheq 'id "1" 'role "user"))
                        (define lines (file->lines path))
                        (check-equal? (length lines) 1)
                        (check-equal? (read-json (open-input-string (car lines)))
                                      (hasheq 'id "1" 'role "user")))))

    (test-case "jsonl-append! appends multiple entries as separate lines"
      (with-temp-file (lambda (path)
                        (jsonl-append! path (hasheq 'n 1))
                        (jsonl-append! path (hasheq 'n 2))
                        (jsonl-append! path (hasheq 'n 3))
                        (define lines (file->lines path))
                        (check-equal? (length lines) 3))))

    ;; --- jsonl-read-all ---

    (test-case "jsonl-read-all reads all entries"
      (with-temp-file (lambda (path)
                        (jsonl-append! path (hasheq 'id "a"))
                        (jsonl-append! path (hasheq 'id "b"))
                        (define entries (jsonl-read-all path))
                        (check-equal? (length entries) 2)
                        (check-equal? (hash-ref (car entries) 'id) "a")
                        (check-equal? (hash-ref (cadr entries) 'id) "b"))))

    (test-case "jsonl-read-all returns empty list for missing file"
      (with-temp-dir (lambda (dir)
                       (define path (build-path dir "nonexistent.jsonl"))
                       (check-equal? (jsonl-read-all path) '()))))

    (test-case "jsonl-read-all throws on corrupted line"
      (with-temp-file (lambda (path)
                        ;; Write valid then invalid
                        (call-with-output-file path
                                               (lambda (out)
                                                 (write-string "{\"a\":1}\n" out)
                                                 (write-string "BROKEN\n" out))
                                               #:exists 'replace)
                        (check-exn exn:fail? (lambda () (jsonl-read-all path))))))

    ;; --- jsonl-read-all-valid ---

    (test-case "jsonl-read-all-valid skips partial/corrupted lines"
      (with-temp-file (lambda (path)
                        (call-with-output-file path
                                               (lambda (out)
                                                 (write-string "{\"a\":1}\n" out)
                                                 (write-string "BROKEN\n" out)
                                                 (write-string "{\"b\":2}\n" out)
                                                 (write-string "{\"c\":\n" out)) ;; incomplete JSON
                                               #:exists 'replace)
                        (define entries (jsonl-read-all-valid path))
                        (check-equal? (length entries) 2)
                        (check-equal? (hash-ref (car entries) 'a) 1)
                        (check-equal? (hash-ref (cadr entries) 'b) 2))))

    (test-case "jsonl-read-all-valid returns empty for missing file"
      (with-temp-dir (lambda (dir)
                       (define path (build-path dir "nonexistent.jsonl"))
                       (check-equal? (jsonl-read-all-valid path) '()))))

    (test-case "jsonl-read-all-valid handles empty file"
      (with-temp-file (lambda (path)
                        ;; File exists but is empty
                        (call-with-output-file path void #:exists 'replace)
                        (check-equal? (jsonl-read-all-valid path) '()))))

    (test-case "jsonl-read-all-valid skips trailing empty lines"
      (with-temp-file (lambda (path)
                        (call-with-output-file path
                                               (lambda (out) (write-string "{\"x\":1}\n\n\n" out))
                                               #:exists 'replace)
                        (define entries (jsonl-read-all-valid path))
                        (check-equal? (length entries) 1))))

    ;; --- jsonl-append-entries! (atomic) ---

    (test-case "jsonl-append-entries! appends all entries atomically"
      (with-temp-file (lambda (path)
                        (define entries
                          (list (hasheq 'id "1" 'role "user")
                                (hasheq 'id "2" 'role "assistant")
                                (hasheq 'id "3" 'role "user")))
                        (jsonl-append-entries! path entries)
                        (define result (jsonl-read-all path))
                        (check-equal? (length result) 3)
                        (check-equal? (hash-ref (car result) 'id) "1")
                        (check-equal? (hash-ref (cadr result) 'id) "2")
                        (check-equal? (hash-ref (caddr result) 'id) "3"))))

    (test-case "jsonl-append-entries! creates file if missing"
      (with-temp-dir (lambda (dir)
                       (define path (build-path dir "new.jsonl"))
                       (jsonl-append-entries! path (list (hasheq 'hello "world")))
                       (check-pred file-exists? path)
                       (define result (jsonl-read-all path))
                       (check-equal? (length result) 1))))

    (test-case "jsonl-append-entries! with empty list does nothing"
      (with-temp-dir (lambda (dir)
                       (define path (build-path dir "empty.jsonl"))
                       (jsonl-append-entries! path '())
                       (check-false (file-exists? path)))))

    ;; --- Roundtrip ---

    (test-case "roundtrip: write and read preserves all types"
      (with-temp-file
       (lambda (path)
         (define entry
           (hasheq 'string "hello" 'number 42 'float 3.14 'bool #t 'null 'null 'list '(1 2 3)))
         (jsonl-append! path entry)
         (define result (jsonl-read-all path))
         (check-equal? (length result) 1)
         (define r (car result))
         (check-equal? (hash-ref r 'string) "hello")
         (check-equal? (hash-ref r 'number) 42)
         (check-equal? (hash-ref r 'bool) #t)
         (check-equal? (hash-ref r 'list) '(1 2 3)))))

    ;; --- Crash recovery simulation ---

    (test-case "partial write at end of file is detectable"
      (with-temp-file (lambda (path)
                        ;; Write valid entries
                        (jsonl-append! path (hasheq 'id "1"))
                        (jsonl-append! path (hasheq 'id "2"))
                        ;; Simulate partial write by truncating last line
                        (define content (file->string path))
                        (call-with-output-file path
                                               (lambda (out)
                                                 (write-string (string-trim content) out)
                                                 (write-string "\n{\"broken"
                                                               out)) ;; partial JSON at end
                                               #:exists 'replace)
                        ;; jsonl-read-all-valid should skip the partial line
                        (define valid (jsonl-read-all-valid path))
                        (check-equal? (length valid) 2)
                        (check-equal? (hash-ref (car valid) 'id) "1")
                        (check-equal? (hash-ref (cadr valid) 'id) "2"))))))

;; --- Port-based I/O (R-01/R-02) ---

(test-case "jsonl-write-to-port! + jsonl-read-from-port roundtrip"
  (define entries
    (list (hasheq 'id 1 'name "alpha") (hasheq 'id 2 'name "beta") (hasheq 'id 3 'name "gamma")))
  (define output
    (with-output-to-string (lambda ()
                             (for ([e (in-list entries)])
                               (jsonl-write-to-port! (current-output-port) e)))))
  (define-values (valid corrupted) (call-with-input-string output jsonl-read-from-port))
  (check-equal? (length valid) 3)
  (check-equal? corrupted 0)
  (check-equal? (hash-ref (car valid) 'id) 1)
  (check-equal? (hash-ref (cadr valid) 'name) "beta")
  (check-equal? (hash-ref (caddr valid) 'id) 3))

(test-case "jsonl-read-from-port skips corrupted lines"
  (define output "{\"ok\":true}\n{BAD\n{\"also\":true}\n")
  (define-values (valid corrupted) (call-with-input-string output jsonl-read-from-port))
  (check-equal? (length valid) 2)
  (check-equal? corrupted 1))

(test-case "jsonl-read-from-port empty input"
  (define-values (valid corrupted) (call-with-input-string "" jsonl-read-from-port))
  (check-equal? valid '())
  (check-equal? corrupted 0))

;; v1.02.03 W1 (#10180): single-pass decode pins — the reader parses each
;; line exactly once and its outputs are IDENTICAL to the former double
;; parse (jsonl-line-valid? filter + read-json re-parse).
(define (double-parse-reference lines)
  ;; The former implementation: filter by jsonl-line-valid?, re-parse the
  ;; survivors, count non-empty invalid lines as corrupted.
  (define valid
    (for/list ([line (in-list lines)]
               #:when (jsonl-line-valid? line))
      (read-json (open-input-string line))))
  (define corrupted
    (for/sum ([line (in-list lines)] #:when (and (> (string-length (string-trim line)) 0)
                                                 (not (jsonl-line-valid? line))))
             1))
  (values valid corrupted))

(test-case "jsonl-read-from-port equals the double-parse reference on mixed input"
  ;; Valid lines are hash jsexprs (the production session-log shape); each
  ;; invalid line counts as exactly one corrupted line.
  (define lines
    (list "{\"i\":1}"
          ""
          "   "
          "{\"i\":2}"
          "{broken"
          "not-json-at-all{{{"
          "{\"i\":3}"
          "{\"i\":\"x\"}"
          "{\"i\":4}"
          ""))
  (define input (string-join lines "\n"))
  (define-values (single valid-count-single) (call-with-input-string input jsonl-read-from-port))
  (define-values (reference corrupted-reference) (double-parse-reference lines))
  (check-equal? single reference)
  (check-equal? valid-count-single corrupted-reference)
  (check-equal? (length single) 5)
  (check-equal? valid-count-single 2))

(test-case "jsonl-read-from-port corrupted-line classification"
  ;; Invalid JSON lines are one corrupted line each; empty/whitespace lines
  ;; are skipped without counting. A JSON value followed by trailing junk is
  ;; ACCEPTED by read-json (it reads one term and ignores the rest) — pinned
  ;; here since the old double parse shared that exact read-json behavior.
  (define input "[[[{\nnot-json\n{\"a\": 1} junk\n   \n{\"ok\":true}\n")
  (define-values (valid corrupted) (call-with-input-string input jsonl-read-from-port))
  (check-equal? corrupted 2)
  (check-equal? valid (list (hasheq 'a 1) (hasheq 'ok #t))))

(test-case "jsonl-read-from-port empty and whitespace-only lines are not corrupted"
  (define input "\n\n{\"a\":1}\n   \n\t\n{\"b\":2}\n\n")
  (define-values (valid corrupted) (call-with-input-string input jsonl-read-from-port))
  (check-equal? corrupted 0)
  (check-equal? valid (list (hasheq 'a 1) (hasheq 'b 2))))

(test-case "jsonl file readers match the double-parse reference with corruption"
  (with-temp-file (lambda (path)
                    (define lines (list "{\"i\":1}" "{\"i\":2}" "{torn" "{\"i\":3}" ""))
                    (call-with-output-file path
                                           (lambda (o)
                                             (display (string-join lines "\n") o)
                                             (newline o))
                                           #:exists 'truncate)
                    (define-values (from-file from-file-count) (jsonl-read-all-valid-with-count path))
                    (define-values (reference corrupted-reference) (double-parse-reference lines))
                    (check-equal? from-file reference)
                    (check-equal? from-file-count corrupted-reference)
                    (check-equal? (jsonl-read-all-valid path) reference)
                    ;; jsonl-read-all still raises on any corrupted line (unchanged contract).
                    (check-exn exn:fail? (lambda () (jsonl-read-all path))))))

(run-tests jsonl-suite 'verbose)

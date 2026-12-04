#lang racket/base

;; @speed fast  ;; @suite testing
;; @boundary integration  ;; @mutates fs

;; TEST-F04-N01 (#10125): empty and repeated --only selectors must be rejected
;; before dispatch. The runner source is copied byte-for-byte except for its
;; check table, which is replaced with sentinel checkers that leave a marker
;; when (and only when) dispatch happens.

(require rackunit
         racket/file
         racket/path
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path here ".")
(define project-root (simplify-path (build-path here "..")))
(define source-path (build-path project-root "scripts" "lint-all.rkt"))
(define scratch (make-temporary-file "q-lint-selectors-~a" 'directory))

(define (run/capture cmd dir)
  (parameterize ([current-directory dir])
    (define out (open-output-string))
    (define err (open-output-string))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (system/exit-code cmd)))
    (values code (get-output-string out) (get-output-string err))))

(define (substring-index hay needle)
  (for/first ([i (in-range 0 (add1 (- (string-length hay) (string-length needle))))]
              #:when (string=? needle (substring hay i (+ i (string-length needle)))))
    i))

(define (make-sentinel-project!)
  (define scripts (build-path scratch "scripts"))
  (make-directory* scripts)
  (define marker (build-path scratch "sentinel-ran"))
  (define src (file->string source-path))
  (define start (substring-index src "(define checks"))
  (define end (substring-index src ";; ── Helpers ──"))
  (unless (and start end (< start end))
    (error 'make-sentinel-project! "could not locate checks table in lint-all source"))
  (define sentinel-table
    (string-append "(define checks\n"
                   "  (list (list \"format\" \"scripts/sentinel.rkt\" '() #f)\n"
                   "        (list \"version\" \"scripts/sentinel.rkt\" '() #f)))\n\n"))
  (display-to-file (string-append (substring src 0 start) sentinel-table (substring src end))
                   (build-path scripts "lint-all.rkt")
                   #:exists 'replace)
  (display-to-file (string-append "#lang racket/base\n"
                                  "(call-with-output-file "
                                  (format "~s" (path->string marker))
                                  " #:exists 'replace (lambda (out) (displayln \"sentinel\" out)))\n")
                   (build-path scripts "sentinel.rkt")
                   #:exists 'replace)
  marker)

(define marker (make-sentinel-project!))

(define (marker-exists?)
  (when (file-exists? marker)
    (delete-file marker))
  #f)

(define (run-selector! args)
  (when (file-exists? marker)
    (delete-file marker))
  (define-values (code out err) (run/capture (format "racket scripts/lint-all.rkt ~a" args) scratch))
  (values code out err (file-exists? marker)))

(define (assert-rejected! args label)
  (define-values (code out err executed?) (run-selector! args))
  (check-equal? code 1 (format "~a must fail before dispatch: ~a" label err))
  (check-false executed? (format "~a must not execute a checker" label))
  (check-false (regexp-match? #rx"q CI Lint" out)
               (format "~a must not print a dispatch banner" label)))

(test-case "empty selector in either --only spelling/order is rejected pre-dispatch"
  (assert-rejected! "--only=format --only=" "format then empty")
  (assert-rejected! "--only= --only=format" "empty then format")
  (assert-rejected! "--only format --only=" "bare format then empty equals")
  (assert-rejected! "--only= --only format" "empty equals then bare format"))

(test-case "repeated valid, invalid and bare selectors are rejected pre-dispatch"
  (assert-rejected! "--only=format,version --only=format" "repeated valid")
  (assert-rejected! "--only=bogus --only=format" "invalid then valid")
  (assert-rejected! "--only=format --only=bogus" "valid then invalid")
  (assert-rejected! "--only=format --only" "trailing bare selector")
  (assert-rejected! "--only --only=format" "leading bare selector"))

(test-case "valid single selector still executes exactly the selected checker"
  (define-values (code out err executed?) (run-selector! "--only=format"))
  (check-equal? code 0 (string-append out err))
  (check-true executed?)
  (check-regexp-match #rx"q CI Lint \\(1 checks\\)" out))

(with-handlers ([exn:fail? void])
  (delete-directory/files scratch))

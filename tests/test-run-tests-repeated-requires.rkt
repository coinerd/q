#lang racket/base

;; @speed fast  ;; @suite testing
;; @boundary integration  ;; @mutates fs

;; TEST-F01-N02 (#10124): every effective repeated requirement declaration must
;; be recognized and consumed. These fixtures drive the real metadata-lint CLI
;; and the real run-tests CLI, not helper functions alone.

(require rackunit
         racket/file
         racket/path
         racket/runtime-path
         racket/string
         racket/system
         json
         (only-in "../scripts/run-tests/classify.rkt" clear-metadata-cache! get-file-metadata))

(define-runtime-path here ".")
(define project-root (simplify-path (build-path here "..")))
(define runner-path (build-path project-root "scripts" "run-tests.rkt"))
(define classifier-path (build-path project-root "scripts" "run-tests" "classify.rkt"))

(define (run/capture cmd)
  (parameterize ([current-directory project-root])
    (define out (open-output-string))
    (define err (open-output-string))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (system/exit-code cmd)))
    (values code (get-output-string out) (get-output-string err))))

(define scratch (make-temporary-file "q-repeated-requires-~a" 'directory))
(define tests-dir (build-path scratch "tests"))
(make-directory* tests-dir)

(define (clear-tests!)
  (delete-directory/files tests-dir)
  (make-directory* tests-dir)
  (clear-metadata-cache!))

(define (test-source tag-lines)
  (string-append "#lang racket/base\n"
                 ";; "
                 (string-join tag-lines "\n;; ")
                 "\n"
                 "(module test racket/base\n  (require rackunit)\n  (check-equal? 1 1))\n"))

(define (write-test! name tag-lines)
  (define p (build-path tests-dir name))
  (display-to-file (test-source tag-lines) p #:exists 'replace)
  p)

(define (lint-root!)
  (run/capture (format "racket ~a --lint-metadata --root ~a"
                       (path->string classifier-path)
                       (path->string scratch))))

(define (runner-json! file name)
  (define out (build-path scratch (format "~a.json" name)))
  (define-values (code stdout stderr)
    (run/capture (format "racket ~a --profile vps --json-out ~a ~a"
                         (path->string runner-path)
                         (path->string out)
                         (path->string file))))
  (values code stdout stderr out))

(test-case "metadata lint rejects telepathy in repeated @requires in both orders"
  (clear-tests!)
  (for ([order '(forward reverse)])
    (define tags
      (if (eq? order 'forward)
          (list "@suite unit" "@speed fast" "@requires fs" "@requires fs telepathy")
          (list "@suite unit" "@speed fast" "@requires fs telepathy" "@requires fs")))
    (write-test! (format "bad-~a.rkt" order) tags)
    (define-values (code out err) (lint-root!))
    (check-equal? code 1 (format "~a order must fail metadata lint" order))
    (check-regexp-match #rx"unknown-requires-token" (string-append out err))))

(test-case "metadata lint accepts repeated valid multi-token requirements"
  (clear-tests!)
  (write-test! "good-repeated.rkt"
               (list "@suite unit" "@speed fast" "@requires fs" "@requires fs network"))
  (define-values (code out err) (lint-root!))
  (check-equal? code 0 (string-append out err)))

(test-case "real runner sees every declared requirement in reverse declaration order"
  (define file
    (write-test! "reverse-terminal.rkt"
                 (list "@suite unit" "@speed fast" "@requires terminal" "@requires fs")))
  (define-values (code stdout stderr out) (runner-json! file "reverse-terminal"))
  (check-equal? code 0 stderr)
  (check-regexp-match #rx"Skipped by profile: 1" stdout)
  (define js (call-with-input-file out read-json))
  (check-equal? (hash-ref (hash-ref js 'summary) 'files_skipped_by_profile) 1))

(test-case "real runner keeps the forward declaration order unavailable"
  (define file
    (write-test! "forward-terminal.rkt"
                 (list "@suite unit" "@speed fast" "@requires fs" "@requires terminal")))
  (define-values (code stdout stderr out) (runner-json! file "forward-terminal"))
  (check-equal? code 0 stderr)
  (check-regexp-match #rx"Skipped by profile: 1" stdout))

(test-case "valid single multi-token requirement and accumulated covers are preserved"
  (define file
    (write-test! "multi-token.rkt"
                 (list "@suite unit"
                       "@speed fast"
                       "@requires fs terminal"
                       "@covers agent/loop.rkt"
                       "@covers agent/blackboard.rkt")))
  (define-values (code stdout stderr out) (runner-json! file "multi-token"))
  (check-equal? code 0 stderr)
  (check-regexp-match #rx"Skipped by profile: 1" stdout)
  (clear-metadata-cache!)
  (define meta (get-file-metadata file #:root scratch))
  (check-equal? (hash-ref meta 'requires) '("fs" "terminal"))
  (check-equal? (hash-ref meta 'covers) '("agent/loop.rkt" "agent/blackboard.rkt")))

(with-handlers ([exn:fail? void])
  (delete-directory/files scratch))

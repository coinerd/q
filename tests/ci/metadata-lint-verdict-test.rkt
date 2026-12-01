;; @suite all
;; @speed fast
;; @boundary unit
;; @isolation process
;; @mutates temp
;; @requires fs

#lang racket/base

;; q/tests/ci/metadata-lint-verdict-test.rkt — Audit-Fixture #10061 (TEST-F01).
;;
;; PURPOSE: pin the EXIT VERDICT of the direct metadata-lint CLI
;;   racket scripts/run-tests/classify.rkt --lint-metadata
;; against temporary-root subprocess fixtures. This is the exact command
;; CI's blocking `metadata-lint` job runs (.github/workflows/ci.yml).
;;
;; DEFECT (Audit-Fixture TEST-F01, #10061): the direct CLI printed the
;; lint report but always exited 0, so invalid metadata could pass a
;; blocking gate. The compatibility facade (scripts/run-tests.rkt) and
;; the runner (scripts/run-tests/runner.rkt) already enforce
;; invalid_count > 0 -> exit 1; the direct CLI must share that verdict
;; semantics (same command, same enforcement, no gate-shaped branch).
;;
;; Fixtures (temporary root passed via --root; only <root>/tests is
;; scanned, so no repository copy is needed):
;;   valid metadata                  -> exit 0
;;   invalid @suite value            -> exit 1
;;   invalid @requires token         -> exit 1
;;   invalid @isolation value        -> exit 1
;;   missing required tag (warning)  -> exit 0  (warnings never fail)
;;   empty tests/ (negative control) -> exit 0
;;
;; RED on 265f19de8b90168b8775a33f932098e2cf343525: all three invalid
;; cases exited 0. GREEN after the verdict fix in scripts/run-tests/
;; classify.rkt.

(require rackunit
         racket/file
         racket/path
         racket/port
         racket/string
         racket/system)

;; ------------------------------------------------------------
;; Paths (module source location, same technique as the W0
;; discovery-parity fixture test)
;; ------------------------------------------------------------

(define this-file
  (let ([src (syntax-source #'here)])
    (cond
      [(path? src) (simplify-path (path->complete-path src))]
      [else (simplify-path (find-system-path 'run-file))])))
(define repo-root (simplify-path (build-path (path-only this-file) 'up 'up)))
(define classify-script (build-path repo-root "scripts" "run-tests" "classify.rkt"))

;; ------------------------------------------------------------
;; Fixtures
;; ------------------------------------------------------------

(define header-sample
  (string-append "#lang racket/base\n"
                 ";; @suite all\n"
                 ";; @speed fast\n"
                 "(module test racket/base\n  (require rackunit)\n  (check-true #t))\n"))

(define (sample-with-header . tag-lines)
  (string-append "#lang racket/base\n"
                 (string-append* (for/list ([t (in-list tag-lines)])
                                   (format ";; @~a\n" t)))
                 "(module test racket/base\n  (require rackunit)\n  (check-true #t))\n"))

;; make-lint-root! : tag (or/c string? #f) -> path?
;;   Fresh temporary repository root with tests/sample-test.rkt holding
;;   `content` (or an empty tests/ directory for the negative control).
(define (make-lint-root! tag content)
  (define root (make-temporary-file (format "q-lint-verdict-~a-~~a" tag) 'directory))
  (make-directory* (build-path root "tests"))
  (when content
    (display-to-file content (build-path root "tests" "sample-test.rkt") #:exists 'replace))
  root)

;; run-direct-lint : path? -> (values exit-code stdout stderr)
;;   Runs the exact direct CLI command CI uses, from the root, with an
;;   explicit --root (identical inventory either way; pinned by
;;   tests/ci/metadata-discovery-test.rkt).
(define (run-direct-lint root)
  (define racket-bin
    (or (find-executable-path "racket") (error 'metadata-lint-verdict-test "racket not on PATH")))
  (define-values (proc out in err)
    (parameterize ([current-directory root])
      (subprocess #f
                  #f
                  #f
                  racket-bin
                  (path->string classify-script)
                  "--lint-metadata"
                  "--root"
                  (path->string root))))
  (close-output-port in)
  (define stdout (port->string out))
  (define stderr (port->string err))
  (subprocess-wait proc)
  (values (subprocess-status proc) stdout stderr))

(define (check-verdict! tag content expected-code)
  (define root (make-lint-root! tag content))
  (define-values (code stdout stderr) (run-direct-lint root))
  (check-equal? code
                expected-code
                (format "~a: expected exit ~a, got ~a; stderr: ~a"
                        tag
                        expected-code
                        code
                        (string-replace stderr "\n" " ")))
  (when (= expected-code 1)
    ;; The blocking verdict must still carry the report: the aggregate
    ;; line and at least one error-kind finding stay visible on stdout.
    (check-true (string-contains? stdout "invalid=")
                (format "~a: aggregate line missing from report" tag))
    (check-true (string-contains? stdout "error @") (format "~a: no error finding reported" tag)))
  (with-handlers ([exn:fail? void])
    (delete-directory/files root)))

;; ------------------------------------------------------------
;; Exit-verdict fixtures (the #10061 defect)
;; ------------------------------------------------------------

(test-case "direct metadata lint: valid metadata exits 0"
  (check-verdict! "valid" header-sample 0))

(test-case "direct metadata lint: invalid @suite value exits 1"
  (check-verdict! "invalid-suite" (sample-with-header "suite nosuchsuite" "speed fast") 1))

(test-case "direct metadata lint: invalid @requires token exits 1"
  (check-verdict! "invalid-requires"
                  (sample-with-header "suite all" "speed fast" "requires telepathy")
                  1))

(test-case "direct metadata lint: invalid @isolation value exits 1"
  (check-verdict! "invalid-isolation"
                  (sample-with-header "suite all" "speed fast" "isolation quantum")
                  1))

(test-case "direct metadata lint: missing required tag warns and exits 0"
  ;; Only @suite present: @speed is a missing-required WARNING, and
  ;; warnings never fail the lint (facade/runner contract).
  (check-verdict! "missing-required" (sample-with-header "suite all") 0))

(test-case "direct metadata lint: empty tests/ exits 0 (negative control)"
  (check-verdict! "empty" #f 0))

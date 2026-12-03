;; @speed slow
;; @suite default
;; @boundary integration
;; @isolation process
;; @mutates temp

#lang racket/base

;; q/tests/test-lint-all.rkt — Audit-Fixture #10075 (TEST-F04).
;;
;; PURPOSE: pin the fail-closed selection and missing-script contract of
;;   racket scripts/lint-all.rkt
;; against temporary-root subprocess fixtures with stub check scripts.
;;
;; DEFECTS (Audit-Fixture TEST-F04, #10075):
;;   1. An unknown --only token selected zero checks and the runner
;;      exited 0 ("0 checks" success).
;;   2. Only the "--only=a,b" spelling was parsed; the documented
;;      "--only a,b" spelling silently ran ALL checks.
;;   3. A missing MANDATORY script was [SKIP]-warned (exit 0) instead of
;;      failing; a blocking gate could pass with its checker absent.
;;
;; Fixtures run the real runner from a temporary root: check scripts are
;; resolved relative to the CWD, so stub scripts written into
;; <root>/scripts/ give deterministic PASS/FAIL, and absent scripts give
;; deterministic missing-script behavior.
;;
;; Advisory semantics are preserved throughout: advisory checks stay
;; non-blocking on failure AND on a missing script.

(require rackunit
         racket/file
         racket/path
         racket/port
         racket/string
         racket/system)

;; ------------------------------------------------------------
;; Fixture helpers
;; ------------------------------------------------------------

(define this-file
  (let ([src (syntax-source #'here)])
    (cond
      [(path? src) (simplify-path (path->complete-path src))]
      [else (simplify-path (find-system-path 'run-file))])))
(define repo-root (simplify-path (build-path (path-only this-file) 'up)))
(define lint-all-script (build-path repo-root "scripts" "lint-all.rkt"))

(define (make-root!)
  (make-temporary-file "q-lint-all-~a" 'directory))

;; Stub script: a check script that exits with the given code. The runner
;; resolves scripts relative to the root's scripts/ directory.
(define (write-stub! root name exit-code)
  (make-directory* (build-path root "scripts"))
  (define p (build-path root "scripts" name))
  (display-to-file (string-append "#lang racket/base\n" (format "(exit ~a)\n" exit-code))
                   p
                   #:exists 'replace)
  p)

;; run-lint-all : root (listof string?) -> (values code stdout stderr)
(define (run-lint-all root args)
  (define racket-bin (or (find-executable-path "racket") (error 'test-lint-all "racket not on PATH")))
  (define-values (proc out in err)
    (parameterize ([current-directory root])
      (apply subprocess #f #f #f racket-bin (path->string lint-all-script) args)))
  (close-output-port in)
  (define stdout (port->string out))
  (define stderr (port->string err))
  (subprocess-wait proc)
  (values (subprocess-status proc) stdout stderr))

(define (banner-checks stdout)
  ;; "── q CI Lint (N checks) ──"
  (for/first ([line (in-list (string-split stdout "\n"))]
              #:when (string-contains? line "q CI Lint ("))
    line))

;; Sentinel stub: writes a marker file when the checker actually executes.
(define (write-sentinel-stub! root name marker)
  (make-directory* (build-path root "scripts"))
  (define p (build-path root "scripts" name))
  (display-to-file
   (format
    "#lang racket/base\n(require racket/file)\n(display-to-file \"ran\" ~s #:exists 'replace)\n(exit 0)\n"
    (path->string marker))
   p
   #:exists 'replace)
  p)

;; ------------------------------------------------------------
;; Selection contract (fail closed)
;; ------------------------------------------------------------

(test-case "unknown --only token fails closed"
  (define root (make-root!))
  (dynamic-wind
   void
   (lambda ()
     (define-values (code stdout stderr) (run-lint-all root '("--only=nonexistent-check")))
     (check-equal? code 1 "an unknown --only token must not succeed")
     (check-true (string-contains? stderr "nonexistent-check") "the unknown token must be reported"))
   (lambda ()
     (with-handlers ([exn:fail? void])
       (delete-directory/files root)))))

(test-case "empty --only selection fails closed"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define-values (code stdout stderr) (run-lint-all root '("--only=")))
                  (check-equal? code 1 "an empty --only selection must not succeed"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "mixed known/unknown --only selection fails closed"
  (define root (make-root!))
  (dynamic-wind
   void
   (lambda ()
     (write-stub! root "lint-format.rkt" 0)
     (define-values (code stdout stderr) (run-lint-all root '("--only=format,nonexistent-check")))
     (check-equal? code 1 "a mixed --only selection must not succeed")
     (check-true (string-contains? stderr "nonexistent-check") "the unknown token must be reported")
     ;; A mutating lint must not partially run: validation happens before
     ;; any check executes.
     (check-false (string-contains? stdout "[PASS]") "no check may run on an invalid selection"))
   (lambda ()
     (with-handlers ([exn:fail? void])
       (delete-directory/files root)))))

(test-case "documented space spelling --only a,b filters checks"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  ;; Only the format stub exists; selecting the single-check subset must
                  ;; show exactly one check in the banner (the documented spelling used
                  ;; to be ignored and ran ALL checks).
                  (write-stub! root "lint-format.rkt" 0)
                  (define-values (code stdout stderr) (run-lint-all root '("--only" "format")))
                  (check-true (string-contains? (banner-checks stdout) "q CI Lint (1 checks)")
                              (format "space spelling must filter; stderr: ~a" stderr)))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "space spelling with unknown token fails closed"
  (define root (make-root!))
  (dynamic-wind
   void
   (lambda ()
     (define-values (code stdout stderr) (run-lint-all root '("--only" "nonexistent-check")))
     (check-equal? code 1 "unknown token via space spelling must not succeed")
     (check-true (string-contains? stderr "nonexistent-check") "the unknown token must be reported"))
   (lambda ()
     (with-handlers ([exn:fail? void])
       (delete-directory/files root)))))

(test-case "trailing bare --only fails closed and runs nothing"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (write-stub! root "lint-format.rkt" 0)
                  (define-values (code stdout stderr) (run-lint-all root '("--only")))
                  (check-equal? code 1 "a trailing bare --only must not succeed")
                  (check-true (string-contains? stderr "comma-separated")
                              "the usage error must name the required form")
                  (check-false (string-contains? stdout "[PASS]")
                               "no check may run on a bare --only"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

;; ------------------------------------------------------------
;; Duplicate selectors (audit TEST-F04-N01 / #10112)
;; ------------------------------------------------------------

(test-case "duplicate selector in --only= list fails closed and runs no checker"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define marker (build-path root "format-ran"))
                  (write-sentinel-stub! root "lint-format.rkt" marker)
                  (define-values (code stdout stderr) (run-lint-all root '("--only=format,format")))
                  (check-equal? code 1 "a duplicate selector must not succeed")
                  (check-true (string-contains? stderr "duplicate") "the duplicate must be reported")
                  (check-false (file-exists? marker) "no checker may run on a duplicate selection"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "duplicate selector in bare --only list fails closed and runs no checker"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define marker (build-path root "format-ran"))
                  (write-sentinel-stub! root "lint-format.rkt" marker)
                  (define-values (code stdout stderr) (run-lint-all root '("--only" "format,format")))
                  (check-equal? code 1 "a duplicate selector in the space spelling must not succeed")
                  (check-true (string-contains? stderr "duplicate") "the duplicate must be reported")
                  (check-false (file-exists? marker) "no checker may run on a duplicate selection"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "duplicate invalid selectors fail closed and run no checker"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define marker (build-path root "format-ran"))
                  (write-sentinel-stub! root "lint-format.rkt" marker)
                  (define-values (code stdout stderr)
                    (run-lint-all root '("--only=nonexistent-check,nonexistent-check")))
                  (check-equal? code 1 "duplicate unknown selectors must not succeed")
                  (check-true (string-contains? stderr "duplicate") "the duplicate must be reported")
                  (check-false (file-exists? marker) "no checker may run on a duplicate selection"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "repeated bare --only flags fail closed and run no checker"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define marker (build-path root "format-ran"))
                  (write-sentinel-stub! root "lint-format.rkt" marker)
                  (define-values (code stdout stderr)
                    (run-lint-all root '("--only" "format" "--only" "format")))
                  (check-equal? code 1 "repeated --only flags must not succeed")
                  (check-true (string-contains? stderr "duplicate") "the duplicate must be reported")
                  (check-false (file-exists? marker) "no checker may run on a duplicate selection"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "repeated --only= flags fail closed and run no checker"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define marker (build-path root "format-ran"))
                  (write-sentinel-stub! root "lint-format.rkt" marker)
                  (define-values (code stdout stderr)
                    (run-lint-all root '("--only=format" "--only=format")))
                  (check-equal? code 1 "repeated --only= flags must not succeed")
                  (check-true (string-contains? stderr "duplicate") "the duplicate must be reported")
                  (check-false (file-exists? marker) "no checker may run on a duplicate selection"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

;; ------------------------------------------------------------
;; Missing-script contract (mandatory fails, advisory warns)
;; ------------------------------------------------------------

(test-case "missing mandatory scripts fail closed"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  ;; Only the advisory "audit" stub exists; every mandatory script is
                  ;; missing. The runner used to SKIP-warn all of them and exit 0.
                  (write-stub! root "audit-project.rkt" 0)
                  (define-values (code stdout stderr) (run-lint-all root '()))
                  (check-equal? code 1 "missing mandatory scripts must fail the runner")
                  (check-true (string-contains? stdout "[FAIL]")
                              "at least one mandatory script must be reported as failed"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "missing advisory script stays non-blocking (negative control)"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (define-values (code stdout stderr) (run-lint-all root '("--only=audit")))
                  (check-equal? code 0 "a missing advisory script must stay non-blocking")
                  (check-true (string-contains? stdout "[SKIP]")
                              "the missing advisory script must be reported as skipped"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

;; ------------------------------------------------------------
;; Valid subsets and advisory semantics (controls)
;; ------------------------------------------------------------

(test-case "valid subset passes with passing stub (control)"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (write-stub! root "lint-format.rkt" 0)
                  (define-values (code stdout stderr) (run-lint-all root '("--only=format")))
                  (check-equal? code 0 (format "valid subset must pass; stderr: ~a" stderr))
                  (check-true (string-contains? stdout "[PASS] format") "format must report PASS"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "valid subset fails with failing mandatory stub (control)"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (write-stub! root "lint-format.rkt" 1)
                  (define-values (code stdout stderr) (run-lint-all root '("--only=format")))
                  (check-equal? code 1 "a failing mandatory check must fail the runner"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

(test-case "advisory check failure stays non-blocking (control)"
  (define root (make-root!))
  (dynamic-wind void
                (lambda ()
                  (write-stub! root "audit-project.rkt" 1)
                  (define-values (code stdout stderr) (run-lint-all root '("--only=audit")))
                  (check-equal? code 0 "an advisory failure must stay non-blocking")
                  (check-true (string-contains? stdout "[WARN]") "advisory failure must report WARN"))
                (lambda ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))

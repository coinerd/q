#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit

;; tests/test-git-inspect.rkt — v1.02.09 W2 coverage for the read-only
;; git-inspect native tool. All fixtures are created locally with `git init`
;; and one benign commit; no historical command is ever executed.

(require rackunit
         racket/file
         racket/system
         "../tools/builtins/git-inspect.rkt"
         "../tools/tool-classification.rkt"
         "../tools/registry-table.rkt"
         "../tools/tool.rkt"
         (only-in "../tools/tool-struct.rkt"
                  tool-name
                  tool-schema
                  tool-required-capability
                  tool-dangerous?
                  tool-externalizable?
                  tool-mutates-filesystem?
                  tool-prompt-guidelines)
         (only-in "../runtime/safe-mode.rkt" current-safe-mode current-safe-mode-config project-root))

;; ---------------------------------------------------------------
;; Local, benign fixture (git init + one commit)
;; ---------------------------------------------------------------
(define git-bin (find-executable-path "git"))
(define repo-dir (make-temporary-file "git-inspect-repo-~a" 'directory))
(define outside-dir (make-temporary-file "git-inspect-outside-~a" 'directory))
(define repo-str (path->string repo-dir))
(define outside-str (path->string outside-dir))
(define commit-subject "benign-local-fixture-commit-with-a-long-subject-line")

(define (git-ok? . args)
  (zero? (parameterize ([current-directory repo-dir])
           (apply system*/exit-code git-bin args))))

(check-true (git-ok? "init" "-q") "git init must succeed")
(check-true (git-ok? "config" "user.email" "fixture@example.invalid"))
(check-true (git-ok? "config" "user.name" "fixture"))
(call-with-output-file (build-path repo-dir "fixture.txt")
                       (lambda (out) (displayln "fixture content" out))
                       #:exists 'replace)
(check-true (git-ok? "add" "fixture.txt"))
(check-true (git-ok? "commit" "-qm" commit-subject))

(define (git-capture . args)
  (define out (open-output-string))
  (define code
    (parameterize ([current-directory repo-dir]
                   [current-output-port out])
      (apply system*/exit-code git-bin args)))
  (values code (get-output-string out)))

(define (error-text tool-result)
  (hash-ref (car (tool-result-content tool-result)) 'text))

;; ---------------------------------------------------------------
;; Metadata: schema, capability, classification, registry derivation
;; ---------------------------------------------------------------
(test-case "git-inspect: schema declares required subcommand enum and bounds"
  (define reg (make-tool-registry))
  (register-tools-from-specs! reg tool-specs #:only '("git-inspect"))
  (define t (lookup-tool reg "git-inspect"))
  (check-not-false t)
  (check-equal? (tool-name t) "git-inspect")
  (define schema (tool-schema t))
  (check-equal? (hash-ref schema 'type) "object")
  (check-equal? (hash-ref schema 'required) '("subcommand"))
  (define props (hash-ref schema 'properties))
  (check-equal? (hash-ref (hash-ref props 'subcommand) 'enum)
                '("status" "log" "diff" "show" "rev-parse"))
  (check-equal? (hash-ref (hash-ref props 'args) 'type) "array")
  (check-equal? (hash-ref (hash-ref (hash-ref props 'args) 'items) 'type) "string")
  (check-equal? (hash-ref (hash-ref props 'max-output-bytes) 'maximum) 262144)
  (check-equal? (hash-ref (hash-ref props 'timeout-seconds) 'maximum) 60)
  (check-equal? (hash-ref (hash-ref props 'path) 'type) "string"))

(test-case "git-inspect: read-only capability and auto-approved classification"
  (define reg (make-tool-registry))
  (register-tools-from-specs! reg tool-specs #:only '("git-inspect"))
  (define t (lookup-tool reg "git-inspect"))
  (check-not-false t)
  (check-equal? (tool-required-capability t) 'read-only)
  (check-eq? (classify-tool-by-name "git-inspect") 'auto-approved)
  (check-true (tool-name-auto-approved? "git-inspect"))
  (check-false (tool-dangerous? t))
  (check-false (tool-externalizable? t))
  (check-false (tool-mutates-filesystem? t))
  (check-true (string? (tool-prompt-guidelines t))))

(test-case "git-inspect: classified in the full registered parity table"
  (define reg (make-tool-registry))
  (register-tools-from-specs! reg tool-specs)
  (check-not-false (lookup-tool reg "git-inspect"))
  (check-not-false (member "git-inspect" (all-classified-tool-names) string=?)))

;; ---------------------------------------------------------------
;; Fail-closed validation
;; ---------------------------------------------------------------
(test-case "git-inspect: rejects a non-enum (mutating) subcommand"
  (for ([sub '("push" "reset" "clean" "checkout" "commit" "--exec" "")])
    (define r (tool-git-inspect (hasheq 'subcommand sub 'path repo-str)))
    (check-true (tool-result-is-error? r) (format "~a must be rejected" sub))
    (check-true (string-contains? (error-text r) "subcommand"))))

(test-case "git-inspect: rejects a missing subcommand"
  (define r (tool-git-inspect (hasheq 'path repo-str)))
  (check-true (tool-result-is-error? r))
  (check-true (string-contains? (error-text r) "subcommand")))

(test-case "git-inspect: rejects flags outside the per-subcommand allowlist"
  (for ([flag '("--output=/tmp/pwned" "--exec=id"
                                      "--upload-pack=sh"
                                      "-c"
                                      "--force"
                                      "rm -rf /"
                                      "-n 3"
                                      "--")])
    (define r (tool-git-inspect (hasheq 'subcommand "status" 'args (list flag) 'path repo-str)))
    (check-true (tool-result-is-error? r) (format "~a must be rejected" flag))
    (check-true (string-contains? (error-text r) "not allowed"))))

(test-case "git-inspect: rejects flags valid for other subcommands"
  ;; --cached belongs to diff, not status; --stat does not belong to rev-parse.
  (for ([pair '((status "--cached") (rev-parse "--stat") (show "--graph"))])
    (define r
      (tool-git-inspect (hasheq 'subcommand (car pair) 'args (list (cadr pair)) 'path repo-str)))
    (check-true (tool-result-is-error? r))))

(test-case "git-inspect: rejects out-of-range bounds"
  (check-true (tool-result-is-error?
               (tool-git-inspect
                (hasheq 'subcommand "status" 'path repo-str 'max-output-bytes 262145))))
  (check-true (tool-result-is-error?
               (tool-git-inspect (hasheq 'subcommand "status" 'path repo-str 'timeout-seconds 61))))
  (check-true (tool-result-is-error?
               (tool-git-inspect (hasheq 'subcommand "status" 'path repo-str 'max-output-bytes 0)))))

(test-case "git-inspect: safe mode denies a path outside the project root"
  (parameterize ([current-safe-mode-config #f]
                 [current-safe-mode #t]
                 [project-root repo-dir])
    (define r (tool-git-inspect (hasheq 'subcommand "status" 'path outside-str)))
    (check-true (tool-result-is-error? r))
    (check-true (string-contains? (error-text r) "not allowed"))))

;; ---------------------------------------------------------------
;; Structured results on the benign fixture
;; ---------------------------------------------------------------
(test-case "git-inspect: structured result for status and no repo mutation"
  (define-values (before-code before) (git-capture "status" "--porcelain"))
  (check-eqv? before-code 0)
  (check-equal? before "")
  (define r (tool-git-inspect (hasheq 'subcommand "status" 'path repo-str 'args '("--short"))))
  (check-false (tool-result-is-error? r))
  (define c (tool-result-content r))
  (check-true (hash? c))
  (for ([key '(subcommand ok output stderr truncated? exit-code)])
    (check-true (hash-has-key? c key) (format "missing result key: ~a" key)))
  (check-equal? (hash-ref c 'subcommand) "status")
  (check-true (hash-ref c 'ok))
  (check-false (hash-ref c 'truncated?))
  (check-eqv? (hash-ref c 'exit-code) 0)
  (check-true (string? (hash-ref c 'output)))
  (check-true (string? (hash-ref c 'stderr)))
  ;; Advisory-independent: read-only inspection leaves the worktree untouched.
  (define-values (after-code after) (git-capture "status" "--porcelain"))
  (check-eqv? after-code 0)
  (check-equal? after before))

(test-case "git-inspect: log output is real and bounded fields are typed"
  (define r (tool-git-inspect (hasheq 'subcommand "log" 'path repo-str 'args '("--oneline"))))
  (check-false (tool-result-is-error? r))
  (define c (tool-result-content r))
  (check-true (hash-ref c 'ok))
  (check-true (string-contains? (hash-ref c 'output) commit-subject))
  (check-eqv? (hash-ref c 'exit-code) 0))

(test-case "git-inspect: other read-only subcommands work"
  (define show-r (tool-git-inspect (hasheq 'subcommand "show" 'path repo-str 'args '("--stat"))))
  (check-false (tool-result-is-error? show-r))
  (check-true (hash-ref (tool-result-content show-r) 'ok))
  (define diff-r (tool-git-inspect (hasheq 'subcommand "diff" 'path repo-str 'args '("--stat"))))
  (check-false (tool-result-is-error? diff-r))
  (check-true (hash-ref (tool-result-content diff-r) 'ok))
  (define rev-r
    (tool-git-inspect (hasheq 'subcommand "rev-parse" 'path repo-str 'args '("--show-toplevel"))))
  (check-false (tool-result-is-error? rev-r))
  (check-true (string-contains? (hash-ref (tool-result-content rev-r) 'output) repo-str)))

(test-case "git-inspect: bounded output truncation"
  (define cap 12)
  (define r
    (tool-git-inspect
     (hasheq 'subcommand "log" 'path repo-str 'args '("--oneline") 'max-output-bytes cap)))
  (check-false (tool-result-is-error? r))
  (define c (tool-result-content r))
  (check-true (hash-ref c 'truncated?))
  (check-true (<= (string-length (hash-ref c 'output)) cap))
  (check-true (> (string-length (hash-ref c 'output)) 0))
  ;; Truncation is observation-only: the repo is unchanged.
  (define-values (code status) (git-capture "status" "--porcelain"))
  (check-eqv? code 0)
  (check-equal? status ""))

(test-case "git-inspect: fixture cleanup"
  (with-handlers ([exn:fail? void])
    (delete-directory/files repo-dir))
  (with-handlers ([exn:fail? void])
    (delete-directory/files outside-dir)))

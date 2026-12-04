#lang racket/base

;; @suite release-smoke
;; @speed fast
;; @boundary integration
;; TEST-F02-N1 (#10130): hosted release producer lineage reaches the real
;; generator and verifier. The workflow fixture is the checked-in release
;; workflow; run values are concrete substitutions of its GitHub expressions.

(require rackunit
         json
         racket/file
         racket/path
         racket/runtime-path
         racket/port
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define-runtime-path workflow "../.github/workflows/release-core.yml")
(define-runtime-path generator "../scripts/gen-release-manifest.rkt")
(define-runtime-path verifier "../scripts/verify-release-bundle.rkt")

(define full-sha "abcdef0123456789abcdef0123456789abcdef01")
(define tag-object "fedcba9876543210fedcba9876543210fedcba98")
(define hosted-run-id "47213854017")
(define hosted-server "https://github.com")
(define hosted-repo "coinerd/q")
(define hosted-run-url (format "~a/~a/actions/runs/~a" hosted-server hosted-repo hosted-run-id))

(define lineage-keys
  (list "Q_RELEASE_WORKFLOW_RUN_ID"
        "Q_RELEASE_WORKFLOW_RUN_URL"
        "Q_RELEASE_WORKFLOW_SOURCE_SHA"
        "Q_RELEASE_TOOLING_SHA"
        "Q_RELEASE_DATE"
        "GITHUB_RUN_ID"
        "GITHUB_SERVER_URL"
        "GITHUB_REPOSITORY"))

(define (producer-env #:run-id [run-id #f] #:run-url [run-url #f])
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([key (in-list lineage-keys)])
    (environment-variables-set! env (string->bytes/utf-8 key) #f))
  (environment-variables-set! env #"Q_RELEASE_WORKFLOW_SOURCE_SHA" (string->bytes/utf-8 full-sha))
  (environment-variables-set! env #"Q_RELEASE_TOOLING_SHA" (string->bytes/utf-8 full-sha))
  (environment-variables-set! env #"Q_RELEASE_DATE" #"2026-07-30")
  (when run-id
    (environment-variables-set! env #"Q_RELEASE_WORKFLOW_RUN_ID" (string->bytes/utf-8 run-id)))
  (when run-url
    (environment-variables-set! env #"Q_RELEASE_WORKFLOW_RUN_URL" (string->bytes/utf-8 run-url)))
  env)

(define (run-script script args env)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-environment-variables env]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (apply system*/exit-code (find-executable-path "racket") (path->string script) args)))
  (values status (get-output-string stdout) (get-output-string stderr)))

(define (make-bundle!)
  (define dir (make-temporary-file "q-producer-~a" 'directory))
  (define source (build-path dir "q"))
  (define tarball (build-path dir "q-1.2.3.tar.gz"))
  (define manifest (build-path dir "release-manifest.json"))
  (make-directory source)
  (call-with-output-file (build-path source "README.md")
                         #:exists 'truncate
                         (lambda (out) (display "producer fixture" out)))
  (check-equal? (system*/exit-code (find-executable-path "tar") "czf" tarball "-C" dir "q") 0)
  (values dir tarball manifest))

(define (generate! tarball manifest env)
  (define-values (status stdout stderr)
    (run-script generator
                (list "--version"
                      "1.2.3"
                      "--tag"
                      "v1.2.3"
                      "--commit"
                      full-sha
                      "--tag-commit"
                      full-sha
                      "--tag-object"
                      tag-object
                      (path->string tarball))
                env))
  (check-equal? status 0 stderr)
  (call-with-output-file manifest #:exists 'truncate (lambda (out) (display stdout out)))
  (string->jsexpr stdout))

(define (verify! tarball manifest env)
  (run-script verifier
              (list "--version"
                    "1.2.3"
                    "--tag"
                    "v1.2.3"
                    "--commit"
                    full-sha
                    "--tag-object"
                    tag-object
                    (path->string tarball)
                    (path->string manifest))
              env))

(define (mutate-field! manifest original field value)
  (define provenance (hash-ref original 'provenance))
  (define mutated (hash-set original 'provenance (hash-set provenance field value)))
  (call-with-output-file manifest
                         #:exists 'truncate
                         (lambda (out) (display (jsexpr->string mutated) out))))

(define workflow-text (file->string workflow))

(define (step-blocks text)
  (regexp-split #rx"\n      - " text))

(define (workflow-steps text needle)
  (filter (lambda (block) (string-contains? block needle)) (step-blocks text)))

(test-case "release workflow exports the hosted run identity to every step"
  (define env-block (cadr (regexp-match #rx"\nenv:\n((  [^\n]*\n)+)" workflow-text)))
  (check-regexp-match #rx"Q_RELEASE_WORKFLOW_RUN_ID: \\$\\{\\{ github\\.run_id \\}\\}" env-block)
  (define run-url-expr
    "${{ github.server_url }}/${{ github.repository }}/actions/runs/${{ github.run_id }}")
  (check-true (string-contains? env-block
                                (string-append "Q_RELEASE_WORKFLOW_RUN_URL: " run-url-expr)))
  (for ([needle (in-list '("gen-release-manifest.rkt" "verify-release-bundle.rkt"))])
    (define steps (workflow-steps workflow-text needle))
    (check-true (positive? (length steps)) (format "no step for ~a" needle))
    ;; Top-level env applies to all steps; no step may shadow the trusted pair
    ;; with a local sentinel or a different run value.
    (for ([step (in-list steps)])
      (check-false (regexp-match? #rx"Q_RELEASE_WORKFLOW_RUN_(ID|URL):" step)))))

(test-case "hosted producer run identity is recorded and verified end to end"
  (define-values (dir tarball manifest) (make-bundle!))
  (dynamic-wind void
                (lambda ()
                  (define env (producer-env #:run-id hosted-run-id #:run-url hosted-run-url))
                  (define generated (generate! tarball manifest env))
                  (define provenance (hash-ref generated 'provenance))
                  (check-equal? (hash-ref provenance 'workflow_run_id) hosted-run-id)
                  (check-equal? (hash-ref provenance 'workflow_run_url) hosted-run-url)
                  (define-values (status stdout stderr) (verify! tarball manifest env))
                  (check-equal? status 0 (string-append stdout stderr)))
                (lambda () (delete-directory/files dir))))

(test-case "hosted producer mismatch and missing identity are rejected"
  (define-values (dir tarball manifest) (make-bundle!))
  (dynamic-wind void
                (lambda ()
                  (define env (producer-env #:run-id hosted-run-id #:run-url hosted-run-url))
                  (define generated (generate! tarball manifest env))
                  (mutate-field! manifest generated 'workflow_run_id "99999999999")
                  (define-values (mismatch-status mismatch-out mismatch-err)
                    (verify! tarball manifest env))
                  (check-not-equal? mismatch-status 0 (string-append mismatch-out mismatch-err))
                  (check-regexp-match #rx"workflow_run_id" (string-append mismatch-out mismatch-err))
                  (define generated-again (generate! tarball manifest env))
                  (mutate-field! manifest
                                 generated-again
                                 'workflow_run_url
                                 (format "~a/~a/actions/runs/99999999999" hosted-server hosted-repo))
                  (define-values (url-status url-out url-err) (verify! tarball manifest env))
                  (check-not-equal? url-status 0 (string-append url-out url-err))
                  (check-regexp-match #rx"workflow_run_url" (string-append url-out url-err))
                  (define-values (missing-status missing-out missing-err)
                    (verify! tarball manifest (producer-env #:run-id hosted-run-id)))
                  (check-not-equal? missing-status 0 (string-append missing-out missing-err))
                  (check-regexp-match #rx"trusted producer" (string-append missing-out missing-err)))
                (lambda () (delete-directory/files dir))))

(test-case "local and dry-run recovery keep explicit sentinels"
  (define-values (dir tarball manifest) (make-bundle!))
  (dynamic-wind void
                (lambda ()
                  (define local-env (producer-env))
                  (define local (generate! tarball manifest local-env))
                  (define local-provenance (hash-ref local 'provenance))
                  (check-equal? (hash-ref local-provenance 'workflow_run_id) "local")
                  (check-equal? (hash-ref local-provenance 'workflow_run_url) "local")
                  (define-values (local-status local-out local-err)
                    (verify! tarball manifest local-env))
                  (check-equal? local-status 0 (string-append local-out local-err))
                  (define dry-env (producer-env #:run-id "dry-run" #:run-url "dry-run"))
                  (define dry (generate! tarball manifest dry-env))
                  (define dry-provenance (hash-ref dry 'provenance))
                  (check-equal? (hash-ref dry-provenance 'workflow_run_id) "dry-run")
                  (check-equal? (hash-ref dry-provenance 'workflow_run_url) "dry-run"))
                (lambda () (delete-directory/files dir))))

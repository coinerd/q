#lang racket/base

;; @suite release-smoke
;; @speed fast
;; @boundary integration
;; #10111 (v1.01.02 B7/W6, TEST-F02-N1): release-bundle run-lineage provenance.
;; A real bundle whose workflow run id/url is altered must fail verification when
;; the caller supplies explicit trusted-producer evidence; locally generated
;; (recovery) bundles must instead carry an explicit local sentinel.

(require rackunit
         json
         racket/file
         racket/path
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define-runtime-path generator "../scripts/gen-release-manifest.rkt")
(define-runtime-path verifier "../scripts/verify-release-bundle.rkt")

(define full-sha "abcdef0123456789abcdef0123456789abcdef01")
(define tag-object "fedcba9876543210fedcba9876543210fedcba98")
(define trusted-id "12345678901")
(define trusted-url "https://github.com/coinerd/q/actions/runs/12345678901")
(define mutated-id "99999999999")
(define mutated-url "https://github.com/coinerd/q/actions/runs/99999999999")

(define lineage-env-keys
  (list "Q_RELEASE_WORKFLOW_RUN_ID"
        "Q_RELEASE_WORKFLOW_RUN_URL"
        "Q_RELEASE_WORKFLOW_SOURCE_SHA"
        "Q_RELEASE_TOOLING_SHA"
        "Q_RELEASE_DATE"
        "GITHUB_RUN_ID"
        "GITHUB_SERVER_URL"
        "GITHUB_REPOSITORY"))

(define (env-with #:run-id [run-id #f] #:run-url [run-url #f])
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([key (in-list lineage-env-keys)])
    (environment-variables-set! env (string->bytes/utf-8 key) #f))
  ;; Pin the pre-existing source/tooling contract so inherited CI values cannot
  ;; influence these tests; this module only varies run-id/run-url lineage.
  (for ([key (in-list '("Q_RELEASE_WORKFLOW_SOURCE_SHA" "Q_RELEASE_TOOLING_SHA"))])
    (environment-variables-set! env (string->bytes/utf-8 key) (string->bytes/utf-8 full-sha)))
  (environment-variables-set! env #"Q_RELEASE_DATE" #"2026-07-29")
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

(define (make-real-bundle!)
  (define dir (make-temporary-file "q-lineage-~a" 'directory))
  (define root (build-path dir "q"))
  (define tarball (build-path dir "q-1.2.3.tar.gz"))
  (define manifest-path (build-path dir "release-manifest.json"))
  (make-directory root)
  (call-with-output-file (build-path root "README.md")
                         #:exists 'truncate
                         (lambda (out) (display "lineage fixture" out)))
  (check-equal? (system*/exit-code (find-executable-path "tar") "czf" tarball "-C" dir "q") 0)
  (values dir tarball manifest-path))

(define (generate-manifest! tarball manifest-path env)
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
  (call-with-output-file manifest-path #:exists 'truncate (lambda (out) (display stdout out)))
  (string->jsexpr stdout))

(define (mutate-lineage! manifest-path original field value)
  (define provenance (hash-ref original 'provenance))
  (define mutated (hash-set original 'provenance (hash-set provenance field value)))
  ;; The fixture changes exactly one lineage field; every other manifest value
  ;; (including the other provenance fields) stays byte-for-byte equivalent.
  (check-equal? (hash-remove original 'provenance) (hash-remove mutated 'provenance))
  (check-equal? (hash-remove provenance field) (hash-remove (hash-ref mutated 'provenance) field))
  (call-with-output-file manifest-path
                         #:exists 'truncate
                         (lambda (out) (display (jsexpr->string mutated) out))))

(define (verify-bundle-exit tarball manifest-path env)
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
                    (path->string manifest-path))
              env))

(test-case "unmodified real bundle passes under an explicit trusted producer"
  (define-values (dir tarball manifest-path) (make-real-bundle!))
  (define env (env-with #:run-id trusted-id #:run-url trusted-url))
  (dynamic-wind
   void
   (lambda ()
     (define original (generate-manifest! tarball manifest-path env))
     (check-equal? (hash-ref (hash-ref original 'provenance) 'workflow_run_id) trusted-id)
     (check-equal? (hash-ref (hash-ref original 'provenance) 'workflow_run_url) trusted-url)
     (define-values (status stdout stderr) (verify-bundle-exit tarball manifest-path env))
     (check-equal? status 0 (string-append stdout stderr)))
   (lambda () (delete-directory/files dir))))

(test-case "mutated workflow run id is rejected; all other manifest fields stay unchanged"
  (define-values (dir tarball manifest-path) (make-real-bundle!))
  (define env (env-with #:run-id trusted-id #:run-url trusted-url))
  (dynamic-wind void
                (lambda ()
                  (define original (generate-manifest! tarball manifest-path env))
                  (mutate-lineage! manifest-path original 'workflow_run_id mutated-id)
                  (define-values (status stdout stderr)
                    (verify-bundle-exit tarball manifest-path env))
                  (check-not-equal? status 0 (string-append stdout stderr))
                  (check-regexp-match #rx"workflow_run_id" (string-append stdout stderr)))
                (lambda () (delete-directory/files dir))))

(test-case "mutated workflow run url is rejected; all other manifest fields stay unchanged"
  (define-values (dir tarball manifest-path) (make-real-bundle!))
  (define env (env-with #:run-id trusted-id #:run-url trusted-url))
  (dynamic-wind void
                (lambda ()
                  (define original (generate-manifest! tarball manifest-path env))
                  (mutate-lineage! manifest-path original 'workflow_run_url mutated-url)
                  (define-values (status stdout stderr)
                    (verify-bundle-exit tarball manifest-path env))
                  (check-not-equal? status 0 (string-append stdout stderr))
                  (check-regexp-match #rx"workflow_run_url" (string-append stdout stderr)))
                (lambda () (delete-directory/files dir))))

(test-case "local recovery bundle passes with an explicit local provenance sentinel"
  (define-values (dir tarball manifest-path) (make-real-bundle!))
  (define env (env-with))
  (dynamic-wind void
                (lambda ()
                  (define original (generate-manifest! tarball manifest-path env))
                  (check-equal? (hash-ref (hash-ref original 'provenance) 'workflow_run_id) "local")
                  (check-equal? (hash-ref (hash-ref original 'provenance) 'workflow_run_url) "local")
                  (define-values (status stdout stderr)
                    (verify-bundle-exit tarball manifest-path env))
                  (check-equal? status 0 (string-append stdout stderr)))
                (lambda () (delete-directory/files dir))))

(test-case "unverified run lineage without trusted producer evidence is rejected"
  (define-values (dir tarball manifest-path) (make-real-bundle!))
  (define env (env-with))
  (dynamic-wind void
                (lambda ()
                  (define original (generate-manifest! tarball manifest-path env))
                  (mutate-lineage! manifest-path original 'workflow_run_id mutated-id)
                  (define-values (status stdout stderr)
                    (verify-bundle-exit tarball manifest-path env))
                  (check-not-equal? status 0 (string-append stdout stderr))
                  (check-regexp-match #rx"workflow_run_id" (string-append stdout stderr)))
                (lambda () (delete-directory/files dir))))

#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-lint-doc-freshness.rkt — Doc freshness lint tests (v0.54.6 W2)

(require rackunit
         rackunit/text-ui
         racket/file
         racket/port
         racket/system
         "../util/version.rkt")

(define q-root (simplify-path (build-path (syntax-source #'here) ".." "..")))
(define script-path (build-path q-root "scripts" "lint-doc-freshness.rkt"))

(define freshness-suite
  (test-suite "lint-doc-freshness tests"

    (test-case "version regex matches verified-against"
      (define m
        (regexp-match #rx"verified-against:[ ]*([0-9]+\\.[0-9]+\\.[0-9]+)"
                      "<!-- verified-against: 0.54.5 -->"))
      (check-not-false m)
      (check-equal? (cadr m) "0.54.5"))

    (test-case "version regex matches ## Version heading"
      (define m
        (regexp-match #rx"## Version[ \t]*\n+v?([0-9]+\\.[0-9]+\\.[0-9]+)" "## Version\n\nv0.54.5\n"))
      (check-not-false m)
      (check-equal? (cadr m) "0.54.5"))

    (test-case "version regex matches inline Q version"
      (define m
        (regexp-match #rx"[Qq] ([0-9]+\\.[0-9]+\\.[0-9]+)"
                      "Complete reference for all event types in Q 0.54.5."))
      (check-not-false m)
      (check-equal? (cadr m) "0.54.5"))

    (test-case "agent-harness-runbook exists with version marker"
      (define runbook (build-path q-root "docs" "agent-harness-runbook.md"))
      (check-true (file-exists? runbook))
      (define text (call-with-input-file runbook port->string))
      (check-regexp-match #rx"verified-against:[ ]*[0-9]+\\.[0-9]+\\.[0-9]+" text))

    (test-case "agent-harness-runbook documents background-gate pattern"
      (define runbook (build-path q-root "docs" "agent-harness-runbook.md"))
      (define text (call-with-input-file runbook port->string))
      (check-regexp-match #rx"nohup" text)
      (check-regexp-match #rx"MUST (Run|run) in the (Background|background)" text)
      (check-regexp-match #rx"VERDICT:" text))

    (test-case "agent-harness-runbook documents exit-137 interpretation"
      (define runbook (build-path q-root "docs" "agent-harness-runbook.md"))
      (define text (call-with-input-file runbook port->string))
      (check-regexp-match #rx"137" text)
      (check-regexp-match #rx"SIGKILL" text)
      (check-regexp-match #rx"T`-state|SIGSTOP" text))

    (test-case "agent-harness-runbook documents post-W1 timeout behavior"
      (define runbook (build-path q-root "docs" "agent-harness-runbook.md"))
      (define text (call-with-input-file runbook port->string))
      (check-regexp-match #rx"SIGTERM" text)
      (check-regexp-match #rx"SIGKILL" text)
      (check-regexp-match #rx"foreground timeout now returns a result" text))

    (test-case "canonical architecture path check fails on a stale module path"
      (define root (make-temporary-file "q-doc-paths-~a" 'directory))
      (dynamic-wind
       void
       (lambda ()
         (make-directory* (build-path root "scripts"))
         (make-directory* (build-path root "util"))
         (copy-file script-path (build-path root "scripts" "lint-doc-freshness.rkt"))
         (display-to-file (format "#lang racket/base\n(define q-version ~s)\n" q-version)
                          (build-path root "util" "version.rkt"))
         (for ([doc (in-list '("docs/install.md" "docs/getting-started/index.md"
                                                 "docs/extension-guide.md"
                                                 "docs/security-trust-model.md"
                                                 "docs/self-hosting.md"
                                                 "docs/style-guide.md"
                                                 "docs/trust-model.md"
                                                 "docs/workflow-testing.md"
                                                 "docs/architecture/overview.md"
                                                 "docs/event-taxonomy.md"
                                                 "docs/editing-rules.md"
                                                 "docs/agent-harness-runbook.md"))])
           (define target (build-path root doc))
           (make-directory* (path-only target))
           (display-to-file (format "<!-- verified-against: ~a -->\n" q-version) target))
         (display-to-file (format "<!-- verified-against: ~a -->\n`util/event-contracts.rkt`\n"
                                  q-version)
                          (build-path root "docs" "architecture" "overview.md")
                          #:exists 'replace)
         (define status
           (parameterize ([current-directory root]
                          [current-output-port (open-output-nowhere)]
                          [current-error-port (open-output-nowhere)])
             (system*/exit-code (find-executable-path "racket") "scripts/lint-doc-freshness.rkt")))
         (check-not-equal? status 0 "a stale canonical module path must fail the doc gate"))
       (lambda () (delete-directory/files root #:must-exist? #f))))

    (test-case "script runs and exits 0"
      (define-values (sp out in err)
        (parameterize ([current-directory q-root])
          (subprocess #f #f #f (find-executable-path "racket") (path->string script-path))))
      (close-output-port in)
      (subprocess-wait sp)
      (define code (subprocess-status sp))
      (close-input-port out)
      (close-input-port err)
      (check-equal? code 0))))

(run-tests freshness-suite)

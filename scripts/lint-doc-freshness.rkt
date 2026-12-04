#lang racket/base

;; scripts/lint-doc-freshness.rkt — Documentation freshness/drift checker (v0.54.6)
;;
;; Usage:
;;   racket scripts/lint-doc-freshness.rkt          # check all docs
;;   racket scripts/lint-doc-freshness.rkt --fix     # auto-fix version markers

(require racket/string
         racket/port
         racket/file
         racket/list)

;; Extract version from util/version.rkt source (avoids loading the module)
(define q-version
  (let ([src (file->string "util/version.rkt")])
    (define m (regexp-match #rx"\"([0-9]+\\.[0-9]+\\.[0-9]+)\"" src))
    (and m (cadr m))))

(define canonical-docs
  '("docs/install.md" "docs/getting-started/index.md"
                      "docs/extension-guide.md"
                      "docs/security-trust-model.md"
                      "docs/self-hosting.md"
                      "docs/style-guide.md"
                      "docs/trust-model.md"
                      "docs/workflow-testing.md"
                      "docs/architecture/overview.md"
                      "docs/event-taxonomy.md"
                      ;; v0.99.79 W2: safe Racket editing and recovery rules.
                      "docs/editing-rules.md"
                      ;; v0.99.77 W3: agent harness runbook (background-gate pattern,
                      ;; exit-137 interpretation, post-W1 timeout behavior).
                      "docs/agent-harness-runbook.md"))

;; ARC-F02-F03-R4 (#10132 follow-up): canonical architecture documentation
;; must not name non-existent module paths. Short bare filenames in examples
;; (for example `model.rkt`) are not module paths and are deliberately skipped.
(define architecture-docs '("docs/architecture/overview.md" "docs/architecture/gate-scope.md"))
(define documented-path-rx #px"`[A-Za-z0-9_./-]+\\.(?:rkt|rktd)`")

(define (documented-module-paths text)
  (for/list ([match (in-list (regexp-match* documented-path-rx text))]
             #:when (or (string-contains? match "/") (file-exists? match)))
    (substring match 1 (sub1 (string-length match)))))

(define (datum-module-paths datum)
  (cond
    [(and (string? datum) (string-suffix? datum ".rkt")) (list datum)]
    [(pair? datum) (append (datum-module-paths (car datum)) (datum-module-paths (cdr datum)))]
    [else '()]))

(define (policy-module-paths)
  (define policy-file "docs/architecture/dependency-policy.rktd")
  (if (file-exists? policy-file)
      (let ([policy (call-with-input-file policy-file read)])
        (append* (for/list ([name (in-list '(composition-roots pure-modules parser-modules))])
                   (define section (assoc name policy))
                   (if section
                       (datum-module-paths (cdr section))
                       '()))))
      '()))

(define (check-module-paths)
  (define doc-paths
    (append* (for/list ([doc (in-list architecture-docs)]
                        #:when (file-exists? doc))
               (documented-module-paths (file->string doc)))))
  (for/list ([p (in-list (remove-duplicates (append doc-paths (policy-module-paths))))]
             #:unless (file-exists? p))
    (printf "  ✗ BROKEN MODULE PATH: ~a\n" p)
    p))

(define (get-file-version path)
  (define text (file->string path))
  (define m1 (regexp-match #rx"verified-against:[ ]*([0-9]+\\.[0-9]+\\.[0-9]+)" text))
  (cond
    [m1 (cadr m1)]
    [else
     (define m2 (regexp-match #rx"## Version[ \t]*\n+v?([0-9]+\\.[0-9]+\\.[0-9]+)" text))
     (cond
       [m2 (cadr m2)]
       [else
        (define m3 (regexp-match #rx"[Qq] ([0-9]+\\.[0-9]+\\.[0-9]+)" text))
        (and m3 (cadr m3))])]))

(define (check-doc path)
  (cond
    [(not (file-exists? path))
     (printf "  ⚠ MISSING: ~a\n" path)
     'missing]
    [else
     (define ver (get-file-version path))
     (cond
       [(not ver)
        (printf "  ⚠ NO VERSION MARKER: ~a\n" path)
        'no-marker]
       [(equal? ver q-version)
        (printf "  ✓ ~a (~a)\n" path ver)
        'ok]
       [else
        (printf "  ✗ STALE: ~a has ~a (expected ~a)\n" path ver q-version)
        'stale])]))

(define (fix-doc path)
  (when (file-exists? path)
    (define text (file->string path))
    (define new-text
      (let* ([t (regexp-replace* #rx"verified-against:[ ]*[0-9]+\\.[0-9]+\\.[0-9]+"
                                 text
                                 (format "verified-against: ~a" q-version))]
             [t (regexp-replace* #rx"(## Version[ \t]*\n+v?)[0-9]+\\.[0-9]+\\.[0-9]+"
                                 t
                                 (format "\\1~a" q-version))]
             [t (regexp-replace* #rx"([Qq] )[0-9]+\\.[0-9]+\\.[0-9]+" t (format "\\1~a" q-version))])
        t))
    (unless (equal? text new-text)
      (display-to-file new-text path #:exists 'truncate/replace)
      (printf "  Fixed: ~a\n" path))))

(define (main args)
  (define fix? (member "--fix" args))
  (printf ";; lint-doc-freshness: version=~a, docs=~a\n" q-version (length canonical-docs))
  (define results
    (for/list ([doc (in-list canonical-docs)])
      (check-doc doc)))
  (define broken-paths (length (check-module-paths)))
  (define stale (length (filter (lambda (r) (eq? r 'stale)) results)))
  (define missing-markers (length (filter (lambda (r) (eq? r 'no-marker)) results)))
  (define missing-files (length (filter (lambda (r) (eq? r 'missing)) results)))
  (when (and fix? (> (+ stale missing-markers) 0))
    (printf "\nFixing stale/missing markers...\n")
    (for ([doc (in-list canonical-docs)])
      (fix-doc doc)))
  (cond
    [(= (+ stale missing-markers missing-files broken-paths) 0)
     (printf "\nDoc freshness check PASSED\n")
     (exit 0)]
    [else
     (printf (string-append "\nDoc freshness check FAILED: ~a stale, ~a missing markers, "
                            "~a missing files, ~a broken module paths\n")
             stale
             missing-markers
             missing-files
             broken-paths)
     (exit 1)]))

(main (vector->list (current-command-line-arguments)))

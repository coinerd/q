#!/usr/bin/env racket
#lang racket/base

;; scripts/preflight-derived.rkt — deterministic local preparation/verification
;; of derived surfaces before PR submission (v1.03.00 W5).
;;
;; Usage (always run from the q/ repository, or pass a self-locating path):
;;   racket scripts/preflight-derived.rkt --check       # read-only (default)
;;   racket scripts/preflight-derived.rkt               # same as --check
;;   racket scripts/preflight-derived.rkt --regenerate  # explicit, mutating
;;
;; --check runs ONLY the canonical read-only verifiers (no writes, ever):
;;   - scripts/metrics.rkt --lint README.md
;;   - scripts/release-prep.rkt --verify-derived
;;   - scripts/run-tests/classify.rkt --lint-metadata
;;   - scripts/subsystem-manifest.rkt --check
;;   - scripts/tier-ownership-matrix.rkt check
;;   - raco test tests/test-arch-parameters.rkt
;;   - raco test tests/test-gsd-executor-retry-characterization.rkt
;;           tests/test-gsd-executor-ergonomics-prompt.rkt
;;           tests/test-gsd-planning.rkt   (prompt-pins, v1.03.04 W3 #10290:
;;            catches verbatim prompt-text pin drift locally, after the
;;            main-only text-ui execution masked a stale pin from the local
;;            gate and protected CI caught it in #10286)
;; Quick-admission drift has no standalone CLI: it is already a mandatory
;; sub-check of release-prep --verify-derived (record + both SHA-256 pins),
;; so it is covered transitively; no second scheme is introduced here.
;;
;; --regenerate calls ONLY the canonical generators — never hand-edits:
;;   - scripts/release-prep.rkt --regenerate-derived
;;   - scripts/metrics.rkt --sync-all
;;   - scripts/sync-readme-status.rkt --sync
;; Re-run --check afterwards to verify the regenerated tree.
;;
;; The mode defaults to read-only: an unknown or missing flag can never
;; trigger a mutation. All reporting is sorted by check name and contains
;; no timestamps, so identical inputs yield byte-identical reports.

(require racket/list
         racket/string
         racket/system
         racket/port)

(provide repo-root
         read-only-commands
         regenerate-commands
         mutating-flags
         mutating-command?
         mode-from-args
         commands-for-mode
         classify-status
         build-report
         report-exit-code
         render-report
         command-script-path
         affected-check-names
         select-commands
         run-one
         run-preflight)

;; Locate the repository root independently of the caller's cwd (same
;; discrimination as scripts/metrics.rkt: README.md exists only at q/ root).
(define script-dir
  (let-values ([(base _name _dir?) (split-path (resolved-module-path-name
                                                (variable-reference->resolved-module-path
                                                 (#%variable-reference))))])
    base))
(define repo-root
  (simplify-path (if (file-exists? (build-path script-dir 'up "README.md"))
                     (build-path script-dir 'up)
                     (build-path script-dir 'up "q"))))

;; Each command: (list NAME SCRIPT-REL-PATH ARG ...). NAME is the stable
;; report key; SCRIPT-REL-PATH is resolved under repo-root at execution time.
(define read-only-commands
  (list (list "metrics" "scripts/metrics.rkt" "--lint" "README.md")
        (list "release-derived" "scripts/release-prep.rkt" "--verify-derived")
        (list "metadata-classification" "scripts/run-tests/classify.rkt" "--lint-metadata")
        (list "subsystem-manifest"
              "scripts/subsystem-manifest.rkt"
              "--check"
              "--out"
              "docs/architecture/subsystem-manifest.rktd")
        (list "tier-ownership" "scripts/tier-ownership-matrix.rkt" "check")
        (list "parameter-inventory" "raco" "test" "tests/test-arch-parameters.rkt")
        ;; v1.03.04 W3 (#10290): verbatim source-text pins in the three
        ;; prompt-owning suites drifted from the reviewed prompt change in
        ;; #10286 and were caught only by protected CI, because the local
        ;; raco-test exit code did not reflect one of the suites (text-ui
        ;; main-only execution). Running the owners here — with the
        ;; module+ test repair in the characterization suite — makes a
        ;; stale pin fail the local preflight before review/CI. A missing
        ;; file or a failing owner is a typed failure (raco test exit),
        ;; never a skip.
        (list "prompt-pins"
              "raco"
              "test"
              "tests/test-gsd-executor-retry-characterization.rkt"
              "tests/test-gsd-executor-ergonomics-prompt.rkt"
              "tests/test-gsd-planning.rkt")))

(define regenerate-commands
  (list (list "release-derived" "scripts/release-prep.rkt" "--regenerate-derived")
        (list "metrics" "scripts/metrics.rkt" "--sync-all")
        (list "readme-status" "scripts/sync-readme-status.rkt" "--sync")
        (list "subsystem-manifest"
              "scripts/subsystem-manifest.rkt"
              "--out"
              "docs/architecture/subsystem-manifest.rktd")
        (list "tier-ownership" "scripts/tier-ownership-matrix.rkt" "generate")))

;; Mutating flags are the canonical generator switches. A command carrying
;; one of these, or an exact regenerate command, is never emitted by
;; commands-for-mode in check mode.
(define mutating-flags '("--regenerate-derived" "--sync-all" "--sync" "generate"))

(define (mutating-command? cmd)
  (and (pair? cmd)
       (or (member cmd regenerate-commands)
           (for/or ([arg (in-list (cdr cmd))])
             (member arg mutating-flags)))
       #t))

;; The raco form is (list NAME "raco" "test" SCRIPT-REL-PATH ARG ...); every
;; other command is (list NAME SCRIPT-REL-PATH ARG ...).
(define (command-script-path cmd)
  (if (equal? (cadr cmd) "raco")
      (cadddr cmd)
      (cadr cmd)))

;; affected-check-names : (listof path-string?) -> (listof string?)
;; Maps changed tracked paths to the canonical surfaces they can invalidate.
;; Pure and conservative: an unrecognised path maps to no surface; the caller
;; falls back to the full report when no surface is selected.
(define (affected-check-names paths)
  (define known (map car read-only-commands))
  ;; A path may affect more than one surface; all matching surfaces are kept.
  (define rules
    (list (cons (λ (p) (regexp-match? #rx"^tests/run-tests/classify\\.rkt$" p))
                '("metadata-classification"))
          (cons (λ (p) (or (equal? p "README.md") (regexp-match? #rx"^docs/reports/.*metrics" p)))
                '("metrics"))
          (cons (λ (p)
                  (or (equal? p "docs/architecture/subsystem-manifest.rktd")
                      (regexp-match? #rx"^scripts/subsystem-manifest\\.rkt$" p)))
                '("subsystem-manifest"))
          (cons (λ (p)
                  (or (equal? p "tests/tier-ownership-matrix.json")
                      (regexp-match? #rx"^scripts/tier-ownership-matrix\\.rkt$" p)
                      (regexp-match? #rx"^tests/.*\\.rkt$" p)))
                '("tier-ownership"))
          (cons (λ (p)
                  (or (equal? p "docs/architecture/parameter-inventory.rktd")
                      (regexp-match? #rx"^tests/test-arch-parameters\\.rkt$" p)
                      (regexp-match? #rx"^(agent|runtime)/" p)))
                '("parameter-inventory"))
          (cons (λ (p)
                  (or (equal? p "scripts/release-prep.rkt")
                      (equal? p "util/version.rkt")
                      (equal? p "CHANGELOG.md")
                      (regexp-match? #rx"^artifacts/wave-delivery-integrity/" p)
                      (regexp-match? #rx"^docs/reports/.*-v[0-9]" p)))
                '("release-derived"))
          (cons (λ (p)
                  (or (equal? p "extensions/gsd/prompts.rkt")
                      (equal? p "tests/test-gsd-executor-retry-characterization.rkt")
                      (equal? p "tests/test-gsd-executor-ergonomics-prompt.rkt")
                      (equal? p "tests/test-gsd-planning.rkt")))
                '("prompt-pins"))))
  (define (surface p)
    (append* (for/list ([rule (in-list rules)]
                        #:when ((car rule) p))
               (cdr rule))))
  (for/list ([name (in-list known)]
             #:when (for/or ([p (in-list paths)])
                      (member name (surface p))))
    name))

;; select-commands : (listof command?) (listof path-string?) -> (listof command?)
;; A changed set that maps to no known surface runs the full read-only report;
;; a zero-check pass is never produced.
(define (select-commands cmds changed-paths)
  (if (null? changed-paths)
      cmds
      (let ([names (affected-check-names changed-paths)])
        (if (null? names)
            cmds
            (filter (λ (c) (member (car c) names)) cmds)))))

;; mode-from-args : (listof string?) -> (or/c 'check 'regenerate)
;; Fail closed: ONLY an explicit --regenerate permits writes.
(define (mode-from-args args)
  (if (member "--regenerate" args) 'regenerate 'check))

(define (commands-for-mode mode)
  (if (eq? mode 'regenerate) regenerate-commands read-only-commands))

(define (classify-status exit-code)
  (if (zero? exit-code) 'pass 'fail))

;; build-report : (listof (list name exit stdout stderr)) -> (listof hash?)
;; Pure, deterministic: sorted by name, no timestamps or cwd dependence.
(define (build-report results)
  (sort (for/list ([r (in-list results)])
          (hasheq 'name
                  (car r)
                  'status
                  (classify-status (cadr r))
                  'exit
                  (cadr r)
                  'output
                  (list-ref r 2)
                  'error
                  (if (> (length r) 3)
                      (list-ref r 3)
                      "")))
        (λ (a b) (string<? (hash-ref a 'name) (hash-ref b 'name)))))

(define (report-exit-code report)
  (if (for/or ([r (in-list report)])
        (eq? (hash-ref r 'status) 'fail))
      1
      0))

(define (render-report report)
  (define failed (for/sum ([r (in-list report)]) (if (eq? (hash-ref r 'status) 'fail) 1 0)))
  (string-join
   (append (list "preflight-derived: deterministic derived-surface report")
           (for/list ([r (in-list report)])
             (format "  [~a] ~a (exit ~a)"
                     (string-upcase (symbol->string (hash-ref r 'status)))
                     (hash-ref r 'name)
                     (hash-ref r 'exit)))
           (list (format "preflight-derived: ~a check(s), ~a failed" (length report) failed)))
   "\n"))

;; run-one : command -> (list name exit stdout stderr)
(define (run-one cmd #:root [root repo-root])
  (define executable
    (if (equal? (cadr cmd) "raco")
        (or (find-executable-path "raco") (error 'preflight-derived "raco not found in PATH"))
        (or (find-executable-path "racket") (error 'preflight-derived "racket not found in PATH"))))
  (define argv
    (if (equal? (cadr cmd) "raco")
        (list* "test" (path->string (build-path root (cadddr cmd))) (cddddr cmd))
        (cons (path->string (build-path root (cadr cmd))) (cddr cmd))))
  (define-values (sp out in err)
    (parameterize ([current-directory root])
      (apply subprocess #f #f #f executable argv)))
  (close-output-port in)
  (define stdout (port->string out))
  (define stderr (port->string err))
  (close-input-port out)
  (close-input-port err)
  (subprocess-wait sp)
  (list (car cmd) (subprocess-status sp) stdout stderr))

;; changed-tracked-paths : string? path? -> (listof string?)
;; Read-only git query; a failed or unavailable query falls back to the full
;; report so a selection error can never masquerade as a zero-check pass.
(define (changed-tracked-paths base root)
  (define git (or (find-executable-path "git") #f))
  (if (not git)
      '()
      (let-values ([(sp out in err)
                    (parameterize ([current-directory root])
                      (subprocess #f #f #f git "diff" "--name-only" (format "~a..HEAD" base)))])
        (close-output-port in)
        (define text (port->string out))
        (define error-text (port->string err))
        (close-input-port out)
        (close-input-port err)
        (subprocess-wait sp)
        (cond
          [(not (zero? (subprocess-status sp)))
           (eprintf "preflight-derived: changed-path query failed for ~a: ~a~n"
                    base
                    (string-trim error-text))
           '()]
          [else (filter (λ (s) (not (string=? s ""))) (string-split text "\n"))]))))

;; run-preflight : (listof string?) -> (values report exit-code)
;; Missing canonical scripts are typed failures, never skips or fallbacks.
;; --base SHA narrows the report to surfaces affected by tracked changes.
(define (run-preflight args #:root [root repo-root])
  (define mode (mode-from-args args))
  (define cmds (commands-for-mode mode))
  (define base
    (let loop ([rest args])
      (cond
        [(null? rest) #f]
        [(equal? (car rest) "--base") (and (pair? (cdr rest)) (cadr rest))]
        [else (loop (cdr rest))])))
  (define cmds*
    (if (and base (eq? mode 'check))
        (select-commands cmds (changed-tracked-paths base root))
        cmds))
  (define missing
    (for/list ([c (in-list cmds*)]
               #:when (not (file-exists? (build-path root (command-script-path c)))))
      (command-script-path c)))
  (cond
    [(pair? missing)
     (for ([m (in-list missing)])
       (eprintf "preflight-derived: missing canonical script: ~a~n" m))
     (define report
       (build-report (for/list ([c (in-list cmds*)])
                       (list (car c) 127 "" "missing canonical script"))))
     (values report 1)]
    [else
     (define report
       (build-report (for/list ([c (in-list cmds*)])
                       (run-one c #:root root))))
     (values report (report-exit-code report))]))

(define (main)
  (define argv (vector->list (current-command-line-arguments)))
  (define-values (report code) (run-preflight argv))
  (printf "~a~n" (render-report report))
  (when (eq? (mode-from-args argv) 'check)
    (eprintf "preflight-derived: read-only check mode — no derived artifact was modified~n"))
  (exit code))

(module+ main
  (main))

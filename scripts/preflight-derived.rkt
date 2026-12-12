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
        (list "metadata-classification" "scripts/run-tests/classify.rkt" "--lint-metadata")))

(define regenerate-commands
  (list (list "release-derived" "scripts/release-prep.rkt" "--regenerate-derived")
        (list "metrics" "scripts/metrics.rkt" "--sync-all")
        (list "readme-status" "scripts/sync-readme-status.rkt" "--sync")))

;; Mutating flags are the canonical generator switches. A command carrying
;; one of these is never emitted by commands-for-mode in check mode.
(define mutating-flags '("--regenerate-derived" "--sync-all" "--sync"))

(define (mutating-command? cmd)
  (and (pair? cmd)
       (for/or ([arg (in-list (cdr cmd))])
         (member arg mutating-flags))
       #t))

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
  (define racket-bin
    (or (find-executable-path "racket") (error 'preflight-derived "racket not found in PATH")))
  (define argv (cons (path->string (build-path root (cadr cmd))) (cddr cmd)))
  (define-values (sp out in err)
    (parameterize ([current-directory root])
      (apply subprocess #f #f #f racket-bin argv)))
  (close-output-port in)
  (define stdout (port->string out))
  (define stderr (port->string err))
  (close-input-port out)
  (close-input-port err)
  (subprocess-wait sp)
  (list (car cmd) (subprocess-status sp) stdout stderr))

;; run-preflight : (listof string?) -> (values report exit-code)
;; Missing canonical scripts are typed failures, never skips or fallbacks.
(define (run-preflight args #:root [root repo-root])
  (define mode (mode-from-args args))
  (define cmds (commands-for-mode mode))
  (define missing
    (for/list ([c (in-list cmds)]
               #:when (not (file-exists? (build-path root (cadr c)))))
      (cadr c)))
  (cond
    [(pair? missing)
     (for ([m (in-list missing)])
       (eprintf "preflight-derived: missing canonical script: ~a~n" m))
     (define report
       (build-report (for/list ([c (in-list cmds)])
                       (list (car c) 127 "" "missing canonical script"))))
     (values report 1)]
    [else
     (define report
       (build-report (for/list ([c (in-list cmds)])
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

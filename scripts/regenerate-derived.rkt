#lang racket/base

;; v1.03.08 W4: one canonical, deterministic derived-artifact regeneration.
;; Run from the q checkout root after any source/test edit that changes
;; metrics, subsystem ownership, or release-derived summaries.

(require racket/system
         racket/string)

(define racket-exe "/tmp/rkt93/bin/racket")

(define commands
  (list (list racket-exe "scripts/metrics.rkt" "--sync-all")
        (list racket-exe "scripts/release-prep.rkt" "--regenerate-derived")
        (list racket-exe
              "scripts/subsystem-manifest.rkt"
              "--out"
              "docs/architecture/subsystem-manifest.rktd")
        (list racket-exe "scripts/tier-ownership-matrix.rkt" "generate")
        (list racket-exe "scripts/preflight-derived.rkt" "--check")))

(for ([cmd (in-list commands)])
  (printf "regenerate-derived: ~a\n" (string-join cmd " "))
  (unless (apply system* cmd)
    (eprintf "regenerate-derived: FAILED: ~a\n" (string-join cmd " "))
    (exit 1)))

(printf "regenerate-derived: complete — preflight-derived 7/7 expected\n")

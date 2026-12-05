#lang racket/base

;; q/ci/verify-racket-package-lock.rkt — version-indexed lock verification
;; (v1.00.11 W1; schema-revision 2).
;;
;; Contract:
;;   * The lock (ci/racket-package-lock.rktd) carries one reviewed entry per
;;     supported runtime under `runtimes`, each binding a `racket-version`
;;     string to that runtime's reviewed `packages` table.
;;   * The requested runtime comes from (in precedence order):
;;       1. `--racket-version <v>` / `--racket-version=<v>` command-line flag
;;       2. `RACKET_LOCK_RACKET_VERSION` environment variable
;;       3. the running Racket's `(version)`
;;   * Exactly one entry matches — exact string equality, never a prefix and
;;     never a fallback to another runtime's entry. No match => nonzero exit.
;;   * On success we verify the selected entry's package checksums against
;;     the user package store (unchanged v1.00.10 semantics) and print the
;;     selected version plus a SHA-256 lock digest over the canonicalized
;;     selected entry, so callers (setup-racket action cache keys) derive
;;     runtime-scoped exact cache keys from it.

(require racket/format
         racket/hash
         racket/list
         racket/match
         racket/port
         racket/string
         racket/system
         (only-in "prepared-environment/lock-digest.rkt" read-selected-lock-entry lock-entry-digest))

(define lock-path "ci/racket-package-lock.rktd")

(define (fail fmt . args)
  (apply eprintf (string-append "racket package lock verification failed: " fmt "\n") args)
  (exit 1))

;; Selection and digest computation live in
;; ci/prepared-environment/lock-digest.rkt so this verifier and the
;; prepared-environment identity bind the same selected entry.

(define (requested-version)
  (define args (vector->list (current-command-line-arguments)))
  (define from-flag
    (let loop ([args args])
      (match args
        [(list-rest "--racket-version" v _rest) v]
        [(list-rest other _rest)
         #:when (string-prefix? other "--racket-version=")
         (substring other (string-length "--racket-version="))]
        [(list-rest _ rest) (loop rest)]
        [_ #f])))
  (define env-v (getenv "RACKET_LOCK_RACKET_VERSION"))
  (cond
    [(string? from-flag) from-flag]
    [(and (string? env-v) (non-empty-string? env-v)) env-v]
    [else (version)]))

(define-values (schema-revision entry)
  (with-handlers ([exn:fail? (lambda (e) (fail "~a" (exn-message e)))])
    (read-selected-lock-entry lock-path (requested-version))))

(define expected-version (hash-ref entry 'racket-version))
(define expected-packages (hash-ref entry 'packages))
(define lock-digest (lock-entry-digest entry))

;; ------------------------------------------------------------
;; Package-store verification of the SELECTED entry (v1.00.10 semantics)
;; ------------------------------------------------------------

(define raco-path (or (find-executable-path "raco") (fail "cannot locate raco on PATH")))

(define-values (proc stdout stdin stderr)
  (subprocess #f #f #f raco-path "pkg" "show" "--scope" "user" "--all" "--long" "--full-checksum"))
(close-output-port stdin)
(define output (port->string stdout))
(define errors (port->string stderr))
(subprocess-wait proc)
(unless (zero? (subprocess-status proc))
  (fail "raco pkg show failed: ~a" (string-trim errors)))

;; `raco pkg show --long --full-checksum` emits one package per line. Auto
;; dependencies have a trailing `*` in the package column; q itself has `#f`
;; because it is deliberately a checkout link and is verified separately.
(define package-rx #px"^([^[:space:]\\*]+)\\*?[[:space:]]+([0-9a-f]{40}|#f)[[:space:]]+")
(define actual
  (for/fold ([table (hash)]) ([line (in-list (string-split output "\n"))])
    (match (regexp-match package-rx line)
      [(list _ name checksum) (hash-set table name checksum)]
      [_ table])))

(for ([(name checksum) (in-hash expected-packages)])
  (define actual-checksum (hash-ref actual name #f))
  (unless actual-checksum
    (fail "locked package ~a is absent from the user package store" name))
  (unless (string=? actual-checksum checksum)
    (fail "locked package ~a has checksum ~a, expected ~a (runtime ~a)"
          name
          actual-checksum
          checksum
          expected-version)))

(unless (hash-has-key? actual "q")
  (fail "q is absent from the user package store"))

;; Machine-readable line for runtime-scoped exact cache-key derivation:
(printf "lock-ok runtime=~a schema-revision=~a lock-digest=~a packages=~a\n"
        expected-version
        schema-revision
        lock-digest
        (hash-count expected-packages))
(printf "Racket package lock verified: ~a external packages for Racket ~a\n"
        (hash-count expected-packages)
        expected-version)

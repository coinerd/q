#lang racket/base

;; tools/builtins/git-inspect.rkt — read-only git inspection (v1.02.09 W2)
;;
;; A fixed-executable adapter around `git`, modelled on the worker's
;; execute-git (sandbox/worker-tools.rkt). Only five read-only subcommands are
;; accepted, each with a strict per-subcommand flag allowlist: there is no
;; shell, no arbitrary command string and no mutating git verb. `git` is
;; located with find-executable-path and invoked via run-subprocess with an
;; argument list, a directory and a timeout. Output is bounded and the result
;; is a structured hash.

(require racket/file
         racket/string
         (only-in "../tool.rkt" make-success-result make-error-result)
         (only-in "../exec-context.rkt" exec-context-working-directory)
         (only-in "builtin-helpers.rkt" require-safe-path! canonical-tool-path)
         (only-in "../../sandbox/subprocess.rkt"
                  run-subprocess
                  subprocess-result-exit-code
                  subprocess-result-stdout
                  subprocess-result-stderr
                  subprocess-result-timed-out?
                  subprocess-result-truncated?)
         (only-in "../../sandbox/limits.rkt" exec-limits default-exec-limits))

(provide tool-git-inspect
         git-inspect-schema
         git-inspect-allowed-subcommands)

;; Read-only verbs only. Never extend with push/pull/fetch/reset/clean/etc.
(define git-inspect-allowed-subcommands '("status" "log" "diff" "show" "rev-parse"))

;; Exact allowlist of flags per subcommand. Anything else is rejected before
;; the subprocess starts — in particular option-injection vectors such as
;; -c/--exec/-o/--upload-pack/--output and any pathspec after `--`.
(define git-inspect-allowed-flags
  (hash 'status
        '("--short" "--branch" "--porcelain=v1")
        'log
        '("--oneline" "--decorate" "--graph" "--stat" "-n")
        'diff
        '("--stat" "--name-only" "--cached")
        'show
        '("--stat")
        'rev-parse
        '("--verify" "--abbrev-ref" "--show-toplevel")))

(define DEFAULT-MAX-OUTPUT-BYTES 65536)
(define MAX-OUTPUT-BYTES 262144)
(define DEFAULT-TIMEOUT-SECONDS 30)
(define MAX-TIMEOUT-SECONDS 60)

;; Plain schema hash, consistent with tools/registry-table/core-tools.rkt.
;; Note: the scheduler validates types/required keys; enum membership and the
;; per-subcommand flag allowlist are enforced by the handler itself.
(define git-inspect-schema
  (hasheq
   'type
   "object"
   'required
   '("subcommand")
   'properties
   (hasheq
    'subcommand
    (hasheq 'type
            "string"
            'enum
            git-inspect-allowed-subcommands
            'description
            "Read-only git subcommand to run")
    'path
    (hasheq 'type "string" 'description "Repository or directory path (default: current directory)")
    'args
    (hasheq 'type
            "array"
            'items
            (hasheq 'type "string")
            'description
            "Allowlisted read-only flags for the chosen subcommand")
    'max-output-bytes
    (hasheq 'type
            "integer"
            'minimum
            1
            'maximum
            MAX-OUTPUT-BYTES
            'description
            "Max output bytes (default 65536, ceiling 262144)")
    'timeout-seconds
    (hasheq 'type
            "integer"
            'minimum
            1
            'maximum
            MAX-TIMEOUT-SECONDS
            'description
            "Timeout in seconds (default 30, ceiling 60)"))))

(define (bounded-prefix s cap)
  (if (> (string-length s) cap)
      (substring s 0 cap)
      s))

;; Return the first disallowed flag, or #f when every flag is permitted.
(define (disallowed-flag flags allowed)
  (for/first ([flag (in-list flags)]
              #:unless (and (string? flag) (member flag allowed string=?)))
    flag))

;; Handler. `return` gives flat, fail-closed exit paths; every rejection is
;; an error tool-result, while a completed git invocation (including a
;; non-zero git exit code) is a success tool-result carrying a structured hash.
(define (tool-git-inspect args [exec-ctx #f])
  (let/ec return
    (define (die message)
      (return (make-error-result (string-append "git-inspect: " message))))

    (define subcommand (hash-ref args 'subcommand #f))
    (unless (and (string? subcommand) (member subcommand git-inspect-allowed-subcommands string=?))
      (die (format "invalid subcommand ~v; allowed: ~a"
                   subcommand
                   (string-join git-inspect-allowed-subcommands ", "))))

    (define flags (hash-ref args 'args '()))
    (define allowed-flags (hash-ref git-inspect-allowed-flags (string->symbol subcommand) '()))
    (unless (list? flags)
      (die "'args' must be an array of strings"))
    (define bad-flag (disallowed-flag flags allowed-flags))
    (when bad-flag
      (die (format "flag ~v is not allowed for subcommand '~a'; allowed: ~a"
                   bad-flag
                   subcommand
                   (string-join allowed-flags ", "))))

    (define max-out (hash-ref args 'max-output-bytes DEFAULT-MAX-OUTPUT-BYTES))
    (unless (exact-integer? max-out)
      (die "max-output-bytes must be an integer"))
    (unless (and (>= max-out 1) (<= max-out MAX-OUTPUT-BYTES))
      (die (format "max-output-bytes must be between 1 and ~a" MAX-OUTPUT-BYTES)))

    (define timeout (hash-ref args 'timeout-seconds DEFAULT-TIMEOUT-SECONDS))
    (unless (exact-integer? timeout)
      (die "timeout-seconds must be an integer"))
    (unless (and (>= timeout 1) (<= timeout MAX-TIMEOUT-SECONDS))
      (die (format "timeout-seconds must be between 1 and ~a" MAX-TIMEOUT-SECONDS)))

    (define raw-path (hash-ref args 'path #f))
    (when (and raw-path (not (string? raw-path)))
      (die "'path' must be a string"))

    (define wd (and exec-ctx (exec-context-working-directory exec-ctx)))
    (define dir
      (cond
        [raw-path (canonical-tool-path raw-path wd)]
        [wd (canonical-tool-path wd #f)]
        [else (canonical-tool-path (current-directory) #f)]))
    (define denial (require-safe-path! dir "git-inspect"))
    (when denial
      (return (make-error-result denial)))
    (unless (directory-exists? dir)
      (die (format "not a directory: ~a" dir)))

    (define git-bin (find-executable-path "git"))
    (unless git-bin
      (die "git executable not found"))

    (define limits (struct-copy exec-limits (default-exec-limits) [max-output-bytes max-out]))
    (define-values (result exec-error)
      (with-handlers ([exn:fail? (lambda (e) (values #f (exn-message e)))])
        (values (run-subprocess (path->string git-bin)
                                #:args (cons subcommand flags)
                                #:limits limits
                                #:timeout timeout
                                #:directory dir)
                #f)))
    (when exec-error
      (die (format "git execution failed: ~a" exec-error)))

    (define raw-out (subprocess-result-stdout result))
    (define raw-err (subprocess-result-stderr result))
    (define out-cut? (> (string-length raw-out) max-out))
    (define err-cut? (> (string-length raw-err) max-out))
    (define exit-code (subprocess-result-exit-code result))
    (define timed-out? (subprocess-result-timed-out? result))
    (define structured
      (hasheq 'subcommand
              subcommand
              'ok
              (and (not timed-out?) (eqv? exit-code 0))
              'output
              (bounded-prefix raw-out max-out)
              'stderr
              (bounded-prefix raw-err max-out)
              'truncated?
              (or out-cut? err-cut? (subprocess-result-truncated? result))
              'exit-code
              exit-code))
    (make-success-result structured)))

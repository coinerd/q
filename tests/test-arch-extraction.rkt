#lang racket

;; @speed fast  ;; @suite arch
;; @boundary unit
;; BOUNDARY: integration

;; tests/test-arch-extraction.rkt — ARC-F02 (#10067): dependency-extraction
;; fidelity for the supported Racket require forms, and fail-closed behavior
;; on unreadable source.
;;
;; RED at the characterization base 49ae004d5c (pre-fix; the PR base has
;; since advanced):
;;   - (prefix-in p "x.rkt") extracted the PREFIX (or nothing) instead of the
;;     module path — prefix imports were invisible to the architecture gates.
;;   - nested module-path forms, e.g. (only-in (prefix-in q "x.rkt") id),
;;     extracted nothing.
;;   - reader errors were swallowed into an empty import list, silently
;;     interpreting unreadable source as dependency-free.

(require rackunit
         racket/file
         racket/list
         racket/runtime-path
         racket/string
         "../tests/helpers/arch-utils.rkt")

;; ---------------------------------------------------------------------
;; Helpers: materialize probe modules in a temp root
;; ---------------------------------------------------------------------

(define (probe-dir)
  (make-temporary-file "arch-extract-~a" 'directory))

(define (write-probe! dir name content)
  (define f (build-path dir name))
  (display-to-file content f #:mode 'text #:exists 'replace)
  f)

;; ---------------------------------------------------------------------
;; ARC-F02a: prefix-in extracts the module path, not the prefix
;; ---------------------------------------------------------------------

(test-case "prefix-in extracts its module path"
  (define dir (probe-dir))
  ;; Probe source keeps `(require` on its own appended line so the textual
  ;; deps gate (which scans require-ish lines for collection tokens) does
  ;; not misread the embedded probe strings as real dependencies.
  (define f
    (write-probe! dir
                  "pref.rkt"
                  (string-append "#lang racket/base\n"
                                 "(require\n"
                                 " (prefix-in p: \"../util/ids.rkt\")\n"
                                 " (prefix-in str \"racket/string\"))\n")))
  (define paths (append* (map require-spec->paths (extract-requires f))))
  ;; RED: the prefix operand was returned instead of the module path.
  (check-not-false (member "../util/ids.rkt" paths)
                   "(prefix-in p: \"../util/ids.rkt\") must extract the module path")
  (check-false (member "p:" paths) "the prefix symbol is not a module path")
  ;; Collection paths under a prefix are still collections (no relative
  ;; module path), but the extraction must at least see the string operand.
  (check-not-false (member "racket/string" paths) "string operands under prefix-in must be extracted")
  (delete-directory/files dir))

;; ---------------------------------------------------------------------
;; ARC-F02b: nested module-path forms extract their innermost paths
;; ---------------------------------------------------------------------

(test-case "nested module-path forms extract innermost paths"
  (define dir (probe-dir))
  (define f
    (write-probe! dir
                  "nested.rkt"
                  (string-append "#lang racket/base\n"
                                 "(require\n"
                                 " (only-in (prefix-in q \"aa/bb.rkt\") quux)\n"
                                 " (except-in (only-in \"cc/dd.rkt\" frob) frob)\n"
                                 " (rename-in \"ee/ff.rkt\" (orig renamed)))\n")))
  (define paths (append* (map require-spec->paths (extract-requires f))))
  (check-not-false (member "aa/bb.rkt" paths)
                   "(only-in (prefix-in q \"aa/bb.rkt\") ...) must extract aa/bb.rkt")
  (check-not-false (member "cc/dd.rkt" paths)
                   "(except-in (only-in \"cc/dd.rkt\" ...) ...) must extract cc/dd.rkt")
  (check-not-false (member "ee/ff.rkt" paths) "(rename-in \"ee/ff.rkt\" ...) must extract ee/ff.rkt")
  (delete-directory/files dir))

;; ---------------------------------------------------------------------
;; ARC-F02c: unreadable source must not be interpreted as dependency-free
;; ---------------------------------------------------------------------

(test-case "reader errors fail closed instead of yielding empty imports"
  (define dir (probe-dir))
  (define f
    (write-probe! dir
                  "broken.rkt"
                  (string-append "#lang racket/base\n" "(require\n" " \"../util/ids.rkt\"\n")))
  ;; RED: the blanket exn:fail? handler swallowed the reader error and the
  ;; gate saw an empty (dependency-free) import list.
  (check-exn exn:fail?
             (lambda () (extract-requires f))
             "unreadable source must raise, not look dependency-free")
  (delete-directory/files dir))

;; ---------------------------------------------------------------------
;; Controls: forms that already extracted correctly must be unchanged
;; ---------------------------------------------------------------------

(test-case "control: plain string and identifier specs extract unchanged"
  (define dir (probe-dir))
  (define f
    (write-probe! dir
                  "plain.rkt"
                  (string-append "#lang racket/base\n"
                                 "(require\n"
                                 " \"../util/ids.rkt\"\n"
                                 " racket/contract\n"
                                 " (only-in \"../util/jsonl.rkt\" read-jsonl)\n"
                                 " net/url)\n")))
  (define specs (extract-requires f))
  (check-equal? specs
                '("../util/ids.rkt" racket/contract (only-in "../util/jsonl.rkt" read-jsonl) net/url)
                "flat spec extraction unchanged")
  (define paths (append* (map require-spec->paths specs)))
  (check-not-false (member "../util/ids.rkt" paths))
  (check-false (member "racket/contract" paths) "collection identifiers are not module paths")
  (check-not-false (member "../util/jsonl.rkt" paths))
  (delete-directory/files dir))

(test-case "control: for-syntax and for-meta nesting extracts inner paths"
  (define dir (probe-dir))
  (define f
    (write-probe! dir
                  "phase.rkt"
                  (string-append "#lang racket/base\n"
                                 "(require\n"
                                 " (for-syntax \"../util/ids.rkt\")\n"
                                 " (for-meta 1 \"../util/jsonl.rkt\"))\n")))
  (define paths (append* (map require-spec->paths (extract-requires f))))
  (check-not-false (member "../util/ids.rkt" paths))
  (check-not-false (member "../util/jsonl.rkt" paths))
  (delete-directory/files dir))

(test-case "control: require/typed extracts its module path"
  (define dir (probe-dir))
  (define f
    (write-probe! dir
                  "typed.rkt"
                  (string-append "#lang racket/base\n"
                                 "(require/typed\n"
                                 " \"../util/ids.rkt\"\n"
                                 " [generate-id (-> String)])\n")))
  (define paths (append* (map require-spec->paths (extract-requires f))))
  (check-not-false (member "../util/ids.rkt" paths))
  (delete-directory/files dir))

;; ---------------------------------------------------------------------
;; ARC-F03: the dependency policy's browser layer gate
;; (fixture lives with the other boundary gates — see
;; tests/test-arch-boundaries.rkt; this case pins the policy text so the
;; gate cannot drift silently)
;; ---------------------------------------------------------------------

(define-runtime-path policy-path "../docs/architecture/dependency-policy.rktd")

(test-case "policy pins browser as a zero-exception layer forbidden from runtime"
  (define policy (file->value policy-path))
  (define browser-layer
    (findf (lambda (entry) (eq? (car entry) 'browser)) (cdr (assoc 'layers policy))))
  (check-not-false browser-layer "browser layer must be declared in the policy")
  (check-equal? (cdr (assoc 'forbidden-from (cdr browser-layer))) '(runtime tui extensions))
  (check-equal? (cdr (assoc 'max-exceptions (cdr browser-layer))) 0)
  (check-false (assoc 'browser (cdr (assoc 'known-exceptions policy)))
               "browser must not carry known-exceptions"))

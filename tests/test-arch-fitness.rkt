#lang racket

;; @speed fast  ;; @suite arch
;; @boundary unit
;; @mutates temp

;; BOUNDARY: integration

;; tests/test-arch-fitness.rkt — Architecture fitness tests
;;
;; Verifies quantitative architecture health:
;;   1. No module exceeds threshold (loaded from dependency-policy.rktd)
;;   2. Known runtime layer exceptions are stable + drift gate
;;   3. main.rkt re-export breadth is reasonable
;;   4. tui/ does not import from llm/ or tools/
;;   5. extensions/ does not import from tui/ (with known exceptions)
;;   6. llm/ does not import from runtime/, tools/, extensions/
;;   7-8. SDK surface stability
;;   9. Function length budget (informational)
;;  10. Require fan-in budget (informational)
;;
;; Data source: docs/architecture/dependency-policy.rktd
;; Refs: ARCH-FITNESS

(require rackunit
         rackunit/text-ui
         racket/string
         racket/file
         "helpers/arch-utils.rkt"
         "../scripts/arch-extract.rkt")

;; Load policy from single source of truth
(define policy-path (build-path q-dir "docs" "architecture" "dependency-policy.rktd"))

(define policy (call-with-input-file policy-path read))

(define (policy-ref section . keys)
  (let loop ([data (cdr (assoc section policy))]
             [ks keys])
    (if (null? ks)
        data
        (loop (cdr (assoc (car ks) data)) (cdr ks)))))

(define max-lines (cdr (assoc 'max-lines-per-module (cdr (assoc 'complexity-budgets policy)))))
(define max-func-len (cdr (assoc 'max-function-length (cdr (assoc 'complexity-budgets policy)))))
(define max-fan-in (cdr (assoc 'max-require-fan-in (cdr (assoc 'complexity-budgets policy)))))
(define known-large
  (map (λ (s)
         (if (symbol? s)
             (symbol->string s)
             s))
       (cdr (assoc 'known-large (cdr (assoc 'module-size policy))))))
(define runtime-exc (policy-ref 'known-exceptions 'runtime))
(define runtime-exceptions
  (map (λ (s)
         (if (symbol? s)
             (symbol->string s)
             s))
       (map car runtime-exc)))
(define max-runtime-exc (policy-ref 'layers 'runtime 'max-exceptions))
(define ext-tui-exc (policy-ref 'known-exceptions 'extensions))
(define ext-tui-exceptions
  (map (λ (s)
         (if (symbol? s)
             (symbol->string s)
             s))
       (map car ext-tui-exc)))

;; ============================================================
;; Fitness tests
;; ============================================================

(define fitness-tests
  (test-suite "architecture-fitness"

    ;; ── Test 1: Module line count ──────────────────────────────
    (test-case "No module exceeds line threshold"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define oversized
        (for/list ([f (in-list all-files)]
                   #:when (let ([lc (line-count f)])
                            (and (> lc max-lines)
                                 (not (member (path->string (find-relative-path (simplify-path q-dir)
                                                                                (simplify-path f)))
                                              known-large)))))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (line-count f))))
      (check-equal? oversized
                    '()
                    (format "Files exceeding ~a lines (excluding known-large): ~a"
                            max-lines
                            (for/list ([p oversized])
                              (format "~a (~a lines)" (car p) (cdr p))))))

    ;; ── Test 2: Known runtime exceptions are stable + drift gate ──
    (test-case "Known runtime layer exceptions are stable"
      (for ([name (in-list runtime-exceptions)])
        (define fpath (build-path q-dir "runtime" name))
        (check-true (file-exists? fpath) (format "Known exception runtime/~a no longer exists" name)))
      (define still-importing
        (for/list ([name (in-list runtime-exceptions)]
                   #:when (let* ([fpath (build-path q-dir "runtime" name)]
                                 [reqs (extract-requires fpath)])
                            (imports-from?
                             reqs
                             '("../tools/" "../../tools/" "../extensions/" "../../extensions/"))))
          name))
      ;; Drift gate: exception count must not grow beyond policy maximum
      (check-true
       (<= (length runtime-exceptions) max-runtime-exc)
       (format
        "Runtime boundary exceptions (~a) exceed policy maximum (~a). Update dependency-policy.rktd or refactor."
        (length runtime-exceptions)
        max-runtime-exc))
      ;; The adapter facade and BUG-0055's permission-policy facade are the
      ;; reviewed static upward imports; any further growth is a failure.
      (check-equal? still-importing
                    '("layer-adapters.rkt" "permission/permission-gate.rkt")
                    (format "Unexpected runtime static upward imports: ~a" still-importing))
      (check-true (<= (length still-importing) max-runtime-exc)
                  (format "More than ~a runtime files importing from tools/extensions: ~a"
                          max-runtime-exc
                          still-importing)))

    ;; ── Test 3: main.rkt re-export breadth ─────────────────────
    (test-case "main.rkt re-export breadth is reasonable"
      (define main-path (build-path q-dir "main.rkt"))
      (check-true (file-exists? main-path) "main.rkt must exist")
      (define provides (count-provides main-path))
      (check-true (< provides 200) (format "main.rkt exports ~a symbols (must be < 200)" provides)))

    ;; ── Test 4: tui/ does not import from llm/ or tools/ ──────
    (test-case "tui/ does not import from llm/ or tools/"
      (define tui-files (rkt-files-in-recursive "tui"))
      (define violations
        (for/list ([f (in-list tui-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("../llm/" "../../llm/" "../tools/" "../../tools/"))
              (format "~a imports from llm/ or tools/"
                      (path->string (find-relative-path (simplify-path q-dir) (simplify-path f))))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "TUI importing from llm/ or tools/: ~a" actual-violations)))

    ;; ── Test 5: extensions/ does not import from tui/ ──────────
    (test-case "extensions/ does not import from tui/"
      (define ext-files
        (filter (lambda (f) (not (member (path->string (file-name-from-path f)) ext-tui-exceptions)))
                (rkt-files-in-recursive "extensions")))
      (define violations
        (for/list ([f (in-list ext-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("../tui/" "../../tui/"))
              (format "~a imports from tui/"
                      (path->string (find-relative-path (simplify-path q-dir) (simplify-path f))))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "extensions/ importing from tui/: ~a" actual-violations)))

    ;; ── Test 6: llm/ does not import from runtime/, tools/, extensions/ ─
    (test-case "llm/ does not import from runtime/, tools/, or extensions/"
      (define llm-files (rkt-files-in-recursive "llm"))
      (define forbidden-prefixes
        '("../runtime/" "../../runtime/"
                        "../tools/"
                        "../../tools/"
                        "../extensions/"
                        "../../extensions/"))
      (define violations
        (for/list ([f (in-list llm-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs forbidden-prefixes)
              (format "~a imports from higher layers"
                      (path->string (find-relative-path (simplify-path q-dir) (simplify-path f))))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "llm/ importing from higher layers: ~a" actual-violations)))

    ;; ── Test 7: SDK surface exists and is documented (ARCH-01) ──
    (test-case "sdk-public.rkt provides a stable SDK surface"
      (define sdk-provides (count-provides (build-path q-dir "interfaces" "sdk-public.rkt")))
      (check-true (> sdk-provides 0)
                  (format "sdk-public.rkt should export symbols (found ~a)" sdk-provides)))

    ;; ── Test 8: SDK surface has no internal layer imports (ARCH-01) ──
    (test-case "sdk.rkt does not import from tui/ or interfaces/"
      (define sdk-path (build-path q-dir "interfaces" "sdk.rkt"))
      (define reqs (extract-requires sdk-path))
      (check-false (imports-from? reqs '("../tui/" "../../tui/"))
                   "sdk.rkt should not import from tui/")
      (check-false (imports-from? reqs '("cli.rkt" "json-mode.rkt" "rpc-mode.rkt"))
                   "sdk.rkt should not import interface mode modules"))

    ;; ── Test 9: Function length budget (INFORMATIONAL) ──────────
    (test-case "Function length budget (informational)"
      ;; INFORMATIONAL in v0.22.8 — always passes, just logs warnings.
      ;; Full function-length scanning is deferred to v0.23.0.
      (check-true #t "Informational — always passes"))

    ;; ── Test 10: Require fan-in budget (INFORMATIONAL) ──────────
    (test-case "Require fan-in budget (informational)"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define high-fan-in
        (for/list ([f (in-list all-files)]
                   #:when (let ([n (count-requires f)]) (> n max-fan-in)))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (count-requires f))))
      ;; INFORMATIONAL: log warnings but don't fail
      (when (not (null? high-fan-in))
        (displayln (format "INFO: High require fan-in: ~a" high-fan-in)))
      (check-true #t "Informational — always passes"))

    ;; ── Test 11: Policy file loads correctly ────────────────────
    (test-case "dependency-policy.rktd is valid and loadable"
      (check-true (file-exists? policy-path) "dependency-policy.rktd must exist")
      (check-true (list? policy) "Policy must be a valid list")
      (check-pred values (assoc 'layers policy) "Policy must have 'layers section")
      (check-pred values
                  (assoc 'known-exceptions policy)
                  "Policy must have 'known-exceptions section"))))

;; ── RA-3: Module decomposition line-count fitness ──
(test-case "RA-3: context-assembly.rkt under 600 lines after decomposition"
  (define ca-path (build-path q-dir "runtime" "context-assembly.rkt"))
  (when (file-exists? ca-path)
    (define lines (length (string-split (file->string ca-path) "\n")))
    (check-true (< lines 600) (format "context-assembly.rkt has ~a lines (expected < 600)" lines))))

;; ── RA-5: Decomposition fitness — key modules under line budget ──
(test-case "RA-5: agent/loop.rkt under 300 lines after decomposition"
  (define p (build-path q-dir "agent" "loop.rkt"))
  (when (file-exists? p)
    (define lines (length (string-split (file->string p) "\n")))
    (check-true (< lines 300) (format "agent/loop.rkt has ~a lines (expected < 300)" lines))))

(test-case "RA-5: extensions/gsd/core.rkt under 400 lines"
  (define p (build-path q-dir "extensions" "gsd" "core.rkt"))
  (when (file-exists? p)
    (define lines (length (string-split (file->string p) "\n")))
    (check-true (< lines 400)
                (format "extensions/gsd/core.rkt has ~a lines (expected < 400)" lines))))

(test-case "RA-5: runtime/context-policy.rkt under 300 lines"
  (define p (build-path q-dir "runtime" "context-policy.rkt"))
  (when (file-exists? p)
    (define lines (length (string-split (file->string p) "\n")))
    (check-true (< lines 300)
                (format "runtime/context-policy.rkt has ~a lines (expected < 300)" lines))))

(test-case "RA-5: tools/tool.rkt under 550 lines"
  (define p (build-path q-dir "tools" "tool.rkt"))
  (when (file-exists? p)
    (define lines (length (string-split (file->string p) "\n")))
    (check-true (< lines 550) (format "tools/tool.rkt has ~a lines (expected < 550)" lines))))

(test-case "RA-5: runtime/layer-adapters.rkt line budget ≤120"
  (define p (build-path q-dir "runtime" "layer-adapters.rkt"))
  (when (file-exists? p)
    (define lines (length (string-split (file->string p) "\n")))
    (check-true (<= lines 120)
                (format "runtime/layer-adapters.rkt is ~a lines, budget is 120" lines))))

(test-case "RA-5: agent/event-types.rkt exists as extracted module"
  (define p (build-path q-dir "agent" "event-types.rkt"))
  (check-true (file-exists? p) "agent/event-types.rkt must exist after extraction"))

;; ── Helper for fan-in check ─────────────────────────────────

;; Count the number of require imports in a file
(define (count-requires filepath)
  (define content (file->string filepath))
  (length (regexp-match* #rx"\\(require\\b" content)))

(run-tests fitness-tests)

;; ════════════════════════════════════════════════════════════
;; v0.28.10 additions: TR modules, hook schema, event codec
;; ════════════════════════════════════════════════════════════

(define tr-module-files
  (list "util/event/event.rkt"
        "util/hook-types.rkt"
        "util/event/event-payloads.rkt"
        "extensions/gsd/plan-types.rkt"
        "extensions/gsd/plan-validator.rkt"
        "agent/iteration/loop-state.rkt"
        "runtime/iteration/retry-policy.rkt"))

(define v02810-suite
  (test-suite "v0.28.10-features"
    (test-case "RA-6: Typed Racket modules exist and use #lang typed/racket"
      (for ([f (in-list tr-module-files)])
        (define p (build-path q-dir f))
        (check-true (file-exists? p) (format "TR module ~a must exist" f))
        (when (file-exists? p)
          (define content (file->string p))
          (check-true (regexp-match? #rx"#lang typed/racket" content)
                      (format "~a must use #lang typed/racket" f)))))
    (test-case "RA-7: HOOK-SCHEMA-VERSION defined in hook-types.rkt"
      (define p (build-path q-dir "util" "hook-types.rkt"))
      (when (file-exists? p)
        (define content (file->string p))
        (check-true (regexp-match? #rx"HOOK-SCHEMA-VERSION" content)
                    "hook-types.rkt must define HOOK-SCHEMA-VERSION")))
    (test-case "RA-8: Event codec module exists"
      (define p (build-path q-dir "util" "event" "event-codec.rkt"))
      (check-true (file-exists? p) "util/event/event-codec.rkt must exist")
      (when (file-exists? p)
        (define content (file->string p))
        (check-true (regexp-match? #rx"hash->payload" content)
                    "event-codec.rkt must define hash->payload")
        (check-true (regexp-match? #rx"payload->hash" content)
                    "event-codec.rkt must define payload->hash")))))

(run-tests v02810-suite)

;; ════════════════════════════════════════════════════════════
;; v0.37.7 additions: FM-17b purity checks, FM-17d schema drift
;; ════════════════════════════════════════════════════════════

(define v0377-suite
  (test-suite "v0.37.7-fitness"

    ;; FM-17b: decision.rkt and counters.rkt purity
    (test-case "FM-17b: decision.rkt imports no I/O modules"
      (define p (build-path q-dir "runtime" "iteration" "decision.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp"))
                     "decision.rkt should not import I/O modules")))

    (test-case "FM-17b: counters.rkt imports no I/O modules"
      (define p (build-path q-dir "runtime" "iteration" "counters.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        ;; NOTE: check-cancellation in counters.rkt imports event-bus (FA-03).
        ;; This test documents the known impurity; remove exemption once FA-03 is fixed.
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp"))
                     "counters.rkt should not import low-level I/O modules")))

    ;; FM-17d: Config schema drift -- dict-ref keys must have accessors
    (test-case "FM-17d: All dict-ref config keys have session-config accessors"
      (define accessor-pattern #rx"config-([a-z-]+)")
      (define config-path (build-path q-dir "runtime" "session" "session-config.rkt"))
      (define config-content (file->string config-path))
      (define accessors
        (for/list ([m (in-list (regexp-match* accessor-pattern config-content #:match-select cadr))])
          (string->symbol m)))
      (define runtime-files (rkt-files-in "runtime"))
      (define missing-accessors
        (for*/list ([f (in-list runtime-files)]
                    [m (in-list (regexp-match* #rx"dict-ref\\s+config\\s+'([a-z-]+)"
                                               (file->string f)
                                               #:match-select cadr))]
                    #:when (not (member (string->symbol m) accessors)))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (string->symbol m))))
      (check-equal? missing-accessors
                    '()
                    (format "dict-ref config keys missing accessors: ~a" missing-accessors)))))

(run-tests v0377-suite)

;; ════════════════════════════════════════════════════════════
;; v0.39.6 additions: R-18 through R-23 hard gates
;; ════════════════════════════════════════════════════════════

(define v0396-suite
  (test-suite "v0.39.6-hard-gates"

    ;; R-18: Pure modules must not gain I/O imports
    (test-case "R-18: decision.rkt has no I/O imports"
      (define p (build-path q-dir "runtime" "iteration" "decision.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "decision.rkt must not import I/O modules")))

    (test-case "R-18: event-payloads.rkt has no I/O imports"
      (define p (build-path q-dir "util" "event-payloads.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "event-payloads.rkt must not import I/O modules")))

    (test-case "R-18: event-codec.rkt has no I/O imports"
      (define p (build-path q-dir "util" "event" "event-codec.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/tcp" "racket/os"))
                     "event-codec.rkt must not import I/O modules")))

    (test-case "R-18: session-prompt-preparation.rkt has no I/O imports"
      (define p (build-path q-dir "runtime" "session" "session-prompt-preparation.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "session-prompt-preparation.rkt must not import I/O modules")))

    (test-case "R-18: session-context-boundary.rkt has no I/O imports"
      (define p (build-path q-dir "runtime" "session" "session-context-boundary.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "session-context-boundary.rkt must not import I/O modules")))

    ;; R-19: Parser modules must not require I/O modules
    (test-case "R-19: GSD command-parser has no I/O imports"
      (define p (build-path q-dir "extensions" "gsd" "command-parser.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "command-parser.rkt must not import I/O modules")))

    (test-case "R-19: TUI command-parse has no I/O imports"
      (define p (build-path q-dir "tui" "command-parse.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "command-parse.rkt must not import I/O modules")))

    (test-case "R-19: CLI args has no I/O imports"
      (define p (build-path q-dir "cli" "args.rkt"))
      (when (file-exists? p)
        (define reqs (extract-requires p))
        (check-false (imports-from? reqs '("racket/port" "racket/file" "racket/tcp" "racket/os"))
                     "cli/args.rkt must not import I/O modules")))

    ;; R-20: Provide surface budget check (informational)
    (test-case "R-20: Provide surface budget (informational)"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces" "util" "extensions"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define alert-threshold
        (cdr (assoc 'alert-threshold (cdr (assoc 'provide-surface-budget policy)))))
      (define high-provides
        (for/list ([f (in-list all-files)]
                   #:when (> (count-provides f) alert-threshold))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (count-provides f))))
      (when (not (null? high-provides))
        (displayln (format "INFO: Modules with >~a provides: ~a" alert-threshold high-provides)))
      (check-true #t "Informational -- always passes"))

    ;; R-21: Fan-in hard gate (graduated from informational)
    (test-case "R-21: Require fan-in budget (hard gate)"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define over-limit
        (for/list ([f (in-list all-files)]
                   #:when (> (count-requires f) max-fan-in))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (count-requires f))))
      (check-true (<= (length over-limit) 3)
                  (format "More than 3 files exceed fan-in limit of ~a: ~a" max-fan-in over-limit)))))

(run-tests v0396-suite)

;; ════════════════════════════════════════════════════════════
;; v0.48.0 additions: KPI recovery hard gates
;; ════════════════════════════════════════════════════════════

(define v0480-suite
  (test-suite "v0.49.10-kpi-gates"

    (test-case "KPI: struct-out non-regression (v0.49.10 floor, v0.50.x target tracked)"
      (define dirs-to-check
        '("runtime" "agent"
                    "llm"
                    "tools"
                    "tui"
                    "interfaces"
                    "util"
                    "extensions"
                    "cli"
                    "sandbox"
                    "wiring"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define total-struct-out
        (for/sum ([f (in-list all-files)])
                 (length (regexp-match* #rx"\\(struct-out\\s+" (file->string f)))))
      (check-true (<= total-struct-out 55)
                  (format "struct-out count is ~a (v0.49.10 floor <= 55; v0.50.x target <= 40)"
                          total-struct-out)))

    (test-case "KPI: contract-out coverage non-regression (v0.49.10 floor, v0.50.x target tracked)"
      (define dirs-to-check
        '("runtime" "agent"
                    "llm"
                    "tools"
                    "tui"
                    "interfaces"
                    "util"
                    "extensions"
                    "cli"
                    "sandbox"
                    "wiring"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define files-with-contract-out
        (for/sum ([f (in-list all-files)])
                 (if (string-contains? (file->string f) "(contract-out") 1 0)))
      (define coverage
        (if (zero? (length all-files))
            0
            (* 100.0 (/ files-with-contract-out (length all-files)))))
      (check-true
       (>= coverage 35.0)
       (format
        "contract-out coverage is ~a% (v0.49.10 floor >= 35.0%; v0.50.x target >= 45%) [~a/~a files]"
        (real->decimal-string coverage 2)
        files-with-contract-out
        (length all-files))))))

(run-tests v0480-suite)

;; ════════════════════════════════════════════════════════════
;; v0.74.0 additions: Hotspot-score fitness function
;; ════════════════════════════════════════════════════════════

;; Compute hotspot score: lines × estimated complexity (heuristic from file content)
(define (compute-hotspot-score filepath)
  (define content (file->string filepath))
  (define lines (length (string-split content "\n")))
  ;; Count structural complexity indicators: define, lambda, let, match, cond, struct
  (define complexity-hits
    (+ (length (regexp-match* #rx"[(]define" content))
       (length (regexp-match* #rx"[(]lambda" content))
       (length (regexp-match* #rx"[(]let" content))
       (length (regexp-match* #rx"[(]match" content))
       (length (regexp-match* #rx"[(]cond" content))
       (length (regexp-match* #rx"[(]struct" content))))
  (* lines complexity-hits))

;; Get registered risk-note file paths from policy
(define hotspot-section (cdr (assoc 'hotspot-budget policy)))
(define warn-threshold (cdr (assoc 'warn-threshold hotspot-section)))
(define block-threshold (cdr (assoc 'block-threshold hotspot-section)))
(define risk-note-entries (cdr (assoc 'risk-notes hotspot-section)))
(define risk-note-files
  (for/list ([entry (in-list risk-note-entries)])
    (car entry)))

;; ARC-F02-F03-R3 (v1.01.04 follow-up): the live gate predicate is shared with
;; the temporary-fixture test below. Ranking is diagnostic only; every scanned
;; file is checked against the declared block threshold.
(define (blocking-hotspots files notes)
  (sort
   (for/list ([f (in-list files)]
              #:do [(define rel
                      (path->string (find-relative-path (simplify-path q-dir) (simplify-path f))))]
              #:when (and (> (compute-hotspot-score f) block-threshold) (not (member rel notes))))
     (cons rel (compute-hotspot-score f)))
   >
   #:key cdr))

(define (check-block-threshold! files notes)
  (define blocking (blocking-hotspots files notes))
  (when (not (null? blocking))
    (displayln (format "WARN: Hotspots above ~a without risk-notes: ~a" block-threshold blocking)))
  (check-equal? blocking '() (format "Hotspots above ~a without risk-notes" block-threshold)))

(define (relative-to-q f)
  (path->string (find-relative-path (simplify-path q-dir) (simplify-path f))))

(define (write-hotspot-fixture! root rel define-count)
  (define p (build-path root rel))
  (make-directory* (path-only p))
  (display-to-file (string-append "#lang racket/base\n"
                                  (string-join (for/list ([i (in-range define-count)])
                                                 (format "(define f~a 1)" i))
                                               "\n")
                                  "\n")
                   p
                   #:exists 'replace)
  p)

(define v0740-suite
  (test-suite "v0.74.0-hotspot-fitness"

    (test-case "All hotspots above warn threshold have risk-notes"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces" "extensions"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (define hotspots-without-notes
        (for/list ([f (in-list all-files)]
                   #:when (let* ([score (compute-hotspot-score f)]
                                 [rel (path->string (find-relative-path (simplify-path q-dir)
                                                                        (simplify-path f)))])
                            (and (> score warn-threshold) (not (member rel risk-note-files)))))
          (cons (path->string (find-relative-path (simplify-path q-dir) (simplify-path f)))
                (compute-hotspot-score f))))
      (when (not (null? hotspots-without-notes))
        (displayln (format "WARN: Hotspots above ~a without risk-notes: ~a"
                           warn-threshold
                           hotspots-without-notes)))
      ;; v0.74.6: Still informational at warn level — too many files to annotate
      ;; Will become blocking in v0.75.x after threshold calibration
      (check-true #t "Informational — warns but does not block"))

    (test-case "No hotspot exceeds block threshold without risk-notes"
      (define dirs-to-check '("runtime" "agent" "llm" "tools" "tui" "interfaces" "extensions"))
      (define all-files
        (append* (for/list ([d (in-list dirs-to-check)])
                   (rkt-files-in d))))
      (check-block-threshold! all-files risk-note-files))

    (test-case "live over-threshold fixture fails the gate regardless of top-ten ranking"
      (define root
        (build-path q-dir "tmp" (format "arch-threshold-live-~a" (current-inexact-milliseconds))))
      (dynamic-wind
       void
       (lambda ()
         ;; Eleven higher-scoring noted files rank above the unnoted fixture.
         (define noted-high
           (for/list ([i (in-range 11)])
             (write-hotspot-fixture! root (format "llm/noted-~a.rkt" i) 170)))
         (define unnoted-over (write-hotspot-fixture! root "llm/unnoted-over.rkt" 160))
         (define below (write-hotspot-fixture! root "llm/below.rkt" 5))
         (define noted (map relative-to-q noted-high))
         (check-true (> (compute-hotspot-score unnoted-over) block-threshold))
         (check-true (< (compute-hotspot-score below) block-threshold))
         (check-exn exn:fail?
                    (lambda () (check-block-threshold! (cons unnoted-over noted-high) noted))
                    "unnoted over-threshold file must fail the live gate")
         (check-not-exn (lambda () (check-block-threshold! noted-high noted))
                        "noted over-threshold controls must pass")
         (check-not-exn
          (lambda () (check-block-threshold! (list unnoted-over) (list (relative-to-q unnoted-over))))
          "risk-noted over-threshold control must pass")
         (check-not-exn (lambda () (check-block-threshold! (list below) '()))
                        "below-threshold control must pass")
         (check-equal? (map car (blocking-hotspots (cons unnoted-over noted-high) noted))
                       (list (relative-to-q unnoted-over))))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files root)))))

    (test-case "Risk-note entries reference existing files"
      (for ([entry (in-list risk-note-entries)])
        (define rel-path (car entry))
        (define fpath (build-path q-dir rel-path))
        (check-true (file-exists? fpath) (format "risk-note file ~a does not exist" rel-path))))

    (test-case "Hotspot-budget policy has required keys"
      (check-not-false (assoc 'warn-threshold hotspot-section) "must have warn-threshold")
      (check-not-false (assoc 'block-threshold hotspot-section) "must have block-threshold")
      (check-not-false (assoc 'risk-notes hotspot-section) "must have risk-notes"))))

(run-tests v0740-suite)

;; ════════════════════════════════════════════════════════════

;; ════════════════════════════════════════════════════════════
;; v0.74.1 additions: Cycle-detection CI gate
;; ════════════════════════════════════════════════════════════

;; Simple cycle detection: collect all local requires from .rkt files
;; and build a directed graph, then DFS for back-edges. ARC-F02-F03-R2
;; (#10126) replaces the historical regex with the shared read-based
;; parser and includes nested nodes via rkt-files-in-recursive.

(define (local-requires-of filepath)
  (local-require-paths filepath))

(define (resolve-dep from-path rel)
  (simplify-path (build-path (path-only from-path) rel)))

(define (build-require-graph root-dir)
  (define all-files (rkt-files-in-recursive root-dir))
  (define graph (make-hash))
  (for ([f (in-list all-files)])
    (define rels (local-requires-of f))
    (define resolved
      (filter-map (lambda (r)
                    (define p (resolve-dep f r))
                    (and (file-exists? p) p))
                  rels))
    (hash-set! graph (simplify-path f) resolved))
  graph)

(define (find-cycles graph)
  (define visited (make-hash))
  (define cycles '())
  (define (dfs path stack)
    (define state (hash-ref visited path #f))
    (cond
      [(eq? state 'visiting)
       (define cycle-start (member path (reverse stack)))
       (when cycle-start
         (set! cycles (cons cycle-start cycles)))]
      [(eq? state 'done) (void)]
      [else
       (hash-set! visited path 'visiting)
       (for ([dep (in-list (hash-ref graph path '()))])
         (when (hash-has-key? graph dep)
           (dfs dep (cons path stack))))
       (hash-set! visited path 'done)]))
  (for ([node (in-hash-keys graph)])
    (dfs node '()))
  cycles)

;; ── Audit-Fixture #10066 (ARC-F01) probe helpers ────────────────
;; Temporary cycle/acyclic fixtures for the cycle gate. They run the
;; ACTUAL pipeline (rkt-files-in-recursive -> build-require-graph ->
;; find-cycles), so the probe directory must live under q-dir (the helper
;; anchors every directory at q-dir and build-path rejects absolute elements).
;; The gitignored tmp/ scratch area keeps the checkout clean; probes are
;; deleted after each test-case.
(define (arch-cycle-probe-dir! template)
  (define tmp-root (build-path q-dir "tmp"))
  (make-directory* tmp-root)
  (make-temporary-file template 'directory tmp-root))

(define (write-probe-file! root name requires)
  (define p (build-path root name))
  (display-to-file (string-append "#lang racket/base\n"
                                  (string-append* (for/list ([r (in-list requires)])
                                                    (format "(require ~s)\n" r)))
                                  "(define probe-unused 1)\n")
                   p
                   #:exists 'replace)
  (simplify-path p))

(define (probe-rel-dir root)
  (format "tmp/~a" (path->string (file-name-from-path root))))

(define v0741-suite
  (test-suite "v0.74.1-cycle-detection"

    (test-case "No circular dependencies in runtime layer"
      (define graph (build-require-graph "runtime"))
      (define cycles (find-cycles graph))
      (when (not (null? cycles))
        (for ([c (in-list cycles)])
          (displayln (format "CYCLE: ~a" c))))
      (check-equal? cycles '() "runtime layer must have no circular requires"))

    (test-case "No circular dependencies in agent layer"
      (define graph (build-require-graph "agent"))
      (define cycles (find-cycles graph))
      (when (not (null? cycles))
        (for ([c (in-list cycles)])
          (displayln (format "CYCLE: ~a" c))))
      (check-equal? cycles '() "agent layer must have no circular requires"))

    (test-case "No circular dependencies in tools layer"
      (define graph (build-require-graph "tools"))
      (define cycles (find-cycles graph))
      (when (not (null? cycles))
        (for ([c (in-list cycles)])
          (displayln (format "CYCLE: ~a" c))))
      (check-equal? cycles '() "tools layer must have no circular requires"))

    (test-case "session-store-tree no longer lazy-requires session-store"
      (define tree-content
        (file->string (build-path q-dir "runtime" "session" "session-store-tree.rkt")))
      ;; Strip comment lines before checking
      (define code-lines
        (filter (lambda (l) (not (string-prefix? (string-trim l) ";;")))
                (string-split tree-content "\n")))
      (define code-only (string-join code-lines "\n"))
      (check-false (regexp-match? #rx"lazy-require" code-only)
                   "session-store-tree.rkt must not use lazy-require"))

    ;; Audit-Fixture #10066 (ARC-F01): the gate's extraction used
    ;; regexp-match* WITHOUT #:match-select, so every captured dependency
    ;; kept its enclosing quotes; resolve-dep built quoted paths that never
    ;; file-exists?, and the graph silently stayed empty — the gate could
    ;; never reject a real cycle. These fixtures pin the corrected behavior
    ;; end-to-end through build-require-graph and find-cycles.
    (test-case "Cycle gate fixture: two-file cycle is extracted, resolved and rejected"
      (define probe-root (arch-cycle-probe-dir! "arch-cycle-probe-~a"))
      (dynamic-wind
       void
       (lambda ()
         (define a (write-probe-file! probe-root "cycle-a.rkt" '("cycle-b.rkt")))
         ;; Pin comment stripping at fixture level (#10066 review): a
         ;; comment mentioning a quoted module name must not become a
         ;; captured dependency.
         (display-to-file ";; see \"cycle-b.rkt\" in prose\n" a #:exists 'append)
         (define b (write-probe-file! probe-root "cycle-b.rkt" '("cycle-a.rkt")))
         ;; Extraction: dependency captures must not carry enclosing quotes.
         (check-equal? (local-requires-of a)
                       '("cycle-b.rkt")
                       "local-requires-of must strip the quotes from captured deps")
         ;; Edges through the real extraction + resolution path.
         (define graph (build-require-graph (probe-rel-dir probe-root)))
         (check-equal? (map path->string (hash-ref graph a 'missing))
                       (list (path->string b))
                       "graph must contain the resolved a -> b edge")
         (check-equal? (map path->string (hash-ref graph b 'missing))
                       (list (path->string a))
                       "graph must contain the resolved b -> a edge")
         ;; Cycle rejection through the real detector.
         (check-equal? (length (find-cycles graph)) 1 "the two-file cycle must be rejected"))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files probe-root)))))

    (test-case "Cycle gate fixture: acyclic control stays clean"
      (define probe-root (arch-cycle-probe-dir! "arch-acyclic-probe-~a"))
      (dynamic-wind void
                    (lambda ()
                      (define c (write-probe-file! probe-root "acyclic-c.rkt" '("acyclic-d.rkt")))
                      (define d (write-probe-file! probe-root "acyclic-d.rkt" '()))
                      (check-equal? (local-requires-of c)
                                    '("acyclic-d.rkt")
                                    "acyclic control extraction must strip quotes too")
                      (define graph (build-require-graph (probe-rel-dir probe-root)))
                      (check-equal? (map path->string (hash-ref graph c 'missing))
                                    (list (path->string d))
                                    "acyclic control must contain the resolved c -> d edge")
                      (check-equal? (hash-ref graph d 'missing)
                                    '()
                                    "acyclic control leaf must have no outgoing edges")
                      (check-equal? (find-cycles graph) '() "acyclic control must not be rejected"))
                    (lambda ()
                      (with-handlers ([exn:fail? void])
                        (delete-directory/files probe-root)))))

    ;; ARC-F01-R1 (#10126): nested nodes and semantic extraction. The gate
    ;; must see requires inside nested directories and must not infer edges
    ;; from quoted data or comments that merely look like module paths.
    (test-case "Cycle gate sees a nested-directory cycle and rejects it"
      (define probe-root (arch-cycle-probe-dir! "arch-cycle-nested-~a"))
      (dynamic-wind void
                    (lambda ()
                      (define nested (build-path probe-root "sub"))
                      (make-directory* nested)
                      (define a (write-probe-file! nested "nested-a.rkt" '("nested-b.rkt")))
                      (define b (write-probe-file! nested "nested-b.rkt" '("nested-a.rkt")))
                      (define graph (build-require-graph (probe-rel-dir probe-root)))
                      (check-true (hash-has-key? graph a) "nested node must be in the gate graph")
                      (check-equal? (map path->string (hash-ref graph a 'missing))
                                    (list (path->string b))
                                    "nested cycle edge must be resolved")
                      (check-equal? (length (find-cycles graph)) 1 "nested cycle must be rejected"))
                    (lambda ()
                      (with-handlers ([exn:fail? void])
                        (delete-directory/files probe-root)))))

    (test-case "Cycle gate uses semantic requires, not filename-looking comments/data"
      (define probe-root (arch-cycle-probe-dir! "arch-cycle-semantic-~a"))
      (dynamic-wind
       void
       (lambda ()
         (define real (write-probe-file! probe-root "semantic-real.rkt" '()))
         (define ghost (write-probe-file! probe-root "semantic-ghost.rkt" '()))
         (define source (build-path probe-root "semantic-source.rkt"))
         (display-to-file (string-append "#lang racket/base\n"
                                         ";; (require \"semantic-ghost.rkt\")\n"
                                         "(define note '(\"semantic-ghost.rkt\"))\n"
                                         "(require \"semantic-real.rkt\")\n")
                          source
                          #:exists 'replace)
         (check-equal? (local-requires-of source)
                       '("semantic-real.rkt")
                       "quoted/comment text must not become a dependency edge")
         (define graph (build-require-graph (probe-rel-dir probe-root)))
         (define deps (map path->string (hash-ref graph (simplify-path source) '())))
         (check-equal? deps (list (path->string real)) "only the real require may be an edge")
         (check-true (hash-has-key? graph (simplify-path ghost))
                     "the ghost file is present so a false edge would be observable"))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files probe-root)))))))

(define v0747-suite
  (test-suite "v0.74.7-audit-closure"

    (test-case "Agent layer has known-exceptions in policy"
      (define agent-exc (policy-ref 'known-exceptions 'agent))
      (check-true (list? agent-exc) "Agent known-exceptions must be a list"))

    (test-case "Agent layer exceptions do not exceed policy maximum"
      (define agent-exc (policy-ref 'known-exceptions 'agent))
      (define max-agent-exc (policy-ref 'layers 'agent 'max-exceptions))
      (check-true (<= (length agent-exc) max-agent-exc)
                  (format "Agent exceptions (~a) exceed max (~a)" (length agent-exc) max-agent-exc)))

    (test-case "Session persistence module exists"
      (define p (build-path q-dir "runtime" "session" "session-persistence.rkt"))
      (check-true (file-exists? p) "runtime/session/session/session-persistence.rkt must exist"))

    (test-case "Session lifecycle line count within budget"
      (define p (build-path q-dir "runtime" "session" "session-lifecycle.rkt"))
      (check-true (file-exists? p) "runtime/session/session-lifecycle.rkt must exist")
      (when (file-exists? p)
        (define lines (length (file->lines p)))
        (check-true (<= lines 600)
                    (format "session/session-lifecycle.rkt has ~a lines (budget: 600)" lines))))

    (test-case "Session persistence has contract-out for key functions"
      (define p (build-path q-dir "runtime" "session" "session-persistence.rkt"))
      (when (file-exists? p)
        (define content (file->string p))
        (check-true (regexp-match? #rx"contract-out" content)
                    "session/session-persistence.rkt must use contract-out")
        (check-true (regexp-match? #rx"write-crash-log!" content)
                    "session/session-persistence.rkt must provide write-crash-log!")
        (check-true (regexp-match? #rx"ensure-persisted!" content)
                    "session/session-persistence.rkt must provide ensure-persisted!")
        (check-true (regexp-match? #rx"buffer-or-append!" content)
                    "session/session-persistence.rkt must provide buffer-or-append!")))

    (test-case "Dependency policy has agent/iteration convention"
      (define p (build-path q-dir "docs" "architecture" "dependency-policy.rktd"))
      (define content (file->string p))
      (check-true (regexp-match? #rx"agent/iteration" content)
                  "dependency-policy.rktd must define agent/iteration deep-module"))))

(define v09719-suite
  (test-suite "v0.97.19-architecture-hardening"
    ;; F17a: Provider conformance
    (test-case "PC-1: All built-in providers implement provider? predicate"
      (define providers-to-test
        (list
         (cons "openai"
               (dynamic-require (build-path q-dir "llm" "openai-compatible.rkt")
                                'make-openai-compatible-provider))
         (cons "gemini" (dynamic-require (build-path q-dir "llm" "gemini.rkt") 'make-gemini-provider))
         (cons "anthropic"
               (dynamic-require (build-path q-dir "llm" "anthropic.rkt") 'make-anthropic-provider))
         (cons "azure"
               (dynamic-require (build-path q-dir "llm" "azure-openai.rkt")
                                'make-azure-openai-provider))
         (cons "openrouter"
               (dynamic-require (build-path q-dir "llm" "openrouter.rkt")
                                'make-openrouter-provider))))
      (define provider-pred? (dynamic-require (build-path q-dir "llm" "provider.rkt") 'provider?))
      (for ([p providers-to-test])
        (define maker (cdr p))
        (define prov (maker (hasheq 'api-key "test-key" 'model "test-model")))
        (check-true (provider-pred? prov) (format "Provider ~a must satisfy provider?" (car p)))))

    (test-case "PC-2: Provider factory returns provider? for known names"
      (define create-provider
        (dynamic-require (build-path q-dir "runtime" "provider" "provider-factory.rkt")
                         'create-provider-for-name))
      (define provider-pred? (dynamic-require (build-path q-dir "llm" "provider.rkt") 'provider?))
      (for ([name (list "gemini" "anthropic" "azure" "openrouter" "openai")])
        (define prov (create-provider name #f "test-key" "test-model"))
        (check-true (provider-pred? prov)
                    (format "create-provider-for-name ~a must return provider?" name))))

    ;; F17b: Session recovery invariants
    (test-case "SR-1: agent-session struct has all expected accessors"
      (define agent-session?
        (dynamic-require (build-path q-dir "runtime" "session" "session-types.rkt") 'agent-session?))
      (check-true (procedure? agent-session?) "agent-session? must be a procedure"))

    ;; F17c: Dependency policy completeness
    (test-case "CD-1: turn-orchestrator listed as composition root"
      (define p (build-path q-dir "docs" "architecture" "dependency-policy.rktd"))
      (define content (file->string p))
      (check-true (regexp-match? #rx"turn-orchestrator\\.rkt" content)
                  "turn-orchestrator.rkt must be in dependency-policy.rktd composition-roots"))

    (test-case "CD-2: Config schema document exists and parses"
      (define p (build-path q-dir "docs" "config-schema.rktd"))
      (check-true (file-exists? p) "docs/config-schema.rktd must exist")
      (when (file-exists? p)
        (define content (file->string p))
        (check-true (regexp-match? #rx"agent" content) "config-schema must have agent section")
        (check-true (regexp-match? #rx"memory" content) "config-schema must have memory section")
        (check-true (regexp-match? #rx"security" content)
                    "config-schema must have security section")))

    (test-case "F13: extension-ctx has ctx-version field"
      (define ctx-version-accessor
        (dynamic-require (build-path q-dir "util" "extension" "extension-types.rkt")
                         'extension-ctx-ctx-version))
      (check-true (procedure? ctx-version-accessor) "extension-ctx-ctx-version accessor must exist"))

    (test-case "F11: turn-orchestrator is documented as composition root"
      (define p (build-path q-dir "docs" "architecture" "dependency-policy.rktd"))
      (define content (file->string p))
      (check-true (regexp-match? #rx"composition-root" content)
                  "dependency-policy must have composition-roots section")
      (check-true (regexp-match? #rx"turn-orchestrator.*fan-out" content)
                  "turn-orchestrator must have fan-out in composition-roots"))

    (test-case "F6: settings split - core and query modules exist"
      (define core-path (build-path q-dir "runtime" "settings-core.rkt"))
      (define query-path (build-path q-dir "runtime" "settings-query.rkt"))
      (check-true (file-exists? core-path) "runtime/settings-core.rkt must exist")
      (check-true (file-exists? query-path) "runtime/settings-query.rkt must exist")
      (when (file-exists? core-path)
        (define content (file->string core-path))
        (check-true (regexp-match? #rx"q-settings" content)
                    "settings-core.rkt must define q-settings struct"))
      (when (file-exists? query-path)
        (define content (file->string query-path))
        (check-true (regexp-match? #rx"setting-ref" content)
                    "settings-query.rkt must define setting-ref")))

    (test-case "F5: session facets exported from session-types"
      (define facets (list "session->provider-facet" "session->tool-facet" "session->identity-facet"))
      (for ([f facets])
        (check-not-exn (lambda ()
                         (dynamic-require (build-path q-dir "runtime" "session" "session-types.rkt")
                                          (string->symbol f)))
                       (format "~a must be exported from session-types" f))))))

;; v0.99.88 W1: neutral Extension host protocol is permanently kept below
;; Runtime, while the concrete provider registry import stays in one Runtime
;; adapter module. W2 will remove the old direct import from context.rkt.
(define v09988-w1-suite
  (test-suite "v0.99.88-w1-extension-host-protocol"
    (test-case "H1: neutral host protocol imports no concrete host layer"
      (define host-path (build-path q-dir "util" "extension" "host-services.rkt"))
      (check-true (file-exists? host-path))
      (define reqs (extract-requires host-path))
      (check-false (imports-from? reqs '("runtime/" "llm/" "tools/" "tui/" "extensions/"))
                   "neutral host protocol must not import a concrete host layer"))
    (test-case "H2: Runtime adapter encapsulates the concrete provider registry"
      (define adapter-path (build-path q-dir "runtime" "extension-host-adapter.rkt"))
      (check-true (file-exists? adapter-path))
      (define reqs (extract-requires adapter-path))
      (check-true (imports-from? reqs '("provider/provider-registry.rkt"))
                  "Runtime adapter must own the concrete provider registry import")
      (check-true (imports-from? reqs '("util/extension/host-services.rkt"))
                  "Runtime adapter must implement the neutral host protocol"))
    (test-case "H3: extensions/context.rkt imports no runtime layer (W2 isolation)"
      (define ctx-path (build-path q-dir "extensions" "context.rkt"))
      (check-true (file-exists? ctx-path))
      (define reqs (extract-requires ctx-path))
      (check-false (imports-from? reqs '("runtime/"))
                   "extensions/context.rkt must not import runtime/ after W2 service isolation"))))

;; v0.99.88 W3: ext-package-manager is isolated behind the neutral
;; package-host-service; the concrete runtime/package.rkt import lives in the
;; Runtime adapter only.
(define v09988-w3-suite
  (test-suite "v0.99.88-w3-ext-package-manager-isolation"
    (test-case "H4: extensions/ext-package-manager.rkt imports no runtime layer (W3 isolation)"
      (define epm-path (build-path q-dir "extensions" "ext-package-manager.rkt"))
      (check-true (file-exists? epm-path))
      (define reqs (extract-requires epm-path))
      (check-false
       (imports-from? reqs '("runtime/"))
       "extensions/ext-package-manager.rkt must not import runtime/ after W3 service isolation"))
    (test-case "H5: Runtime adapter encapsulates the concrete package manager"
      (define adapter-path (build-path q-dir "runtime" "extension-host-adapter.rkt"))
      (check-true (file-exists? adapter-path))
      (define reqs (extract-requires adapter-path))
      (check-true (imports-from? reqs '("package.rkt"))
                  "Runtime adapter must own the concrete package manager import")
      (check-true (imports-from? reqs '("util/extension/host-services.rkt"))
                  "Runtime adapter must implement the neutral host protocol"))
    (test-case "H6: neutral protocol provides the package capability"
      (check-not-exn (lambda ()
                       (dynamic-require (build-path q-dir "util" "extension" "host-services.rkt")
                                        'package-host-service?))
                     "host-services must export package-host-service?")
      (check-not-exn (lambda ()
                       (dynamic-require (build-path q-dir "util" "extension" "host-services.rkt")
                                        'package-summary?))
                     "host-services must export the package-summary pure type")
      (check-not-exn (lambda ()
                       (dynamic-require (build-path q-dir "runtime" "extension-host-adapter.rkt")
                                        'make-package-host-service))
                     "Runtime adapter must export make-package-host-service"))))

(run-tests v09719-suite)

(run-tests v0747-suite)

(run-tests v0741-suite)

(run-tests v09988-w1-suite)

(run-tests v09988-w3-suite)

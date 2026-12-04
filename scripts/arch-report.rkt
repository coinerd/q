#lang racket

;; scripts/arch-report.rkt — Architecture fitness report generator
;;
;; Generates a summary of architecture health:
;;   - Module sizes (lines of code)
;;   - Oversized modules (> 900 LOC threshold)
;;   - Layer boundary violations
;;   - STABILITY annotation coverage
;;   - Dependency policy compliance
;;
;; Usage:
;;   racket scripts/arch-report.rkt              # full report
;;   racket scripts/arch-report.rkt --ci         # CI mode: exit 1 on violations
;;   racket scripts/arch-report.rkt --json       # JSON output

(require "../util/error/error-helpers.rkt")
(require racket/port
         racket/string
         racket/list
         racket/file
         racket/match
         racket/runtime-path
         json
         "arch-extract.rkt")

(define-runtime-path policy-path "../docs/architecture/dependency-policy.rktd")

;; ── Configuration ──

(define MODULE-SIZE-THRESHOLD 900)
(define Q-DIR
  (simplify-path (if (getenv "Q_DIR")
                     (string->path (getenv "Q_DIR"))
                     ;; Script is in q/scripts/; go up two levels to project root, then into q/
                     (build-path (current-directory) ".." "q"))))

;; Known large modules that are exempt from size threshold
;; (tracked in docs/architecture/dependency-policy.rktd)
(define KNOWN-LARGE
  '("runtime/agent-session.rkt" "runtime/session-lifecycle.rkt"
                                "runtime/runtime-helpers.rkt"
                                "runtime/tool-coordinator.rkt"
                                "runtime/turn-orchestrator.rkt"
                                "runtime/package.rkt"
                                "runtime/extension-catalog.rkt"))

;; ── Helpers ──

(define (rkt-files-under dir)
  (define full-dir (build-path Q-DIR dir))
  (if (directory-exists? full-dir)
      (sort (filter (λ (f) (regexp-match? #rx"\\.rkt$" (path->string f)))
                    (find-files (lambda (p) (file-exists? p)) full-dir))
            path<?)
      '()))

(define (source-file? abs-path)
  (define rel (relative-path abs-path))
  (not (or (string-prefix? rel "tests/")
           (string-prefix? rel "examples/")
           (string-prefix? rel "benchmarks/"))))

(define (all-rkt-files)
  (sort (filter (λ (f) (and (regexp-match? #rx"\\.rkt$" (path->string f)) (source-file? f)))
                (find-files (lambda (p) (file-exists? p)) Q-DIR))
        path<?))

(define (line-count filepath)
  (with-handlers ([exn:fail? (lambda (e) 0)])
    (length (string-split (file->string filepath) "\n"))))

(define (relative-path abs-path)
  (path->string (find-relative-path Q-DIR abs-path)))

(define (has-stability-annotation? filepath)
  (with-safe-fallback #f
                      (define src (file->string filepath))
                      (or (regexp-match? #rx";;\\s*STABILITY:" src)
                          (regexp-match? #rx"#lang typed/racket" src))))

;; Require extraction is shared with the fitness gate and test helpers via
;; arch-extract.rkt (ARC-F02-F03-R2 #10126/#10127). The old private reader
;; silently dropped require/typed and mis-read prefix-in, and swallowed
;; reader errors; the shared reader handles those forms and fails closed.

;; ── Layer definitions ──

(define LAYERS
  '(("foundation" . ("util/" "agent/types.rkt"))
    ("core" . ("llm/" "util/event/event-bus.rkt" "agent/loop.rkt" "agent/queue.rkt"))
    ("tools" . ("tools/" "sandbox/"))
    ("runtime" . ("runtime/" "extensions/" "agent/iteration.rkt"))
    ("interfaces" . ("interfaces/" "cli/" "tui/"))))

(define (layer-of path)
  (for/first ([layer LAYERS]
              #:when (for/or ([prefix (cdr layer)])
                       (string-prefix? path prefix)))
    (car layer)))

;; For layer boundary checks: which layers can depend on which
;; foundation → nothing below
;; core → foundation
;; tools → foundation, core
;; runtime → foundation, core, tools
;; interfaces → all
(define ALLOWED-DEPS
  '(("foundation" . ()) ("core" . ("foundation"))
                        ("tools" . ("foundation" "core"))
                        ("runtime" . ("foundation" "core" "tools"))
                        ("interfaces" . ("foundation" "core" "tools" "runtime"))))

;; ── Owner-approved Agent→LLM contract gate (#10128) ──

(define policy (call-with-input-file policy-path read))
(define agent-llm-policy (cdr (assoc 'agent-llm-contracts policy)))
(define allowed-llm-modules (cdr (assoc 'allowed-modules agent-llm-policy)))
(define allowed-llm-only-in (cdr (assoc 'allowed-only-in agent-llm-policy)))
(define forbidden-llm-modules (cdr (assoc 'forbidden-modules agent-llm-policy)))

;; ARC-F02-F03-R2 (v1.01.04 follow-up): evaluate every target of a require
;; spec. A compound spec is never approved because its first target happens
;; to be allowed; phase wrappers with several targets produce structured
;; violations instead of an unhandled append* error.
(define (normalize-llm-paths spec)
  ;; Keep the target extraction on its own line: the dependency linter scans
  ;; require-shaped tokens textually and otherwise mistakes this call for a
  ;; module import on the following iterator line.
  (define targets (require-spec->paths spec))
  (for/list ([p (in-list targets)]
             #:when (regexp-match #px"llm/[A-Za-z0-9_/-]+\\.rkt" p))
    (car (regexp-match #px"llm/[A-Za-z0-9_/-]+\\.rkt" p))))

(define (only-in-symbols-for spec path)
  (cond
    [(and (pair? spec)
          (eq? (car spec) 'only-in)
          (equal? (normalize-llm-paths (cadr spec)) (list path)))
     (cddr spec)]
    [(and (pair? spec) (eq? (car spec) 'prefix-in) (pair? (cdr spec)))
     (only-in-symbols-for (last spec) path)]
    [(and (pair? spec)
          (memq (car spec)
                '(for-syntax for-template
                             for-label
                             for-meta)))
     (define found (filter values (map (lambda (s) (only-in-symbols-for s path)) (cdr spec))))
     (and (pair? found) (apply append found))]
    [else #f]))

(define (agent-llm-path-violation rel spec norm)
  (define symbols (only-in-symbols-for spec norm))
  (cond
    [(member norm forbidden-llm-modules) (list rel norm "forbidden-concrete-implementation")]
    [(member norm allowed-llm-modules) #f]
    [(and symbols
          (pair? symbols)
          (let ([entry (assoc norm allowed-llm-only-in)])
            (and entry
                 (andmap (lambda (s)
                           (member (if (symbol? s)
                                       (symbol->string s)
                                       s)
                                   (cdr entry)))
                         symbols))))
     #f]
    [else (list rel norm "unapproved-agent-llm-import")]))

(define (agent-llm-spec-violation rel spec)
  (filter values
          (for/list ([norm (in-list (normalize-llm-paths spec))])
            (agent-llm-path-violation rel spec norm))))

(define (agent-llm-violations files)
  (for*/list ([f (in-list files)]
              [rel (in-value (relative-path f))]
              #:when (string-prefix? rel "agent/")
              [req (in-list (extract-requires f))]
              [violation (in-list (agent-llm-spec-violation rel req))])
    violation))

;; The coarse `arch-report` layer table is not the authoritative boundary
;; policy. Its `..` target resolution is explicitly bounded to the historical
;; cwd-relative behavior; authoritative boundary enforcement lives in
;; tests/test-arch-boundaries.rkt and tests/test-arch-fitness.rkt using the
;; shared parser and recursive scans. See docs/architecture/gate-scope.md.

;; ── Report generation ──

(define (generate-report)
  (define files (all-rkt-files))
  (define results (make-hash))

  ;; Module sizes
  (define sizes
    (for/list ([f files])
      (define rel (relative-path f))
      (define lc (line-count f))
      (list rel lc)))

  ;; Oversized modules
  (define oversized
    (filter (λ (s) (and (> (second s) MODULE-SIZE-THRESHOLD) (not (member (first s) KNOWN-LARGE))))
            sizes))

  ;; STABILITY annotations
  (define unannotated (filter (λ (f) (not (has-stability-annotation? f))) files))

  ;; Layer boundary violations
  (define violations
    (for*/list ([f files]
                [req (extract-requires f)]
                [path (require-spec->paths req)]
                #:when (string-prefix? path ".."))
      (define rel (relative-path f))
      (define source-layer (layer-of rel))
      (define target-rel (path->string (simplify-path (build-path (path-only rel) path))))
      (define target-layer (layer-of target-rel))
      (define allowed (and source-layer target-layer (cdr (assoc source-layer ALLOWED-DEPS))))
      (if (and source-layer
               target-layer
               (not (equal? source-layer target-layer))
               (not (member target-layer (or allowed '()))))
          (list rel path source-layer target-layer)
          #f)))

  (hash 'total-modules
        (length files)
        'total-loc
        (apply + (map second sizes))
        'oversized-modules
        (length oversized)
        'oversized-details
        oversized
        'unannotated-modules
        (length unannotated)
        'unannotated-details
        (map relative-path unannotated)
        'boundary-violations
        (length (filter values violations))
        'violation-details
        (filter values violations)
        'agent-llm-violations
        (length (agent-llm-violations files))
        'agent-llm-violation-details
        (agent-llm-violations files)))

(define (path-only p)
  (define parts (string-split p "/"))
  (string-join (drop-right parts 1) "/"))

(define (print-report report)
  (printf "=== Architecture Fitness Report ===\n\n")
  (printf "Total modules: ~a\n" (hash-ref report 'total-modules))
  (printf "Total LOC: ~a\n" (hash-ref report 'total-loc))
  (printf "Oversized modules (>~a LOC): ~a\n"
          MODULE-SIZE-THRESHOLD
          (hash-ref report 'oversized-modules))
  (for ([d (hash-ref report 'oversized-details)])
    (printf "  ⚠ ~a (~a LOC)\n" (first d) (second d)))
  (printf "Unannotated modules: ~a\n" (hash-ref report 'unannotated-modules))
  (for ([d (hash-ref report 'unannotated-details)])
    (printf "  ⚠ ~a\n" d))
  (printf "Boundary violations: ~a\n" (hash-ref report 'boundary-violations))
  (for ([d (hash-ref report 'violation-details)])
    (printf "  ✗ ~a → ~a (~a → ~a)\n" (first d) (second d) (third d) (fourth d)))
  (printf "Agent→LLM policy violations: ~a\n" (hash-ref report 'agent-llm-violations))
  (for ([d (hash-ref report 'agent-llm-violation-details)])
    (printf "  ✗ ~a → ~a (~a)\n" (first d) (second d) (third d))))

(define (has-issues? report)
  (or (> (hash-ref report 'oversized-modules) 0)
      (> (hash-ref report 'boundary-violations) 0)
      (> (hash-ref report 'agent-llm-violations) 0)))

;; ── Main ──

(define ci-mode? (member "--ci" (vector->list (current-command-line-arguments))))
(define json-mode? (member "--json" (vector->list (current-command-line-arguments))))

(define report (generate-report))

(cond
  [json-mode? (write-json report)]
  [else (print-report report)])

(when ci-mode?
  (when (has-issues? report)
    (printf "\n❌ Architecture gate FAILED\n")
    (exit 1))
  (printf "\n✅ Architecture gate PASSED\n"))

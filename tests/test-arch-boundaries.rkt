#lang racket

;; @speed fast  ;; @suite arch

;; BOUNDARY: integration

;; tests/test-arch-boundaries.rkt — Architecture layer boundary tests
;; @boundary unit
;;
;; Verifies that layering constraints are maintained:
;;   - Only known exceptions in runtime/ may import from tools/ or extensions/
;;   - TUI modules must not import from llm/, tools/
;;   - extensions/ must not import from tui/ (with known exceptions)
;;   - llm/ must not import from runtime/, tools/, extensions/
;;
;; Data source: docs/architecture/dependency-policy.rktd
;; Refs: #432, ARCH-01

(require rackunit
         rackunit/text-ui
         "helpers/arch-utils.rkt"
         racket/date)

;; Load policy from single source of truth
(define policy-path (build-path q-dir "docs" "architecture" "dependency-policy.rktd"))

(define policy (call-with-input-file policy-path read))

(define (policy-ref section . keys)
  (let loop ([data (cdr (assoc section policy))]
             [ks keys])
    (if (null? ks)
        data
        (loop (cdr (assoc (car ks) data)) (cdr ks)))))

;; ============================================================
;; Boundary tests
;; ============================================================

(define (exception-metadata-error layer entry)
  (define name (car entry))
  (define fields (cdr entry))
  (define (field key)
    (and (pair? fields) (assoc key fields)))
  (define (value key)
    (define found (field key))
    (and found (cdr found)))
  (define revisit-field (field 'revisit-by))
  (define permanent-field (field 'permanent-waiver))
  (define justification-field (field 'waiver-justification))
  (cond
    [(not (and (string? (value 'owner)) (non-empty-string? (value 'owner))))
     (format "~a/~a: missing owner" layer name)]
    [(not (and (string? (value 'rationale)) (non-empty-string? (value 'rationale))))
     (format "~a/~a: missing rationale" layer name)]
    [(and revisit-field permanent-field) (format "~a/~a: has both lifecycle fields" layer name)]
    [revisit-field
     (cond
       [justification-field (format "~a/~a: dated exception has waiver justification" layer name)]
       [(not (and (string? (cdr revisit-field))
                  (regexp-match? #px"^[0-9]{4}-[0-9]{2}-[0-9]{2}$" (cdr revisit-field))))
        (format "~a/~a: malformed revisit-by" layer name)]
       [else #f])]
    [permanent-field
     (cond
       [(not (eq? (cdr permanent-field) #t)) (format "~a/~a: permanent-waiver must be #t" layer name)]
       [(not (and justification-field
                  (string? (cdr justification-field))
                  (non-empty-string? (cdr justification-field))))
        (format "~a/~a: permanent waiver lacks justification" layer name)]
       [else #f])]
    [else (format "~a/~a: missing lifecycle metadata" layer name)]))

(define boundary-tests
  (test-suite "architecture-boundaries"

    (test-case "Browser modules must not import from runtime/, tui/, extensions/"
      ;; ARC-F03 (#10067): the dependency policy declares browser as a
      ;; zero-exception layer (forbidden-from runtime tui extensions). This
      ;; gate makes that policy enforceable — browser/settings.rkt importing
      ;; runtime/settings.rkt is exactly the coupling it forbids.
      (define browser-files (rkt-files-in-recursive "browser"))
      (check-true (pair? browser-files) "sanity: browser layer is scanned")
      (define violations
        (for/list ([f (in-list browser-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs
                             '("../runtime/" "../../runtime/"
                                             "../../../runtime/"
                                             "../tui/"
                                             "../../tui/"
                                             "../extensions/"
                                             "../../extensions/"))
              (format
               "~a: imports from forbidden layer (policy: browser forbidden-from (runtime tui extensions))"
               (find-relative-path q-dir f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Browser modules importing from forbidden layers: ~a" actual-violations)))

    (test-case "Only known exceptions in runtime/ import from tools/ or extensions/"
      ;; Use recursive scan to include subdirectory modules (runtime/iteration/*, etc.)
      (define runtime-files (rkt-files-in-recursive "runtime"))
      (define runtime-exc (policy-ref 'known-exceptions 'runtime))
      ;; Runtime legitimately consumes lower-level LLM provider contracts. Its
      ;; upward boundaries are tools and extensions, matching this gate.
      (check-equal? (policy-ref 'layers 'runtime 'forbidden-from) '(tools extensions))
      ;; Policy names are canonical paths relative to runtime/. A top-level name
      ;; therefore cannot accidentally waive a nested module with the same basename.
      (define known-exceptions
        (for/set ([entry (in-list runtime-exc)])
          (define name (car entry))
          (if (symbol? name)
              (symbol->string name)
              name)))
      (define (known-exception? f)
        (define rel (path->string (find-relative-path (build-path q-dir "runtime") f)))
        (set-member? known-exceptions rel))
      (define violations
        (for/list ([f (in-list runtime-files)]
                   #:when (not (known-exception? f)))
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("../tools/" "../../tools/" "../extensions/" "../../extensions/"))
              (format "~a: upward imports detected" (find-relative-path q-dir f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Unexpected upward imports in runtime/: ~a" actual-violations)))

    (test-case "TUI modules must not import from llm/, tools/"
      (define tui-files (rkt-files-in-recursive "tui"))
      (define violations
        (for/list ([f (in-list tui-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("../llm/" "../../llm/" "../tools/" "../../tools/"))
              (format "~a: imports from forbidden layer" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "TUI modules importing from forbidden layers: ~a" actual-violations)))

    (test-case "Retired stale exceptions have clean direct or dynamic dependencies"
      (define retired
        '((runtime "agent-session.rkt" ("../tools/" "../extensions/"))
          (runtime "session/session-lifecycle.rkt" ("../../tools/" "../../extensions/"))
          (runtime "session/session-lifecycle-transitions.rkt" ("../../tools/" "../../extensions/"))
          (runtime "runtime-helpers.rkt" ("../tools/" "../extensions/"))
          (runtime "tool-coordinator.rkt" ("../tools/" "../extensions/"))
          (runtime "turn-orchestrator.rkt" ("../tools/" "../extensions/"))
          (runtime "session/session-config.rkt" ("../../tools/" "../../extensions/"))
          (runtime "goal/goal-checks.rkt" ("../../tools/" "../../extensions/"))
          (runtime "package.rkt" ("../tools/" "../extensions/"))
          (runtime "extension-catalog.rkt" ("../tools/" "../extensions/"))
          (runtime "session/session-switch.rkt" ("../../tools/" "../../extensions/"))
          (agent "iteration/loop-state.rkt" ("../../llm/"))))
      (for ([item (in-list retired)])
        (define layer (car item))
        (define rel (cadr item))
        (define forbidden (caddr item))
        (define exception-names (map car (policy-ref 'known-exceptions layer)))
        (check-false (member (string->symbol rel) exception-names)
                     (format "~a/~a remains in known-exceptions" layer rel))
        (define module-path (build-path q-dir (symbol->string layer) rel))
        (check-false (imports-from? (extract-requires module-path) forbidden)
                     (format "~a/~a still imports a forbidden layer" layer rel)))
      ;; session-switch previously hid its extension dependency behind
      ;; dynamic-require. Keep the retired exception honest beyond static
      ;; require extraction so lazy loading cannot silently restore it.
      (define session-switch-source
        (file->string (build-path q-dir "runtime" "session" "session-switch.rkt")))
      (check-false (regexp-match? #px"\\b(?:dynamic-require|lazy-require)\\b" session-switch-source)
                   "runtime/session/session-switch.rkt must use adapter-provided defaults"))

    (test-case "All boundary exceptions have valid lifecycle metadata"
      (define layers-with-exceptions (map car (policy-ref 'known-exceptions)))
      (define metadata-errors
        (for*/list ([layer (in-list layers-with-exceptions)]
                    [entry (in-list (policy-ref 'known-exceptions layer))])
          (exception-metadata-error layer entry)))
      (check-equal? (filter identity metadata-errors)
                    '()
                    (format "Invalid boundary exception metadata: ~a"
                            (filter identity metadata-errors)))
      (define valid-base '((rationale . "reason") (owner . "owner")))
      (define fixtures
        (list (cons (append valid-base '((revisit-by . "2027-01-01"))) #f)
              (cons (append valid-base
                            '((permanent-waiver . #t) (waiver-justification . "intentional")))
                    #f)
              (cons valid-base #t)
              (cons (append valid-base
                            '((revisit-by . "2027-01-01") (permanent-waiver . #t)
                                                          (waiver-justification . "ambiguous")))
                    #t)
              (cons (append valid-base '((permanent-waiver . #f))) #t)
              (cons (append valid-base
                            '((permanent-waiver . permanent) (waiver-justification . "wrong type")))
                    #t)
              (cons (append valid-base '((permanent-waiver . #t) (waiver-justification . ""))) #t)
              (cons (append valid-base '((revisit-by . "January 1"))) #t)
              (cons (append valid-base '((revisit-by . 20270101))) #t)
              (cons (append valid-base
                            '((revisit-by . "2027-01-01") (waiver-justification . "not a waiver")))
                    #t)))
      (for ([fixture (in-list fixtures)])
        (define error (exception-metadata-error 'fixture (cons 'sample.rkt (car fixture))))
        (check-equal? (and error #t) (cdr fixture)))
      (define layer-adapter-fields
        (cdr (assoc 'layer-adapters.rkt (policy-ref 'known-exceptions 'runtime))))
      (check-equal? (cdr (assoc 'permanent-waiver layer-adapter-fields)) #t)
      (check-false (assoc 'revisit-by layer-adapter-fields)))

    (test-case "No boundary exception has expired revisit-by date"
      ;; W25 blocking gate: expired revisit-by dates must be addressed.
      ;; Uses simple YYYY-MM-DD string comparison (ISO format sorts lexicographically).
      (define layers-with-exceptions (map car (policy-ref 'known-exceptions)))
      (define today-str
        (parameterize ([date-display-format 'iso-8601])
          (date->string (seconds->date (current-seconds)))))
      (define expired
        (for*/list ([layer (in-list layers-with-exceptions)]
                    [entry (in-list (policy-ref 'known-exceptions layer))])
          (define name (car entry))
          (define fields (cdr entry))
          (define revisit (and (pair? fields) (assoc 'revisit-by fields)))
          (if revisit
              (let ([date-str (cdr revisit)])
                (if (string<? date-str today-str)
                    (format "~a/~a: revisit-by ~a has expired" layer name date-str)
                    #f))
              #f)))
      (define actual-expired (filter identity expired))
      (check-equal? actual-expired
                    '()
                    (format "Expired boundary exceptions need reassessment: ~a" actual-expired)))

    (test-case "Recursive boundary scan includes subdirectory modules"
      ;; Prove that rkt-files-in-recursive catches files in nested directories
      ;; that rkt-files-in would miss. This is the core fix from W0.
      (define flat-files (rkt-files-in "runtime"))
      (define recursive-files (rkt-files-in-recursive "runtime"))
      ;; Recursive must be a strict superset
      (check-true (> (length recursive-files) (length flat-files))
                  (format "Recursive scan (~a files) must find more than flat scan (~a files)"
                          (length recursive-files)
                          (length flat-files)))
      ;; Specifically, runtime/iteration/ subdirectory files must be included
      (define iteration-files
        (filter (λ (f) (string-contains? (path->string f) "iteration/")) recursive-files))
      (check-true (>= (length iteration-files) 5)
                  (format "runtime/iteration/ should have 5+ files, found ~a"
                          (length iteration-files)))
      ;; W3 (milestone #922): the compat shim runtime/iteration/decision.rkt was
      ;; removed (self-declared TODO; types live in util/iteration/decision.rkt,
      ;; functions in agent/iteration/decision.rkt). Guard against reintroduction.
      (define decision-file
        (findf (λ (f) (string-suffix? (path->string f) "runtime/iteration/decision.rkt"))
               recursive-files))
      (check-false decision-file "compat shim runtime/iteration/decision.rkt must stay removed"))

    (test-case "v0.99.85: Agent iteration must not import runtime turn-orchestrator"
      ;; After dependency injection refactoring, agent/iteration/ modules
      ;; must not import from runtime/turn-orchestrator.rkt
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("turn-orchestrator"))
              (format "~a: imports turn-orchestrator" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing turn-orchestrator: ~a" actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime step-executor"
      ;; After interpret-step-fn injection, agent/iteration/ modules
      ;; must not import from runtime/iteration/step-executor.rkt
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("step-executor"))
              (format "~a: imports step-executor" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing step-executor: ~a" actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime session-store"
      ;; After moving empty-response retry to step-executor, agent/iteration/
      ;; modules must not import from runtime/session/session-store.rkt
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("session-store"))
              (format "~a: imports session-store" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing session-store: ~a" actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime runtime-helpers"
      ;; After fixing event/hook import paths, agent/iteration/ modules
      ;; must not import from runtime/runtime-helpers.rkt
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("runtime-helpers"))
              (format "~a: imports runtime-helpers" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing runtime-helpers: ~a" actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime tool-coordinator"
      ;; After moving extract-tool-calls-from-messages to util/tool/tool-extract.rkt,
      ;; agent/iteration/ modules must not import from runtime/tool-coordinator.rkt
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs '("tool-coordinator"))
              (format "~a: imports tool-coordinator" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing tool-coordinator: ~a" actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime iteration modules"
      ;; After protocol extraction, agent/iteration/ must not import
      ;; from any runtime/iteration/ implementation modules
      ;; (step-executor, effect-executor, retry-policy)
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define runtime-iter-names '("step-executor" "effect-executor" "retry-policy"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (if (imports-from? reqs runtime-iter-names)
              (format "~a: imports runtime/iteration impl" (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing runtime implementation: ~a"
                            actual-violations)))

    (test-case "v0.99.86: Agent iteration must not import runtime/iteration/ protocol shims"
      ;; After protocol extraction, agent/iteration/ must import protocol
      ;; types from util/iteration/, not from the runtime re-export shims.
      ;; We check that no require path contains both "runtime/iteration/"
      ;; and one of the protocol module names.
      (define iteration-files (rkt-files-in-recursive "agent/iteration"))
      (define shim-names '("decision" "directive" "fsm-types" "internal"))
      (define violations
        (for/list ([f (in-list iteration-files)])
          (define reqs (extract-requires f))
          (define all-paths (append* (map require-spec->paths reqs)))
          (define has-runtime-shim
            (for/or ([path all-paths])
              (and (string-contains? path "runtime/iteration/")
                   (for/or ([name shim-names])
                     (string-contains? path name)))))
          (if has-runtime-shim
              (format "~a: imports from runtime/iteration/ shim instead of util/iteration/"
                      (file-name-from-path f))
              #f)))
      (define actual-violations (filter identity violations))
      (check-equal? actual-violations
                    '()
                    (format "Agent iteration importing from runtime shims: ~a" actual-violations)))

    (test-case "v0.99.86: Shared iteration protocol lives in util/iteration/"
      ;; Verify that util/iteration/ contains the expected protocol files
      (define util-iter-dir (build-path q-dir "util" "iteration"))
      (for ([expected '("directive.rkt" "fsm-types.rkt" "decision.rkt" "internal.rkt")])
        (define path (build-path util-iter-dir expected))
        (check-true (file-exists? path)
                    (format "util/iteration/~a must exist after protocol extraction" expected))))))

(run-tests boundary-tests)

#lang racket/base

;; scripts/cl5/contract-escalation.rkt — ISOLATED prototype of contract-aware
;; escalation for shared behavioural contracts (issue #9997).
;;
;; Design-stage tooling. NOT wired into `./qt`, CI, admission or scheduling, and
;; it executes no tests. It answers: when a *shared contract* module changes, is
;; there a declared consumer/boundary verification set, and is that declaration
;; still true of the dependency graph?
;;
;; Why a contract layer at all: file-level ownership (the `@covers` manifest) is
;; per-test, so it cannot express "this vocabulary is consumed by these
;; consumers, whose behaviour must be re-verified". The coverage-gap audit shows
;; the consequence: 17 high-fan-in modules have an audited detector yet no
;; consumer escalation, and a vocabulary change (D5) selected none of its
;; consumers' detectors.
;;
;; Model: a declared contract is DATA.
;;   module     the shared contract module (repo-relative)
;;   kind       vocabulary | policy | protocol | shared-state
;;   consumers  modules whose behaviour depends on the contract
;;   tests      tests that must run for a contract change (owner/boundary tests)
;;
;; Fail-closed rules (each is a named escalation, never a silent narrowing):
;;   unmapped-contract      a changed module is high fan-in but has no declaration
;;   partial-consumers      the declaration omits graph-known dependents of the module
;;   stale-consumer         a declared consumer does not actually require the module
;;   unknown-test           any test in the computed required set does not exist
;;   no-coverage            a declaration exists but yields no runnable test
;;   attribution-unavailable the coverage manifest is missing or corrupt, so the
;;                          declared-detector half of the set cannot be trusted
;;
;; `contract-decision` returns the required verification set; it does not run
;; it. A future lane may consume that set; this module makes no such change.

(require racket/file
         racket/list
         racket/path
         racket/set
         racket/string
         "selection-guard.rkt")

(provide contract-selection
         contract-selection/fail-closed
         check-selection-instruction
         default-fan-in-threshold
         repo-inputs
         evaluate-contract-changes
         validate-contract
         contract-decision
         contract-decision->jsexpr
         default-registry)

;; A module with at least this many direct dependents is a shared contract in
;; the sense this prototype uses. Chosen from the audit's fan-in distribution;
;; the threshold is a design parameter, not a policy.
(define default-fan-in-threshold 3)

(define (escalation code module detail tests)
  (hasheq 'code code 'module module 'detail detail 'tests tests))

;; validate-contract : hash (hash module -> (listof module)) (hash module -> boolean)
;;   -> (listof escalation)
;; `requires` is the forward graph; `known-tests` maps a test path to existence.
(define (validate-contract entry requires known-tests)
  (define module (hash-ref entry 'module))
  (define consumers (hash-ref entry 'consumers '()))
  (define tests (hash-ref entry 'tests '()))
  (append
   (for/list ([consumer (in-list consumers)]
              #:unless (member module (transitive-requires requires consumer)))
     (escalation 'stale-consumer
                 module
                 (format "declared consumer ~a does not require the contract module" consumer)
                 (list consumer)))
   (for/list ([test (in-list tests)]
              #:unless (hash-ref known-tests test #f))
     (escalation 'unknown-test module (format "declared test ~a does not exist" test) (list test)))))

;; Forward requires closure, excluding the module itself.
(define (transitive-requires requires module)
  (let loop ([frontier (hash-ref requires module '())]
             [seen '()])
    (cond
      [(null? frontier) seen]
      [else
       (define f (car frontier))
       (if (or (equal? f module) (member f seen))
           (loop (cdr frontier) seen)
           (loop (append (cdr frontier) (hash-ref requires f '())) (cons f seen)))])))

;; contract-decision : (listof string) changed
;;                     (listof hash) registry
;;                     (hash module -> (listof test)) declared
;;                     (hash module -> (listof module)) dependents
;;                     (hash module -> (listof module)) requires
;;                     (hash module -> boolean) known-tests
;;   -> hash 'required 'escalations 'contracts
(define (contract-decision changed
                           registry
                           declared
                           dependents
                           requires
                           known-tests
                           #:fan-in-threshold [fan-in-threshold default-fan-in-threshold]
                           #:manifest-status [manifest-status 'loaded]
                           #:graph-failures [graph-failures '()])
  (define by-module
    (for/hash ([entry (in-list registry)])
      (values (hash-ref entry 'module) entry)))
  ;; A duplicated registry module silently keeps only one declaration, which can
  ;; shrink the required set. Treat it as a metadata defect.
  (define duplicate-contracts
    (let loop ([entries registry]
               [seen (hash)]
               [acc '()])
      (cond
        [(null? entries) (reverse acc)]
        [else
         (define m (hash-ref (car entries) 'module))
         (loop (cdr entries)
               (hash-set seen m #t)
               (if (hash-ref seen m #f)
                   (cons m acc)
                   acc))])))

  (define (declared-of m)
    (hash-ref declared m '()))
  (define (fan-in m)
    (length (hash-ref dependents m '())))

  (define matched
    (for/list ([m (in-list changed)]
               #:when (hash-has-key? by-module m))
      (hash-ref by-module m)))
  (define unmatched-high-fan-in
    (for/list ([m (in-list changed)]
               #:when (and (not (hash-has-key? by-module m)) (>= (fan-in m) fan-in-threshold)))
      m))

  (define validation
    (append* (for/list ([entry (in-list matched)])
               (validate-contract entry requires known-tests))))

  ;; Required verification set: the contract's own tests, plus the declared
  ;; detectors of its consumers (a consumer change needs its own detector).
  (define required
    (sort
     (remove-duplicates
      (append* (for/list ([entry (in-list matched)])
                 (append (hash-ref entry 'tests '())
                         (append* (for/list ([consumer (in-list (hash-ref entry 'consumers '()))])
                                    (declared-of consumer)))))))
     string<?))

  ;; A declaration that omits graph-known dependents cannot be "covered": the
  ;; omitted consumers are exactly the untested surface (review #7101425294).
  (define partial
    (append* (for/list ([entry (in-list matched)])
               (define module (hash-ref entry 'module))
               (define declared-consumers (hash-ref entry 'consumers '()))
               (define omitted
                 (for/list ([d (in-list (hash-ref dependents module '()))]
                            #:unless (member d declared-consumers))
                   d))
               (if (null? omitted)
                   '()
                   (list (escalation 'partial-consumers
                                     module
                                     (format "declaration omits ~a graph-known dependent(s)"
                                             (length omitted))
                                     (sort omitted string<?)))))))

  ;; A consumer with no declared detector contributes nothing to the required
  ;; set; calling that contract covered would hide the gap.
  (define consumer-without-detector
    (append* (for/list ([entry (in-list matched)])
               (for/list ([consumer (in-list (hash-ref entry 'consumers '()))]
                          #:unless (pair? (declared-of consumer)))
                 (escalation 'no-consumer-detector
                             (hash-ref entry 'module)
                             (format "declared consumer ~a has no @covers detector" consumer)
                             (list consumer))))))

  ;; An unparseable contract or consumer makes the dependency evidence unknown.
  (define graph-bad
    (append* (for/list ([entry (in-list matched)])
               (define module (hash-ref entry 'module))
               (define consumers (hash-ref entry 'consumers '()))
               (for/list ([m (in-list (cons module consumers))]
                          #:when (member m graph-failures))
                 (escalation 'graph-unavailable
                             module
                             (format "dependency graph could not parse ~a" m)
                             (list m))))))

  ;; The reverse-dependency map IS the completeness evidence. A module that
  ;; fails to parse contributes no reverse edges, so a would-be dependent can
  ;; vanish from `dependents` and `partial-consumers` would see nothing missing.
  ;; While the graph is incomplete, no matched contract may claim coverage.
  (define graph-incomplete
    (if (and (pair? matched) (pair? graph-failures))
        (list
         (escalation
          'graph-unavailable
          #f
          (format
           "dependency graph incomplete (~a module(s) failed to parse); every consumer set is unverifiable"
           (length graph-failures))
          (sort (map (lambda (f)
                       (if (string? f)
                           f
                           (format "~a" f)))
                     graph-failures)
                string<?)))
        '()))

  ;; Attribution metadata must be valid before any complete-coverage claim.
  (define attribution-bad
    (if (eq? manifest-status 'loaded)
        '()
        (list (escalation 'attribution-unavailable
                          #f
                          (format "coverage manifest status is ~a" manifest-status)
                          '()))))

  (define unmapped
    (for/list ([m (in-list unmatched-high-fan-in)])
      (escalation 'unmapped-contract
                  m
                  (format "shared contract module with ~a dependents has no declared consumer set"
                          (fan-in m))
                  '())))
  (define empty-coverage
    (for/list ([entry (in-list matched)]
               #:when (and (null? (hash-ref entry 'tests '()))
                           (null? (append* (for/list ([c (in-list (hash-ref entry 'consumers '()))])
                                             (declared-of c))))))
      (escalation 'no-coverage
                  (hash-ref entry 'module)
                  "declaration yields no runnable test (no contract tests, no consumer detectors)"
                  '())))

  ;; EVERY test in the computed required set must exist, including the ones
  ;; inherited from consumers.
  (define unknown-required
    (for/list ([test (in-list required)]
               #:unless (hash-ref known-tests test #f))
      (escalation 'unknown-test test "required test does not exist" (list test))))
  (define empty-required
    (if (and (pair? changed) (null? required))
        (list (escalation 'no-required-tests
                          #f
                          "no contract declares a test for this change; coverage is unknown"
                          '()))
        '()))
  (define registry-bad
    (append (for/list ([m (in-list (remove-duplicates duplicate-contracts))])
              (escalation 'duplicate-contract m "contract declared more than once" '()))
            (for/list ([entry (in-list registry)]
                       #:unless (member (hash-ref entry 'kind 'unset)
                                        '(vocabulary protocol policy shared-state)))
              (escalation 'invalid-contract
                          (hash-ref entry 'module)
                          (format "unknown contract kind ~a" (hash-ref entry 'kind 'unset))
                          '()))))

  (define escalations
    (append attribution-bad
            registry-bad
            graph-bad
            graph-incomplete
            unmapped
            partial
            consumer-without-detector
            validation
            empty-coverage
            unknown-required
            empty-required))
  (hasheq 'required
          required
          'matched
          (sort (map (lambda (e) (hash-ref e 'module)) matched) string<?)
          'unmatched-high-fan-in
          (sort unmatched-high-fan-in string<?)
          'escalations
          escalations
          'verdict
          (if (pair? escalations) 'escalate 'covered)))

;; ---- decision -> selection instruction (pure, evaluation only) -----------------
;;
;; The bridge must guarantee T_required ⊆ T_selected by CONSTRUCTION, not by the
;; naming of the two sets. Two properties are enforced here and tested:
;;
;;  1. inclusion: the emitted test list is always the union of the computed
;;     required set and the comprehensive set, so a caller cannot hand in a
;;     comprehensive set that happens to omit a required test.
;;  2. fail-closed: an unknown verdict, missing data or an exception yields
;;     'run-all (the runner must execute every discovered test) -- never an empty
;;     or reduced instruction.
;;
;; 'run-comprehensive means: run the comprehensive set (union already applied).
;; 'run-required means: run exactly the computed required set.
;; 'run-all means: run every discovered test; the list could not be enumerated.

(define (check-selection-instruction instruction)
  (define kind (hash-ref instruction 'instruction 'unset))
  (define tests (hash-ref instruction 'tests 'unset))
  (define required (hash-ref instruction 'required 'unset))
  (append
   (cond
     [(memq kind '(run-required run-comprehensive run-all)) '()]
     [else (list (format "unknown instruction ~a" kind))])
   (cond
     [(eq? tests 'unresolved)
      (if (eq? kind 'run-all)
          '()
          (list "unresolved tests outside run-all"))]
     [(not (list? tests)) (list "tests is not a list")]
     [(and (eq? kind 'run-required) (null? tests)) (list "run-required with an empty test set")]
     [(and (eq? kind 'run-required)
           (not (equal? (sort (remove-duplicates tests) string<?) (sort required string<?))))
      (list "run-required does not match the computed required set")]
     [(and (eq? kind 'run-comprehensive) (not (subset? required tests)))
      (list "run-comprehensive omits a required test")]
     [else '()])))

(define (contract-selection d #:comprehensive [comprehensive 'unresolved])
  (define verdict (hash-ref d 'verdict 'unexpected))
  (define required (hash-ref d 'required 'unresolved))
  (define required-ok? (list? required))
  (define comprehensive-ok? (list? comprehensive))
  (define escalated? (or (not (eq? verdict 'covered)) (not required-ok?) (not comprehensive-ok?)))
  (define selected
    (cond
      [(not required-ok?) 'unresolved]
      [escalated?
       (if comprehensive-ok?
           (sort (remove-duplicates (append required comprehensive)) string<?)
           'unresolved)]
      [else required]))
  (define instruction
    (hasheq 'instruction
            (cond
              [escalated? (if (eq? selected 'unresolved) 'run-all 'run-comprehensive)]
              [else 'run-required])
            'tests
            (if escalated?
                selected
                (if (null? required) 'unresolved required))
            'required
            required
            'escalations
            (hash-ref d 'escalations '())))
  ;; Last line of defence: an instruction that cannot be defended becomes run-all.
  (if (and (pair? (check-selection-instruction instruction))
           (not (eq? (hash-ref instruction 'instruction) 'run-all)))
      (hasheq 'instruction
              'run-all
              'tests
              'unresolved
              'required
              required
              'escalations
              (hash-ref d 'escalations '()))
      instruction))

(define (contract-selection/fail-closed thunk)
  (with-handlers
      ([exn:fail?
        (lambda (e)
          (hasheq
           'instruction
           'run-all
           'tests
           'unresolved
           'required
           'unresolved
           'escalations
           (list (hasheq 'code 'selection-failed 'module #f 'detail (exn-message e) 'tests '()))))])
    (thunk)))

;; ---- a small, explicit seed registry (design example, not production data) ---------

;; Three entries, each justified by the audit + corpus:
;;  * wave-status.rkt — the D5 vocabulary contract. Consumers are its direct
;;    dependents from the impact graph; tests are the corpus-documented owner
;;    test (tests/test-go-orchestrator-wave-status.rkt does not exist and is
;;    deliberately not listed; validate-contract would flag it).
;;  * util/error/errors.rkt — the highest fan-in module in the audit (44).
;;  * delivery-outcome.rkt — CL5 Contract Repair A: the pure delivery outcome
;;    value/stop boundary. Its direct dependent is delivery-coordinator.rkt;
;;    go-orchestrator.rkt and delivery-finalize.rkt consume the re-provided
;;    accessors and carry declared detectors, so they are named explicitly.
(define default-registry
  (list (hasheq 'module
                "extensions/gsd/wave-status.rkt"
                'kind
                'vocabulary
                'consumers
                ;; Every direct dependent the impact graph reports for the
                ;; module; omitting one would (correctly) raise
                ;; partial-consumers.
                (list "extensions/gsd/archive.rkt"
                      "extensions/gsd/campaign-state.rkt"
                      "extensions/gsd/command-handlers.rkt"
                      "extensions/gsd/go-orchestrator.rkt"
                      "extensions/gsd/planning-artifact-validation.rkt"
                      "extensions/gsd/projection-kernel.rkt"
                      "extensions/gsd/wave-completion.rkt"
                      "extensions/gsd/wave-docs.rkt")
                'tests
                (list "tests/test-gsd-wave-status.rkt"))
        (hasheq 'module
                "util/error/errors.rkt"
                'kind
                'shared-state
                'consumers
                (list "agent/loop.rkt" "runtime/agent-session.rkt")
                'tests
                (list "tests/test-browser-errors.rkt"))
        (hasheq 'module
                "extensions/gsd/delivery-outcome.rkt"
                'kind
                'protocol
                'consumers
                (list "extensions/gsd/delivery-coordinator.rkt"
                      "extensions/gsd/go-orchestrator.rkt"
                      "extensions/gsd/delivery-finalize.rkt")
                'tests
                (list "tests/test-gsd-delivery-stop-decision.rkt"))
        (hasheq 'module
                "extensions/gsd/delivery-retry-decision.rkt"
                'kind
                'protocol
                'consumers
                (list "extensions/gsd/review-checkpoint.rkt"
                      "extensions/gsd/review-rejection.rkt"
                      "extensions/gsd/delivery-journal.rkt")
                'tests
                (list "tests/test-gsd-delivery-retry-decision.rkt"))))

;; ---- repository adapter (read-only; no execution) ------------------------------------

;; Every test file the repository actually ships (evaluation-only helper): the
;; comprehensive set the bridge unions against.
(define (all-discovered-tests root)
  (define dir (build-path root "tests"))
  (sort (for/list ([name (in-list (directory-list dir))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string name)))
          (path->string (build-path "tests" name)))
        string<?))

(define (repo-inputs root)
  (define projection (audit-projection root))
  ;; known-tests must cover the declared detectors (values of module -> tests)
  ;; AND the registry's own declared tests, otherwise every registry test would
  ;; look unknown.
  (define declared (hash-ref projection 'declared))
  (define tests
    (remove-duplicates (append (append* (for/list ([ts (in-hash-values declared)])
                                          ts))
                               (append* (for/list ([entry (in-list default-registry)])
                                          (hash-ref entry 'tests '()))))))
  (define known-tests
    (for/hash ([test (in-list tests)])
      (values test (file-exists? (build-path root test)))))
  (hash 'declared
        (hash-ref projection 'declared)
        'dependents
        (hash-ref projection 'dependents)
        'requires
        (hash-ref projection 'requires)
        'manifest-status
        (hash-ref projection 'manifest-status)
        'graph-failures
        (hash-ref projection 'graph-parse-failures)
        'all-tests
        (all-discovered-tests root)
        'known-tests
        known-tests))

;; Evaluate contract-aware escalation for a real changed-file set on this tree.
(define (evaluate-contract-changes root changed)
  (define inputs (repo-inputs root))
  (contract-decision changed
                     default-registry
                     (hash-ref inputs 'declared)
                     (hash-ref inputs 'dependents)
                     (hash-ref inputs 'requires)
                     (hash-ref inputs 'known-tests)
                     #:manifest-status (hash-ref inputs 'manifest-status)
                     #:graph-failures (hash-ref inputs 'graph-failures)))

(define (contract-decision->jsexpr result)
  (hash 'verdict
        (symbol->string (hash-ref result 'verdict))
        'required
        (hash-ref result 'required)
        'matched
        (hash-ref result 'matched)
        'unmatched-high-fan-in
        (hash-ref result 'unmatched-high-fan-in)
        'escalations
        (for/list ([e (in-list (hash-ref result 'escalations))])
          (hash 'code
                (symbol->string (hash-ref e 'code))
                'module
                (hash-ref e 'module)
                'detail
                (hash-ref e 'detail)
                'tests
                (hash-ref e 'tests)))))

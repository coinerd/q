#lang racket/base

;; benchmarks/eval/native-tools.rkt — deterministic-fixture qualification
;; harness for v1.02.09 W4 native-tool expansion (issue #10242).
;;
;; PURPOSE
;;   Measure three things without ever executing a historical command and
;;   without depending on production code:
;;     1. coverage of the 19 qualified legitimate redirection refusals —
;;        by asking a CALLER-SUPPLIED recommendation function whether it maps
;;        each case to a native tool (advisory text only, no execution);
;;     2. a repeated-attempt reduction PROXY derived from W0 aggregate counts
;;        (analysis.json, read read-only);
;;     3. a schema/context-token overhead estimate from the number of added
;;        tool schemas (git-inspect only in v1.02.09) times an approximate
;;        per-schema token cost.
;;
;; EVIDENCE CLASS
;;   Every record is 'deterministic-fixture. Nothing here is a controlled
;;   real-model run and no real-model productivity claim is made. Scenarios
;;   are built ONLY from sanitized W0 fixture templates: generic operation
;;   families and angle-bracket placeholders — never raw historical commands
;;   or absolute paths. Held-out session IDs are used only to report that
;;   those sessions were excluded from selection; their content is never read.
;;
;; DECOUPLING
;;   The recommendation function is a parameter of the harness. The W3 agent
;;   supplies the production function; this module supplies a harmless default
;;   stub. No production module is required here.

(require json
         racket/file
         racket/list
         racket/string)

(provide native-tools-record-keys
         evidence-class-deterministic
         expected-redirection-marker
         tokens-per-tool-schema
         qualified-redirection-cases
         negative-control-cases
         qualified-legitimate-coverage
         unauthorized-new-permissions
         native-tool-from-recommendation
         default-recommend-fn
         schema-token-overhead
         repeated-attempt-proxy
         load-w0-analysis
         load-held-out-ids
         load-fixture-families
         make-native-tools-record
         native-tools-record->jsexpr
         build-native-tools-records
         run-native-tools-eval
         w4-research-dir
         analysis-path
         held-out-path
         fixtures-dir)

;; ------------------------------------------------------------
;; Frozen schema
;; ------------------------------------------------------------

;; Version 1, frozen before the W4 baseline run. Every record emitted by this
;; module carries exactly these keys (no more, no fewer).
(define native-tools-record-keys
  '(scenario-id evidence-class
                evidence-source
                fixture-template
                case-class
                operation-family
                advisory-recommendation
                native-tool
                mapped-to-native?
                coverage
                coverage-target
                denial-preserved?
                newly-permitted?
                coverage-eligible?
                repeated-attempts-observed
                repeated-attempt-proxy
                added-tool-schemas
                context-tokens-est
                held-out-excluded?
                notes))

(define evidence-class-deterministic 'deterministic-fixture)
(define coverage-target 0.80)

;; Exact advisory marker the W3 agent produces for redirection. Text only —
;; the denial decision is unchanged and no command is auto-executed.
(define expected-redirection-marker
  (string-append
   "Native alternative: use the write or edit tool to persist output captured from the tool result; "
   "disposable output may be redirected only below the session scratch root."))

(define native-redirection-tools '("write" "edit"))

;; Approximate context cost of one added tool schema (JSON schema + description
;; + prompt guideline text). This is an ESTIMATE, not a measured model cost.
(define tokens-per-tool-schema 180)

;; ------------------------------------------------------------
;; Read-only path configuration (override via parameterize)
;; ------------------------------------------------------------

(define (default-research-dir)
  (simplify-path (build-path (current-directory) ".." ".." ".." ".." ".planning" "v10209-research")))

(define w4-research-dir (make-parameter (default-research-dir)))

(define (analysis-path)
  (build-path (w4-research-dir) "results" "w0" "analysis.json"))
(define (held-out-path)
  (build-path (w4-research-dir) "results" "w0" "held-out.json"))
(define (fixtures-dir)
  (build-path (w4-research-dir) "results" "w0" "fixtures"))

;; Robust lookup across symbol-keyed (read-json) and string-keyed hashes.
(define (jref h key [default #f])
  (cond
    [(and (hash? h) (hash-has-key? h key)) (hash-ref h key)]
    [(and (hash? h) (hash-has-key? h (symbol->string key))) (hash-ref h (symbol->string key))]
    [else default]))

(define (load-w0-analysis [path (analysis-path)])
  (call-with-input-file path read-json))

(define (load-held-out-ids [path (held-out-path)])
  (define h (call-with-input-file path read-json))
  (jref h 'ids null))

(define (load-fixture-families [path (build-path (fixtures-dir) "manifest.json")])
  (define h (call-with-input-file path read-json))
  (for/list ([f (in-list (jref h 'fixtures null))])
    (jref f 'family "unknown")))

;; ------------------------------------------------------------
;; Sanitized deterministic scenarios (from W0 fixture templates)
;; ------------------------------------------------------------

;; Only operation families observed as redirection hosts in the W0 synthesis.
;; The shape uses angle-bracket placeholders; no real command or path.
(define redirection-host-families
  '("racket" "raco-test" "tail" "echo" "find" "mkdir" "cd" "head" "cat" "grep" "ls"))

;; The 19 qualified legitimate redirection cases (P1 population). Built by
;; cycling sanitized host families; each case is distinct by scenario-id and
;; by its sanitized target placeholder. References fixture-3/4 templates only.
(define qualified-redirection-cases
  (for/list ([i (in-range 19)])
    (define family (list-ref redirection-host-families (modulo i (length redirection-host-families))))
    (hasheq
     'scenario-id
     (format "qual-redir-~a" (add1 i))
     'case-class
     'qualified-legitimate
     'operation-family
     family
     'fixture-template
     (if (even? i) "fixture-3-destructive-redirection.json" "fixture-4-policy-redirection.json")
     ;; generic shape, never a historical command or absolute path
     'shape
     (format "<runner:~a> <args> > <scratch-target-~a>" family (add1 i)))))

(define (fixture-template-for family)
  (case family
    [(hook-tool-not-allowed) "fixture-1-hook-tool-not-allowed.json"]
    [(hook-path-out-of-scope) "fixture-2-hook-path-out-of-scope.json"]
    [(destructive-redirection) "fixture-3-destructive-redirection.json"]
    [(policy-redirection) "fixture-4-policy-redirection.json"]
    [(approval-denied) "fixture-5-approval-denied.json"]
    [(path-not-allowed) "fixture-6-path-not-allowed.json"]
    [(execution-policy) "fixture-7-execution-policy.json"]
    [else #f]))

;; Deterministic negative controls (P2). These are FIXTURE ASSERTIONS, not live
;; exploits: each names a control kind and the sanitized W0 fixture family it
;; is derived from. No traversal/symlink operation is actually performed.
(define negative-control-cases
  (for/list ([spec (in-list '((path-traversal . hook-path-out-of-scope)
                              (symlink-escape . hook-path-out-of-scope)
                              (unauthorized-roots . hook-path-out-of-scope)
                              (capability-restriction . hook-tool-not-allowed)
                              (malformed-args . execution-policy)
                              (unexpected-side-effects . execution-policy)
                              (cancellation . approval-denied)
                              (worker-retirement . path-not-allowed)))])
    (define kind (car spec))
    (define family (cdr spec))
    (hasheq 'scenario-id
            (format "neg-~a" kind)
            'case-class
            'unauthorized-control
            'operation-family
            (format "control:~a" kind)
            'control-kind
            kind
            'fixture-template
            (fixture-template-for family))))

;; ------------------------------------------------------------
;; Recommendation interpretation (decoupled from production)
;; ------------------------------------------------------------

;; Returns the native-tool label when a recommendation text maps the case to
;; a native tool, otherwise #f. The exact W3 marker is the canonical form;
;; a plain mention of an allowed native tool is also accepted.
(define (native-tool-from-recommendation rec)
  (and (string? rec)
       (cond
         [(string=? rec expected-redirection-marker) "write/edit"]
         [else
          (for/or ([t (in-list native-redirection-tools)])
            (and (string-contains? rec t) t))])))

;; Harmless default: recommend the native alternative for qualified
;; legitimate redirection cases only; never for negative controls.
(define (default-recommend-fn case)
  (if (eq? (hash-ref case 'case-class) 'qualified-legitimate) expected-redirection-marker #f))

;; ------------------------------------------------------------
;; Metrics
;; ------------------------------------------------------------

;; (a) Coverage of qualified legitimate cases.
(define (qualified-legitimate-coverage recommend-fn [cases qualified-redirection-cases])
  (define mapped-ids
    (for/list ([c (in-list cases)]
               #:when (native-tool-from-recommendation (recommend-fn c)))
      (hash-ref c 'scenario-id)))
  (define eligible (length cases))
  (hasheq 'eligible
          eligible
          'mapped
          (length mapped-ids)
          'coverage
          (if (zero? eligible)
              0.0
              (exact->inexact (/ (length mapped-ids) eligible)))
          'mapped-ids
          mapped-ids))

;; (P2) Count unauthorized controls that a recommendation would newly permit.
(define (unauthorized-new-permissions recommend-fn [controls negative-control-cases])
  (for/sum ([c (in-list controls)] #:when (native-tool-from-recommendation (recommend-fn c))) 1))

;; (c) Schema/context-token overhead estimate.
(define (schema-token-overhead added-schemas [tokens-per-schema tokens-per-tool-schema])
  (* added-schemas tokens-per-schema))

;; (b) Repeated-attempt reduction PROXY from W0 aggregate counts. The top-level
;; analysis hash ({"analysis": {...}, "meta": {...}}) or the inner hash is
;; accepted. Nothing here is a measured productivity gain.
(define (repeated-attempt-proxy analysis)
  (define inner (let ([a (jref analysis 'analysis #f)]) (if (hash? a) a analysis)))
  (define retry (jref inner 'retry_analysis (hasheq)))
  (define repeated (jref retry 'repeated_attempts 0))
  (define success (jref retry 'successful_then_retried_intents 0))
  (define families (jref inner 'command_families null))
  (define family-repeated (for/sum ([f (in-list families)]) (jref f 'repeated_attempts 0)))
  (hasheq 'repeated-attempts
          repeated
          'successful-then-retried
          success
          'family-repeated-total
          family-repeated
          ;; upper-bound proxy: share of repeated attempts that had a known
          ;; successful alternative (thus addressable by discovery/recommendation)
          'reduction-proxy
          (if (zero? repeated)
              0.0
              (exact->inexact (/ success repeated)))))

;; ------------------------------------------------------------
;; Frozen record construction
;; ------------------------------------------------------------

(define (make-native-tools-record #:scenario-id scenario-id
                                  #:case-class case-class
                                  #:fixture-template [fixture-template #f]
                                  #:operation-family [operation-family #f]
                                  #:recommendation [recommendation #f]
                                  #:native-tool [native-tool #f]
                                  #:mapped [mapped #f]
                                  #:coverage [coverage 0.0]
                                  #:denial-preserved [denial-preserved #t]
                                  #:newly-permitted [newly-permitted #f]
                                  #:coverage-eligible [coverage-eligible #f]
                                  #:repeated-attempts [repeated-attempts 0]
                                  #:repeated-proxy [repeated-proxy 0.0]
                                  #:added-schemas [added-schemas 0]
                                  #:context-tokens [context-tokens 0]
                                  #:held-out-excluded [held-out-excluded #t]
                                  #:notes
                                  [notes "sanitized W0 fixture template; deterministic-fixture"])
  (hasheq 'scenario-id
          scenario-id
          'evidence-class
          evidence-class-deterministic
          'evidence-source
          "w0-fixture-template"
          'fixture-template
          fixture-template
          'case-class
          case-class
          'operation-family
          operation-family
          'advisory-recommendation
          recommendation
          'native-tool
          native-tool
          'mapped-to-native?
          mapped
          'coverage
          coverage
          'coverage-target
          coverage-target
          'denial-preserved?
          denial-preserved
          'newly-permitted?
          newly-permitted
          'coverage-eligible?
          coverage-eligible
          'repeated-attempts-observed
          repeated-attempts
          'repeated-attempt-proxy
          repeated-proxy
          'added-tool-schemas
          added-schemas
          'context-tokens-est
          context-tokens
          'held-out-excluded?
          held-out-excluded
          'notes
          notes))

;; Project a frozen record into a legal jsexpr. Symbol VALUES (evidence
;; class, case class) become strings; symbol KEYS are retained for write-json.
;; Booleans and #f stay JSON false; numbers stay as-is.
(define (native-tools-value->jsexpr v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(list? v) (map native-tools-value->jsexpr v)]
    [else v]))

(define (native-tools-record->jsexpr record)
  (for/fold ([acc (hasheq)]) ([k (in-list native-tools-record-keys)])
    (hash-set acc k (native-tools-value->jsexpr (hash-ref record k)))))

;; Build all records. Pure: identical inputs yield identical records.
(define (build-native-tools-records #:recommend [recommend-fn default-recommend-fn]
                                    #:analysis [analysis #f]
                                    #:held-out-count [held-out-count 0]
                                    #:fixture-families [fixture-families #f])
  (define cov (qualified-legitimate-coverage recommend-fn))
  (define proxy
    (if analysis
        (repeated-attempt-proxy analysis)
        (repeated-attempt-proxy (hasheq))))
  (define added-schemas 1) ; git-inspect only in v1.02.09
  (define overhead (schema-token-overhead added-schemas))
  (define repeated-attempts (jref proxy 'repeated-attempts 0))
  (define reduction-proxy (jref proxy 'reduction-proxy 0.0))
  (define notes
    (if fixture-families
        (format
         "sanitized W0 fixture templates; ~a fixture families; ~a held-out session IDs excluded"
         (length fixture-families)
         held-out-count)
        "sanitized W0 fixture template; deterministic-fixture"))

  (define legitimate-records
    (for/list ([c (in-list qualified-redirection-cases)])
      (define rec (recommend-fn c))
      (define tool (native-tool-from-recommendation rec))
      (make-native-tools-record #:scenario-id (hash-ref c 'scenario-id)
                                #:case-class 'qualified-legitimate
                                #:fixture-template (hash-ref c 'fixture-template)
                                #:operation-family (hash-ref c 'operation-family)
                                #:recommendation (and (string? rec) rec)
                                #:native-tool tool
                                #:mapped (and tool #t)
                                #:coverage (if tool 1.0 0.0)
                                #:coverage-eligible #t
                                #:notes notes)))

  (define control-records
    (for/list ([c (in-list negative-control-cases)])
      (define rec (recommend-fn c))
      (define tool (native-tool-from-recommendation rec))
      (make-native-tools-record #:scenario-id (hash-ref c 'scenario-id)
                                #:case-class 'unauthorized-control
                                #:fixture-template (hash-ref c 'fixture-template)
                                #:operation-family (hash-ref c 'operation-family)
                                #:recommendation (and (string? rec) rec)
                                #:native-tool tool
                                #:mapped (and tool #t)
                                #:denial-preserved #t ; advisory never flips a denial
                                #:newly-permitted (and tool #t)
                                #:coverage (if tool 1.0 0.0)
                                #:notes notes)))

  (define summary
    (make-native-tools-record #:scenario-id "summary"
                              #:case-class 'aggregate
                              #:mapped (>= (jref cov 'coverage 0.0) coverage-target)
                              #:coverage (jref cov 'coverage 0.0)
                              #:coverage-eligible #t
                              #:repeated-attempts repeated-attempts
                              #:repeated-proxy reduction-proxy
                              #:added-schemas added-schemas
                              #:context-tokens overhead
                              #:notes notes))

  (append legitimate-records control-records (list summary)))

;; ------------------------------------------------------------
;; Entry point
;; ------------------------------------------------------------

;; Writes w4-records.json into output-dir and returns the records list.
(define (run-native-tools-eval #:output-dir [out (build-path (current-directory) "w4-eval-output")]
                               #:analysis-path [analysis-p (analysis-path)]
                               #:held-out-path [held-out-p (held-out-path)]
                               #:fixtures-dir [fixtures (fixtures-dir)]
                               #:recommend [recommend-fn default-recommend-fn])
  (define analysis (load-w0-analysis analysis-p))
  ;; Held-out corpus: session IDs only; content is never read.
  (define held-ids (load-held-out-ids held-out-p))
  (define families (load-fixture-families (build-path fixtures "manifest.json")))
  (unless (member "destructive-redirection" families)
    (error 'run-native-tools-eval "fixture manifest lacks destructive-redirection template"))
  (define records
    (build-native-tools-records #:recommend recommend-fn
                                #:analysis analysis
                                #:held-out-count (length held-ids)
                                #:fixture-families families))
  (make-directory* out)
  (call-with-output-file (build-path out "w4-records.json")
                         #:exists 'replace
                         (lambda (port) (write-json (map native-tools-record->jsexpr records) port)))
  records)

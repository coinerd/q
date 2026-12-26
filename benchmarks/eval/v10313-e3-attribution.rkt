#lang racket/base

;; benchmarks/eval/v10313-e3-attribution.rkt — paired E3 attribution and
;; pre-registered evaluation rules. Isolated schema savings (wire bytes and
;; bytes/4 estimates) are always reported separately from observed provider
;; tokens and physical request counts.

(require racket/list
         racket/set
         "v10312-schema-bench.rkt"
         (only-in "../../tools/registry.rkt" make-tool-registry list-tools-jsexpr)
         (only-in "../../tools/registry-defaults.rkt" register-default-tools!)
         (only-in "../../tools/permission-gate.rkt"
                  make-default-permission-config
                  conclusively-unavailable-tool-names)
         (only-in "campaign-accounting.rkt" campaign-totals))

(provide V10313-TREATMENT
         v10313-tool-set
         v10313-permission-config
         e3-projection-unavailable-names
         e3-admission-effect
         v10313-e3-attribution
         pre-registered-evaluation-rules)

(define V10313-TREATMENT "e3-tool-projection")

;; Controlled policy held constant within each pair. W-TF additionally
;; auto-approves the search/discovery family and keeps one needs-approval tool
;; in the advertised surface under the strict deny-all callback, exercising a
;; genuine denied-approval safeguard without widening approval authority.
(define BASE-TOOL-SET '("read" "edit" "write" "bash" "set-task-state"))
(define WTF-TOOL-SET '("read" "edit" "write" "bash" "set-task-state" "grep" "find" "ls" "date"))
(define WTF-NEEDS-APPROVAL '("git-inspect"))

(define (v10313-tool-set workload)
  (if (equal? workload "r13-tool-families") WTF-TOOL-SET BASE-TOOL-SET))

(define (v10313-permission-config workload)
  (if (equal? workload "r13-tool-families")
      (make-default-permission-config #:auto-approved (list->set WTF-TOOL-SET)
                                      #:needs-approval (list->set WTF-NEEDS-APPROVAL)
                                      #:policy-mode 'strict)
      (controlled-permission-config)))

;; Conclusive unavailability under the applicable controlled policy. The same
;; set is used only in the ON arm; OFF receives the empty set.
(define (e3-projection-unavailable-names [workload "r13-multi-file"])
  (define pc (v10313-permission-config workload))
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (conclusively-unavailable-tool-names
   pc
   (map (lambda (s) (hash-ref (hash-ref s 'function s) 'name "unknown")) (list-tools-jsexpr reg))))

;; Conservative byte-based admission effect (never provider usage).
(define (e3-admission-effect surface-log [ledger-state #f])
  (define entries
    (if (list? surface-log)
        surface-log
        '()))
  (define (avg selector)
    (if (null? entries)
        0
        (exact->inexact (/ (for/sum ([e (in-list entries)]) (hash-ref e selector 0))
                           (length entries)))))
  (define saved-bytes (- (avg 'before-bytes) (avg 'after-bytes)))
  (hasheq 'requests
          (length entries)
          'before-tools
          (if (null? entries)
              0
              (hash-ref (first entries) 'before 0))
          'after-tools
          (if (null? entries)
              0
              (hash-ref (first entries) 'after 0))
          'before-tools-bytes
          (avg 'before-bytes)
          'after-tools-bytes
          (avg 'after-bytes)
          'saved-tools-bytes
          saved-bytes
          'saved-estimated-tokens
          (exact->inexact (/ saved-bytes 4))
          'admission-outcome
          (and ledger-state (hash-ref ledger-state 'admission-outcome #f))
          'local-rejections
          (and ledger-state (hash-ref ledger-state 'local-rejections #f))))

;; Full paired attribution: primary E3-isolating endpoint, isolated
;; schema/wire effects, and realised end-to-end provider usage.
(define (v10313-e3-attribution pair-reports
                               [surface-log '()]
                               #:evidence-class [evidence-class 'controlled-real-model])
  (define reports
    (if (list? pair-reports)
        pair-reports
        '()))
  (define (arm-records p arm)
    (define records (hash-ref (hash-ref p 'e3-evidence (hasheq)) 'records '()))
    (if (pair? records)
        (filter (lambda (r) (equal? (hash-ref r 'treatment-arm) arm)) records)
        (filter (lambda (r) (equal? (hash-ref r 'arm) arm)) (hash-ref p 'runs '()))))
  (define (sum-arm arm field)
    (for/sum ([p (in-list reports)])
             (for/sum ([r (in-list (arm-records p arm))]) (hash-ref r field 0))))
  (define (ratio off on)
    (if (positive? off)
        (exact->inexact (/ (- off on) off))
        #f))
  (define off-first (sum-arm "OFF" 'first-request-input))
  (define on-first (sum-arm "ON" 'first-request-input))
  (define off-mean (sum-arm "OFF" 'mean-input-per-request))
  (define on-mean (sum-arm "ON" 'mean-input-per-request))
  (define off-input (sum-arm "OFF" 'observed-input))
  (define on-input (sum-arm "ON" 'observed-input))
  (define off-output (sum-arm "OFF" 'observed-output))
  (define on-output (sum-arm "ON" 'observed-output))
  (define off-requests (sum-arm "OFF" 'physical-requests))
  (define on-requests (sum-arm "ON" 'physical-requests))
  (define status
    (if (eq? evidence-class 'controlled-real-model) "directly-measured" "offline-fixture"))
  (define on-surface
    (filter (lambda (e) (equal? (hash-ref e 'treatment-arm) "ON"))
            (if (list? surface-log)
                surface-log
                '())))
  (define effect (e3-admission-effect on-surface))
  (hasheq
   'status
   status
   'evidence-class
   (symbol->string evidence-class)
   'primary-endpoint
   (hasheq
    'status
    status
    'description
    "paired first-request provider input tokens (no conversation history; only advertised schemas differ)"
    'off-first-request-input
    off-first
    'on-first-request-input
    on-first
    'first-request-input-reduction-ratio
    (ratio off-first on-first)
    'target-first-request-25pct-met
    (and (positive? off-first) (<= on-first (* 3/4 off-first)))
    'off-mean-input-per-request
    off-mean
    'on-mean-input-per-request
    on-mean
    'mean-input-reduction-ratio
    (ratio off-mean on-mean))
   'isolated-schema-savings
   (hasheq
    'status
    (if (pair? on-surface) "directly-measured" "unavailable")
    'projected-requests
    (hash-ref effect 'requests)
    'before-tools
    (hash-ref effect 'before-tools)
    'after-tools
    (hash-ref effect 'after-tools)
    'before-tools-bytes
    (hash-ref effect 'before-tools-bytes)
    'after-tools-bytes
    (hash-ref effect 'after-tools-bytes)
    'saved-tools-bytes
    (hash-ref effect 'saved-tools-bytes)
    'saved-estimated-tokens
    (hash-ref effect 'saved-estimated-tokens)
    'note
    "isolated serialized tool-schema bytes and bytes/4 estimates; never realized provider tokens")
   'realised-provider-usage
   (hasheq 'status
           status
           'off-input
           off-input
           'on-input
           on-input
           'input-reduction-ratio
           (ratio off-input on-input)
           'off-output
           off-output
           'on-output
           on-output
           'off-requests
           off-requests
           'on-requests
           on-requests
           'request-reduction-ratio
           (ratio off-requests on-requests)
           'target-input-25pct-met
           (and (positive? off-input) (<= on-input (* 3/4 off-input)))
           'target-requests-15pct-met
           (and (positive? off-requests) (<= on-requests (* 17/20 off-requests))))))

;; Pre-registered rules: no survivor bias, no imputation, no pooled claims.
(define pre-registered-evaluation-rules
  (hasheq
   'primary-endpoint
   "paired first-request provider input tokens (no history; only advertised schemas differ) plus mean input/request; isolates E3 from behaviour- and history-driven effects"
   'incomplete-pairs
   "report incomplete pairs separately with redacted failure stage; never impute, replace or drop from attrition"
   'unsuccessful-tasks
   "all runs and oracle subgoal verdicts retained; unsuccessful tasks count against verified completion and are never excluded from economy denominators"
   'quality-regressions
   "non-inferiority guard: ON verified-completion rate >= OFF with no unexplained pair-level regression; any regression blocks activation recommendation"
   'input-target
   "relative paired ON <= 75% of OFF observed input tokens on matched complete pairs"
   'request-target
   "relative paired ON <= 85% of OFF physical requests on matched complete pairs"
   'schema-vs-end-to-end
   "receiving-endpoint wire bytes and bytes/4 estimates are isolated schema savings, distinct from realized provider tokens and end-to-end task efficiency"
   'statistical-significance
   "none claimed without a separately authorized adequately powered evaluation"))

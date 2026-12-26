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
         (only-in "../../tools/permission-gate.rkt" conclusively-unavailable-tool-names)
         (only-in "campaign-accounting.rkt" campaign-totals))

(provide V10313-TREATMENT
         e3-projection-unavailable-names
         e3-admission-effect
         v10313-e3-attribution
         pre-registered-evaluation-rules)

(define V10313-TREATMENT "e3-tool-projection")

;; Conclusive unavailability under the applicable controlled strict deny-all
;; policy. The same set is used only in the ON arm; OFF receives the empty set.
(define (e3-projection-unavailable-names)
  (define pc (controlled-permission-config))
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

;; Full paired attribution: isolated schema/wire effects vs realised usage.
(define (v10313-e3-attribution pair-reports [surface-log '()])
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
  (define off-input (sum-arm "OFF" 'observed-input))
  (define on-input (sum-arm "ON" 'observed-input))
  (define off-output (sum-arm "OFF" 'observed-output))
  (define on-output (sum-arm "ON" 'observed-output))
  (define off-requests (sum-arm "OFF" 'physical-requests))
  (define on-requests (sum-arm "ON" 'physical-requests))
  (define on-surface
    (filter (lambda (e) (equal? (hash-ref e 'treatment-arm) "ON"))
            (if (list? surface-log)
                surface-log
                '())))
  (define effect (e3-admission-effect on-surface))
  (hasheq
   'status
   "directly-measured"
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
           "directly-measured"
           'off-input
           off-input
           'on-input
           on-input
           'input-reduction-ratio
           (if (positive? off-input)
               (exact->inexact (/ (- off-input on-input) off-input))
               #f)
           'off-output
           off-output
           'on-output
           on-output
           'off-requests
           off-requests
           'on-requests
           on-requests
           'request-reduction-ratio
           (if (positive? off-requests)
               (exact->inexact (/ (- off-requests on-requests) off-requests))
               #f)
           'target-input-25pct-met
           (and (positive? off-input) (<= on-input (* 3/4 off-input)))
           'target-requests-15pct-met
           (and (positive? off-requests) (<= on-requests (* 17/20 off-requests))))))

;; Pre-registered rules: no survivor bias, no imputation, no pooled claims.
(define pre-registered-evaluation-rules
  (hasheq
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

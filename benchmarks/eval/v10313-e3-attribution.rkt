#lang racket/base

;; benchmarks/eval/v10313-e3-attribution.rkt — campaign-wide paired E3 attribution
;; and pre-registered evaluation rules. Genuine means are computed over complete
;; pairs and actual request totals; incomplete pairs and missing observations are
;; separated and never substituted with zero. Isolated serialized schema bytes
;; (and bytes/4 estimates) are always reported separately from observed provider
;; tokens and physical request counts.

(require racket/list
         racket/set
         "v10312-schema-bench.rkt"
         (only-in "../../tools/registry.rkt" make-tool-registry list-tools-jsexpr)
         (only-in "../../tools/registry-defaults.rkt" register-default-tools!)
         (only-in "../../tools/permission-gate.rkt"
                  make-default-permission-config
                  conclusively-unavailable-tool-names))

(provide V10313-TREATMENT
         v10313-tool-set
         v10313-permission-config
         e3-projection-unavailable-names
         expected-advertised-names
         e3-admission-effect
         v10313-e3-attribution
         pre-registered-evaluation-rules)

(define V10313-TREATMENT "e3-tool-projection")

;; Controlled policy held constant within each pair. W-TF additionally
;; auto-approves the search/discovery family and keeps one needs-approval tool
;; in the advertised surface under the strict deny-all callback, exercising a
;; genuine denied-approval safeguard without widening approval authority.
(define BASE-TOOL-SET '("read" "edit" "write" "bash" "set-task-state"))
(define WTF-TOOL-SET '("read" "edit" "write" "bash" "set-task-state"
                       "grep" "find" "ls" "date"))
(define WTF-NEEDS-APPROVAL '("git-inspect"))

(define (v10313-tool-set workload)
  (if (equal? workload "r13-tool-families") WTF-TOOL-SET BASE-TOOL-SET))

(define (v10313-permission-config workload)
  (if (equal? workload "r13-tool-families")
      (make-default-permission-config #:auto-approved (list->set WTF-TOOL-SET)
                                      #:needs-approval (list->set WTF-NEEDS-APPROVAL)
                                      #:policy-mode 'strict)
      (controlled-permission-config)))

(define (all-default-tool-names)
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (sort (map (lambda (s) (hash-ref (hash-ref s 'function s) 'name "unknown"))
             (list-tools-jsexpr reg))
        string<?))

;; Conclusive unavailability under the applicable controlled policy. The same
;; set is used only in the ON arm; OFF receives the empty set.
(define (e3-projection-unavailable-names [workload "r13-multi-file"])
  (define pc (v10313-permission-config workload))
  (conclusively-unavailable-tool-names pc (all-default-tool-names)))

(define (expected-advertised-names workload arm)
  (define all (all-default-tool-names))
  (if (equal? arm "ON")
      (remove* (set->list (e3-projection-unavailable-names workload)) all)
      all))

;; All numeric report values are exact integers so canonical evidence JSON and
;; digests remain stable; ratios are basis points (10000 = 100.00%).
(define (int-avg xs)
  (if (null? xs) 0 (round (/ (apply + xs) (length xs)))))

(define (int-quotient num den)
  (if (positive? den) (round (/ num den)) 0))

(define (reduction-bp off on)
  (and (positive? off) (round (* 10000 (/ (- off on) off)))))

(define REQUIRED-ARM-FIELDS
  '(first-request-input observed-input observed-output physical-requests mean-input-per-request))

(define (arm-of-record r)
  (or (hash-ref r 'treatment-arm #f) (hash-ref r 'arm #f)))

(define (field-of r key)
  (define v (hash-ref r key #f))
  (and (exact-integer? v) v))

(define (arm-summary r)
  (for/fold ([h (hasheq)])
            ([k (in-list (append REQUIRED-ARM-FIELDS '(verified)))])
    (define v (if (eq? k 'verified)
                  (and (hash-ref r 'verified #f) #t)
                  (field-of r k)))
    (if v (hash-set h k v) h)))

(define (missing-arm-fields r)
  (for/list ([k (in-list REQUIRED-ARM-FIELDS)]
             #:unless (exact-integer? (hash-ref r k #f)))
    k))

(define (redacted-incomplete p reason)
  (hasheq 'status
          "incomplete"
          'workspace-key
          (hash-ref p 'workspace-key "unknown")
          'reason
          reason
          'failure-stage
          (hash-ref p 'failure-stage "missing-observation")
          'diagnostic-class
          (hash-ref p 'diagnostic-class "unavailable")))

(define (complete-pair-attribution p)
  (define evidence (hash-ref p 'e3-evidence (hasheq)))
  (define records (hash-ref evidence 'records '()))
  (define effective-records (if (pair? records) records (hash-ref p 'runs '())))
  (define on (first (filter (lambda (r) (equal? (arm-of-record r) "ON")) effective-records)))
  (define off (first (filter (lambda (r) (equal? (arm-of-record r) "OFF")) effective-records)))
  (define missing
    (append (if on (missing-arm-fields on) '(arm))
            (if off (missing-arm-fields off) '(arm))))
  (cond
    [(not (null? missing))
     (values #f (hash-set (redacted-incomplete p "missing-observation")
                          'missing-fields
                          (sort (remove-duplicates missing)
                                (lambda (a b)
                                  (string<? (symbol->string a) (symbol->string b))))))]
    [else
     (define on-s (arm-summary on))
     (define off-s (arm-summary off))
     (define desc (first (hash-ref p 'runs '())))
     (values
      (hasheq 'workspace-key
              (hash-ref p 'workspace-key "unknown")
              'workload
              (hash-ref desc 'workload "unknown")
              'replicate
              (hash-ref desc 'replicate 0)
              'status
              "complete"
              'off
              off-s
              'on
              on-s
              'differences
              (hasheq 'first-request-input
                      (- (hash-ref on-s 'first-request-input)
                         (hash-ref off-s 'first-request-input))
                      'observed-input
                      (- (hash-ref on-s 'observed-input) (hash-ref off-s 'observed-input))
                      'physical-requests
                      (- (hash-ref on-s 'physical-requests) (hash-ref off-s 'physical-requests))
                      'first-request-input-reduction-bp
                      (reduction-bp (hash-ref off-s 'first-request-input)
                                    (hash-ref on-s 'first-request-input))
                      'input-reduction-bp
                      (reduction-bp (hash-ref off-s 'observed-input)
                                    (hash-ref on-s 'observed-input))
                      'request-reduction-bp
                      (reduction-bp (hash-ref off-s 'physical-requests)
                                    (hash-ref on-s 'physical-requests))))
      #f)]))

;; Conservative byte-based admission effect across every request and pair.
;; Genuine means and totals are exact integers; never realized provider usage.
(define (e3-admission-effect/core surface-log [ledger-state #f])
  (define entries (if (list? surface-log) surface-log '()))
  (define (entry-arm e) (or (hash-ref e 'treatment-arm #f) (hash-ref e 'arm #f)))
  (define (workload-of e) (hash-ref e 'workload "unknown"))
  (define (sum-field e k) (hash-ref e k 0))
  (define before-bytes (for/sum ([e (in-list entries)]) (sum-field e 'before-bytes)))
  (define after-bytes (for/sum ([e (in-list entries)]) (sum-field e 'after-bytes)))
  (define saved-bytes (- before-bytes after-bytes))
  (define (arm-block arm)
    (define xs (filter (lambda (e) (equal? (entry-arm e) arm)) entries))
    (define b (for/sum ([e (in-list xs)]) (sum-field e 'before-bytes)))
    (define a (for/sum ([e (in-list xs)]) (sum-field e 'after-bytes)))
    (hasheq 'requests
            (length xs)
            'before-tools
            (if (null? xs) 0 (sum-field (first xs) 'before))
            'after-tools
            (if (null? xs) 0 (sum-field (first xs) 'after))
            'before-tools-bytes
            (int-avg (map (lambda (e) (sum-field e 'before-bytes)) xs))
            'after-tools-bytes
            (int-avg (map (lambda (e) (sum-field e 'after-bytes)) xs))
            'saved-tools-bytes
            (int-avg (map (lambda (e) (- (sum-field e 'before-bytes) (sum-field e 'after-bytes)))
                          xs))
            'saved-estimated-tokens
            (int-quotient (- b a) 4)
            'mean-saved-estimated-tokens
            (int-quotient (int-avg (map (lambda (e) (- (sum-field e 'before-bytes)
                                                      (sum-field e 'after-bytes)))
                                        xs))
                          4)
            'total-saved-tools-bytes
            (- b a)))
  (define workloads (sort (remove-duplicates (map workload-of entries)) string<?))
  (hasheq 'requests
          (length entries)
          'before-tools
          (if (null? entries) 0 (sum-field (first entries) 'before))
          'after-tools
          (if (null? entries) 0 (sum-field (first entries) 'after))
          'before-tools-bytes
          (int-avg (map (lambda (e) (sum-field e 'before-bytes)) entries))
          'after-tools-bytes
          (int-avg (map (lambda (e) (sum-field e 'after-bytes)) entries))
          'saved-tools-bytes
          (int-avg (map (lambda (e) (- (sum-field e 'before-bytes) (sum-field e 'after-bytes)))
                        entries))
          'saved-estimated-tokens
          (int-quotient saved-bytes 4)
          'mean-saved-estimated-tokens
          (int-quotient (int-avg (map (lambda (e) (- (sum-field e 'before-bytes)
                                                    (sum-field e 'after-bytes)))
                                      entries))
                        4)
          'total-saved-tools-bytes
          saved-bytes
          'total-saved-estimated-tokens
          (int-quotient saved-bytes 4)
          'by-arm
          (for/hasheq ([arm '("OFF" "ON")])
            (values (string->symbol arm) (arm-block arm)))
          'admission-outcome
          (and ledger-state (hash-ref ledger-state 'admission-outcome #f))
          'local-rejections
          (and ledger-state (hash-ref ledger-state 'local-rejections #f))))

(define (e3-admission-effect surface-log [ledger-state #f])
  (define entries (if (list? surface-log) surface-log '()))
  (define (workload-of e) (hash-ref e 'workload "unknown"))
  (define workloads (sort (remove-duplicates (map workload-of entries)) string<?))
  (hash-set (e3-admission-effect/core entries ledger-state)
            'by-workload
            (for/hasheq ([w (in-list workloads)])
              (values (string->symbol w)
                      (e3-admission-effect/core
                       (filter (lambda (e) (equal? (workload-of e) w)) entries))))))

;; Verify receiving-endpoint advertised tool identities for every request.
(define (receiving-identity-verification surface-log)
  (define entries (if (list? surface-log) surface-log '()))
  (define (entry-arm e) (or (hash-ref e 'treatment-arm #f) (hash-ref e 'arm #f)))
  (define (workload-of e) (hash-ref e 'workload "unknown"))
  (define (entry-match? e)
    (define arm (entry-arm e))
    (define w (workload-of e))
    (define before-names (hash-ref e 'before-names #f))
    (define after-names (hash-ref e 'after-names #f))
    (define removed-names (hash-ref e 'removed-names #f))
    (define expected-all (expected-advertised-names w "OFF"))
    (define expected-after (expected-advertised-names w arm))
    (and (equal? before-names expected-all)
         (equal? after-names expected-after)
         (equal? removed-names
                 (if (equal? arm "ON")
                     (sort (set->list (e3-projection-unavailable-names w)) string<?)
                     '()))))
  (define workloads (sort (remove-duplicates (map workload-of entries)) string<?))
  (hasheq 'status
          (if (null? entries) "unavailable" "directly-measured")
          'verified-requests
          (count entry-match? entries)
          'mismatches
          (- (length entries) (count entry-match? entries))
          'requests
          (length entries)
          'by-workload
          (for/hasheq ([w (in-list workloads)])
            (values (string->symbol w)
                    (let ([xs (filter (lambda (e) (equal? (workload-of e) w)) entries)])
                      (hasheq 'requests
                              (length xs)
                              'verified-requests
                              (count entry-match? xs)
                              'mismatches
                              (- (length xs) (count entry-match? xs))))))))

;; Full campaign-wide paired attribution over all eight pairs.
(define (v10313-e3-attribution pair-reports
                               [surface-log '()]
                               #:evidence-class [evidence-class 'controlled-real-model])
  (define reports (if (list? pair-reports) pair-reports '()))
  (define-values (complete-pairs incomplete-entries)
    (for/fold ([cs '()]
               [is '()])
              ([p (in-list reports)])
      (if (equal? (hash-ref p 'status #f) "complete")
          (let-values ([(c i) (complete-pair-attribution p)])
            (if c (values (cons c cs) is) (values cs (cons i is))))
          (values cs (cons (redacted-incomplete p "incomplete-pair") is)))))
  (define complete (reverse complete-pairs))
  (define incomplete (reverse incomplete-entries))
  (define n (length complete))
  (define (sum-arm arm field)
    (define key (if (equal? arm "ON") 'on 'off))
    (for/sum ([p (in-list complete)]) (hash-ref (hash-ref p key) field 0)))
  (define off-first (sum-arm "OFF" 'first-request-input))
  (define on-first (sum-arm "ON" 'first-request-input))
  (define off-input (sum-arm "OFF" 'observed-input))
  (define on-input (sum-arm "ON" 'observed-input))
  (define off-output (sum-arm "OFF" 'observed-output))
  (define on-output (sum-arm "ON" 'observed-output))
  (define off-requests (sum-arm "OFF" 'physical-requests))
  (define on-requests (sum-arm "ON" 'physical-requests))
  (define off-verified
    (for/sum ([p (in-list complete)] #:when (hash-ref (hash-ref p 'off) 'verified #f)) 1))
  (define on-verified
    (for/sum ([p (in-list complete)] #:when (hash-ref (hash-ref p 'on) 'verified #f)) 1))
  (define status
    (if (eq? evidence-class 'controlled-real-model) "directly-measured" "offline-fixture"))
  (define effect (e3-admission-effect surface-log))
  (define on-effect (hash-ref (hash-ref effect 'by-arm) 'ON))
  (define ids (receiving-identity-verification surface-log))
  (hasheq 'status
          status
          'evidence-class
          (symbol->string evidence-class)
          'complete-pairs
          n
          'incomplete-pairs
          (length incomplete)
          'incomplete
          incomplete
          'per-pair
          complete
          'primary-endpoint
          (hasheq 'status
                  status
                  'description
                  "paired first-request provider input tokens (no conversation history; only advertised schemas differ), genuine campaign-wide means over complete pairs"
                  'complete-pairs
                  n
                  'off-first-request-input
                  off-first
                  'on-first-request-input
                  on-first
                  'mean-first-request-input-off
                  (int-quotient off-first n)
                  'mean-first-request-input-on
                  (int-quotient on-first n)
                  'first-request-input-reduction-bp
                  (reduction-bp off-first on-first)
                  'target-first-request-25pct-met
                  (and (positive? off-first) (<= on-first (* 3/4 off-first))))
          'schema-exposure
          (hash-set* effect
                     'on-requests
                     (hash-ref (hash-ref (hash-ref effect 'by-arm) 'ON) 'requests)
                     'off-requests
                     (hash-ref (hash-ref (hash-ref effect 'by-arm) 'OFF) 'requests)
                     'requests-by-workload
                     (for/hasheq ([(w v) (in-hash (hash-ref effect 'by-workload))])
                       (values (if (symbol? w) w (string->symbol w))
                               (hash-ref v 'requests)))
                     'receiving-endpoint-identities
                     ids
                     'note
                     "aggregated serialized tool-schema exposure across every pair and request; bytes and bytes/4 estimates are local admission effects, never realized provider tokens")
          'isolated-schema-savings
          (hasheq 'status
                  (and (positive? (hash-ref on-effect 'requests)) status)
                  'projected-requests
                  (hash-ref on-effect 'requests)
                  'before-tools
                  (hash-ref on-effect 'before-tools)
                  'after-tools
                  (hash-ref on-effect 'after-tools)
                  'before-tools-bytes
                  (hash-ref on-effect 'before-tools-bytes)
                  'after-tools-bytes
                  (hash-ref on-effect 'after-tools-bytes)
                  'saved-tools-bytes
                  (hash-ref on-effect 'saved-tools-bytes)
                  'saved-estimated-tokens
                  (hash-ref on-effect 'saved-estimated-tokens)
                  'total-saved-tools-bytes
                  (hash-ref on-effect 'total-saved-tools-bytes)
                  'note
                  "isolated serialized tool-schema bytes and bytes/4 estimates; never realized provider tokens")
          'realised-provider-usage
          (hasheq 'status
                  status
                  'complete-pairs
                  n
                  'off-input
                  off-input
                  'on-input
                  on-input
                  'off-output
                  off-output
                  'on-output
                  on-output
                  'off-requests
                  off-requests
                  'on-requests
                  on-requests
                  'off-mean-input-per-request
                  (int-quotient off-input off-requests)
                  'on-mean-input-per-request
                  (int-quotient on-input on-requests)
                  'mean-input-reduction-bp
                  (reduction-bp (int-quotient off-input off-requests)
                                (int-quotient on-input on-requests))
                  'input-reduction-bp
                  (reduction-bp off-input on-input)
                  'request-reduction-bp
                  (reduction-bp off-requests on-requests)
                  'target-input-25pct-met
                  (and (positive? off-input) (<= on-input (* 3/4 off-input)))
                  'target-requests-15pct-met
                  (and (positive? off-requests) (<= on-requests (* 17/20 off-requests)))
                  'verified-completion
                  (hasheq 'off
                          off-verified
                          'on
                          on-verified
                          'off-rate-bp
                          (int-quotient (* 10000 off-verified) n)
                          'on-rate-bp
                          (int-quotient (* 10000 on-verified) n)
                          'quality-regression?
                          (< on-verified off-verified)))
          'admission-vs-usage
          (hasheq 'admission-effect
                  "serialized local tool-schema bytes and bytes/4 estimates aggregated across every pair and request"
                  'realised-usage
                  "observed provider input/output tokens and physical requests on complete pairs only"
                  'no-substitution
                  "missing or incomplete observations are never replaced by zero")))

;; Pre-registered rules: no survivor bias, no imputation, no pooled claims.
(define pre-registered-evaluation-rules
  (hasheq
   'primary-endpoint
   "paired first-request provider input tokens (no history; only advertised schemas differ) plus genuine mean input/request over complete pairs; isolates E3 from behaviour- and history-driven effects"
   'incomplete-pairs
   "report incomplete pairs separately with redacted failure stage; never impute, replace or drop from attrition"
   'no-zero-substitution
   "missing observations are excluded from means, ratios and targets and never substituted with zero"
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

#lang racket

;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/controlled-campaign.rkt
;; @covers benchmarks/eval/v10313-e3-attribution.rkt
;; @covers benchmarks/eval/v10313-workloads.rkt
;; @speed slow
;; @suite default
;; @boundary integration

(require json
         racket/file
         racket/list
         racket/runtime-path
         rackunit
         "helpers/v10311-loopback.rkt"
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  validate-v10311-manifest!
                  validate-v10313-manifest!
                  current-v10311-clock
                  current-v10311-ancestry-check
                  v10311-manifest-limits)
         (only-in "../benchmarks/eval/v10313-e3-attribution.rkt"
                  e3-projection-unavailable-names
                  expected-advertised-names
                  e3-admission-effect
                  v10313-e3-attribution
                  pre-registered-evaluation-rules)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  current-campaign-permit-hook
                  current-campaign-limits)
         (only-in "../benchmarks/eval/v10312-schema-bench.rkt" controlled-permission-config)
         (only-in "../tools/permission-gate.rkt" conclusively-unavailable-tool-names)
         (only-in "../tools/registry.rkt" make-tool-registry list-tools-jsexpr)
         (only-in "../tools/registry-defaults.rkt" register-default-tools!)
         (only-in "../util/json/checksum.rkt" sha256-file))

(define-runtime-path fixture-dir "fixtures/v10313-campaign")
(define-runtime-path v1-fixture-dir "fixtures/v10311-campaign")
(define manifest-path (build-path fixture-dir "MANIFEST.json"))
(define auth-path (build-path fixture-dir "AUTHORIZATION.json"))
(define review-path (build-path fixture-dir "REVIEW.md"))
(define auth (call-with-input-file auth-path read-json))
(define manifest (call-with-input-file manifest-path read-json))
(define fixed-clock (lambda () (* 1000 (+ (hash-ref auth 'grant_unix) 60))))
(define pinned-ancestry
  (lambda (sha head)
    (and (equal? sha (hash-ref auth 'qualified_implementation_sha256))
         (string? head)
         (regexp-match? #px"^[0-9a-f]{40}$" head)
         (system*/exit-code "/usr/bin/git" "merge-base" "--is-ancestor" sha head))))

(define (fresh-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir) (format "q-v10313-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(test-case "W1: v2 manifest validates 16-run counterbalanced schedule and v1 rejects v2 workloads"
  (check-equal? (length (hash-ref manifest 'runs)) 16)
  (check-equal? (hash-ref manifest 'treatment) "e3-tool-projection")
  (check-true (hash? (validate-v10313-manifest! manifest)))
  (check-exn exn:fail? (lambda () (validate-v10311-manifest! manifest)))
  (define first-arms
    (for/list ([k (in-list (remove-duplicates (map (lambda (r) (hash-ref r 'workspace_key))
                                                   (hash-ref manifest 'runs))))])
      (hash-ref (first (sort (filter (lambda (r) (equal? (hash-ref r 'workspace_key) k))
                                     (hash-ref manifest 'runs))
                             <
                             #:key (lambda (r) (hash-ref r 'seq))))
                'arm)))
  (check-equal? (length (filter (lambda (a) (equal? a "ON")) first-arms)) 4)
  (check-equal? (length (filter (lambda (a) (equal? a "OFF")) first-arms)) 4))

(test-case "W1: historical v1 campaign records omit all v2-only keys"
  (define root (fresh-path "v1-ws"))
  (make-directory* root)
  (define out (fresh-path "v1-report.json"))
  (define v1-auth (call-with-input-file (build-path v1-fixture-dir "AUTHORIZATION.json") read-json))
  (define v1-clock (lambda () (* 1000 (+ (hash-ref v1-auth 'grant_unix) 60))))
  (define count (box 0))
  (define ids (box '()))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock v1-clock]
                      [current-v10311-ancestry-check
                       (lambda (sha head)
                         (and
                          (regexp-match? #px"^[0-9a-f]{40}$" sha)
                          (system*/exit-code "/usr/bin/git" "merge-base" "--is-ancestor" sha head)))]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest (build-path v1-fixture-dir "MANIFEST.json")
                               #:authorization (build-path v1-fixture-dir "AUTHORIZATION.json")
                               #:review (build-path v1-fixture-dir "REVIEW.md")
                               #:workspace-root root
                               #:consumption-record (fresh-path "v1-consume.json")
                               #:out out
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:count-box count
     #:id-box ids))
  (check-false (hash-has-key? report 'e3-attribution))
  (check-false (hash-has-key? report 'treatment))
  (define pair-dir
    (first (filter directory-exists? (map (lambda (p) (build-path root p)) (directory-list root)))))
  (define ledger (call-with-input-file (build-path pair-dir "campaign.json") read-json))
  (for ([arm '("B" "T")])
    (for ([r (in-list (hash-ref (hash-ref ledger arm (hasheq)) 'records '()))])
      (for ([k '(treatment provider-tool-surface first-request-input mean-input-per-request)])
        (check-false (hash-has-key? r k))))))

(test-case "W3: E3 unavailable set isolates strict deny-all tools only"
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define names
    (map (lambda (s) (hash-ref (hash-ref s 'function s) 'name "unknown")) (list-tools-jsexpr reg)))
  (check-equal? (e3-projection-unavailable-names "r13-multi-file")
                (conclusively-unavailable-tool-names (controlled-permission-config) names))
  (check-equal? (set-count (e3-projection-unavailable-names "r13-multi-file")) 29)
  ;; W-TF fixed policy retains search family, one needs-approval tool and
  ;; tool-owned spawn-* approval paths.
  (check-equal? (set-count (e3-projection-unavailable-names "r13-tool-families")) 24))

(test-case "W5: complete 16-run counterbalanced rehearsal through production driver"
  (define root (fresh-path "ws"))
  (make-directory* root)
  (define consumption (fresh-path "consume.json"))
  (define count (box 0))
  (define ids (box '()))
  (define wire-log (box '()))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record consumption
                               #:out (fresh-path "report.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:count-box count
     #:id-box ids
     #:wire-log-box wire-log))
  (check-equal? (hash-ref report 'schema) "q-v10313-campaign-manifest-v2")
  (check-equal? (hash-ref report 'treatment) "e3-tool-projection")
  (check-equal? (hash-ref report 'run-count) 16)
  (check-equal? (hash-ref report 'pair-count) 8)
  (check-equal? (length (hash-ref report 'runs)) 8)
  (check-true (hash-ref report 'accounting-integrity))
  (check-equal? (hash-ref (call-with-input-file consumption read-json) 'single_use) #t)
  ;; Every pair has identical trusted gate telemetry in both arms and E3 only in ON.
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref pair 'status) "complete")
    (define workload (hash-ref (first (hash-ref pair 'runs)) 'workload))
    (define expected-after (if (equal? workload "r13-tool-families") 12 7))
    (define e3 (hash-ref pair 'e3-evidence))
    (check-equal? (hash-ref e3 'treatment) "e3-tool-projection")
    (define runs (hash-ref e3 'records))
    (check-equal? (length runs) 2)
    (define on (first (filter (lambda (r) (equal? (hash-ref r 'treatment-arm) "ON")) runs)))
    (define off (first (filter (lambda (r) (equal? (hash-ref r 'treatment-arm) "OFF")) runs)))
    (check-equal? (length (hash-ref on 'completion-gate-telemetry))
                  (length (hash-ref off 'completion-gate-telemetry)))
    (check-true (hash-ref on 'verified))
    (check-true (hash-ref off 'verified))
    (define on-surface (hash-ref on 'provider-tool-surface))
    (define off-surface (hash-ref off 'provider-tool-surface))
    (check-true (pair? on-surface))
    (check-true (pair? off-surface))
    (for ([e (in-list on-surface)])
      (check-equal? (hash-ref e 'before) 36)
      (check-equal? (hash-ref e 'after) expected-after))
    (for ([e (in-list off-surface)])
      (check-equal? (hash-ref e 'before) 36)
      (check-equal? (hash-ref e 'after) 36))
    (when (equal? workload "r13-tool-families")
      (for ([r (in-list runs)])
        (define outcomes (hash-ref (hash-ref r 'economy (hasheq)) 'tool-outcomes (hasheq)))
        (check-true (positive? (hash-ref outcomes 'denied 0)) (format "tool-outcomes=~a" outcomes)))))
  ;; Exact proposed live ceilings are enforced in the 16-run rehearsal.
  (check-equal? (hash-ref report 'ceilings)
                (hasheq 'per_run_tokens
                        110000
                        'per_run_requests
                        15
                        'per_run_model_time_ms
                        60000
                        'total_tokens
                        1760000
                        'physical_provider_requests
                        240
                        'cumulative_model_time_ms
                        960000
                        'total_elapsed_ms
                        10800000
                        'per_send_output_tokens
                        3333))
  ;; Receiving-endpoint schema verification after adapter serialization: every
  ;; request's exact tool identity set must equal an expected workload/arm set.
  (define wire (reverse (unbox wire-log)))
  (define expected-identity-sets
    (for*/list ([w (in-list (list "r13-multi-file" "r13-debug" "r13-recovery" "r13-tool-families"))]
                [arm (in-list '("ON" "OFF"))])
      (expected-advertised-names w arm)))
  (check-equal? (length wire) (unbox count))
  (check-true (>= (length wire) 16))
  (for ([e (in-list wire)])
    (check-not-false
     (member (hash-ref e 'tool-names) expected-identity-sets)
     (format "tool-count=~a names=~a" (hash-ref e 'tool-count) (hash-ref e 'tool-names))))
  (check-true (for/or ([e (in-list wire)])
                (= (hash-ref e 'tool-count) 7)))
  (check-true (for/or ([e (in-list wire)])
                (= (hash-ref e 'tool-count) 12)))
  (check-true (for/or ([e (in-list wire)])
                (= (hash-ref e 'tool-count) 36)))
  ;; Campaign-wide attribution: genuine means, per-pair results, byte-admission
  ;; exposure across every request, and measured provider usage separated.
  (define attribution (hash-ref report 'e3-attribution))
  (check-equal? (hash-ref attribution 'complete-pairs) 8)
  (check-equal? (hash-ref attribution 'incomplete-pairs) 0)
  (check-equal? (length (hash-ref attribution 'per-pair)) 8)
  (check-equal? (hash-ref (hash-ref attribution 'isolated-schema-savings) 'status) "offline-fixture")
  (check-equal? (hash-ref (hash-ref attribution 'realised-provider-usage) 'status) "offline-fixture")
  (check-equal? (hash-ref attribution 'evidence-class) "deterministic-fixture")
  (define primary (hash-ref attribution 'primary-endpoint))
  (check-equal? (hash-ref primary 'status) "offline-fixture")
  (check-equal? (hash-ref primary 'complete-pairs) 8)
  (check-true (positive? (hash-ref primary 'off-first-request-input)))
  (check-true (positive? (hash-ref primary 'on-first-request-input)))
  (check-true (positive? (hash-ref primary 'mean-first-request-input-off)))
  (check-true (positive? (hash-ref primary 'mean-first-request-input-on)))
  (define exposure (hash-ref attribution 'schema-exposure))
  (check-equal? (hash-ref exposure 'requests) (length wire))
  (check-equal? (hash-ref (hash-ref exposure 'receiving-endpoint-identities) 'mismatches) 0)
  (check-equal? (hash-ref (hash-ref exposure 'receiving-endpoint-identities) 'verified-requests)
                (length wire))
  (check-true (positive? (hash-ref exposure 'total-saved-tools-bytes)))
  (define usage (hash-ref attribution 'realised-provider-usage))
  (check-true (<= (hash-ref usage 'off-requests) 120))
  (check-true (<= (hash-ref usage 'on-requests) 120))
  (check-true (<= (+ (hash-ref usage 'off-input) (hash-ref usage 'on-input)) 1760000))
  (check-true (hash? (hash-ref (hash-ref report 'research-metrics) 'gate-metrics-by-arm)))
  (check-true (hash? (hash-ref report 'evaluation-rules))))

(test-case "W4: admission effects and pre-registered rules separate bytes from tokens"
  (define surface
    (list (hasheq 'before 36 'after 7 'before-bytes 26819 'after-bytes 7094)
          (hasheq 'before 36 'after 7 'before-bytes 26819 'after-bytes 7094)))
  (define effect (e3-admission-effect surface))
  (check-equal? (hash-ref effect 'saved-tools-bytes) 19725)
  (check-equal? (hash-ref effect 'saved-estimated-tokens) 9862)
  (check-equal? (hash-ref effect 'mean-saved-estimated-tokens) 4931)
  (check-equal? (hash-ref effect 'total-saved-tools-bytes) 39450)
  (define attribution
    (v10313-e3-attribution (list (hasheq 'status
                                         "complete"
                                         'runs
                                         (list (hasheq 'arm
                                                       "OFF"
                                                       'observed-input
                                                       1000
                                                       'observed-output
                                                       50
                                                       'physical-requests
                                                       10
                                                       'first-request-input
                                                       1000
                                                       'mean-input-per-request
                                                       100)
                                               (hasheq 'arm
                                                       "ON"
                                                       'observed-input
                                                       700
                                                       'observed-output
                                                       50
                                                       'physical-requests
                                                       8
                                                       'first-request-input
                                                       700
                                                       'mean-input-per-request
                                                       88))))))
  (define usage (hash-ref attribution 'realised-provider-usage))
  (check-equal? (hash-ref usage 'input-reduction-bp) 3000)
  (check-equal? (hash-ref usage 'target-input-25pct-met) #t)
  (check-equal? (hash-ref usage 'target-requests-15pct-met) #t)
  (define primary (hash-ref attribution 'primary-endpoint))
  (check-equal? (hash-ref primary 'off-first-request-input) 1000)
  (check-equal? (hash-ref primary 'on-first-request-input) 700)
  (check-equal? (hash-ref primary 'first-request-input-reduction-bp) 3000)
  (check-equal? (hash-ref primary 'target-first-request-25pct-met) #t)
  (check-equal? (hash-ref primary 'mean-first-request-input-off) 1000)
  (check-equal? (hash-ref primary 'mean-first-request-input-on) 700)
  (check-equal? (hash-ref usage 'off-mean-input-per-request) 100)
  (check-equal? (hash-ref usage 'on-mean-input-per-request) 88)
  (check-equal? (hash-ref (v10313-e3-attribution '() '() #:evidence-class 'deterministic-fixture)
                          'status)
                "offline-fixture")
  (for ([k '(primary-endpoint incomplete-pairs
                              unsuccessful-tasks
                              quality-regressions
                              input-target
                              request-target
                              schema-vs-end-to-end)])
    (check-true (string? (hash-ref pre-registered-evaluation-rules k)))))

(test-case "W5: transport failure and authorization controls remain fail-closed"
  (define bad-auth (fresh-path "bad-auth.json"))
  (copy-file auth-path bad-auth)
  (define tampered (call-with-input-file bad-auth read-json))
  (call-with-output-file bad-auth
                         (lambda (o) (write-json (hash-set tampered 'subscription_quota_only #f) o))
                         #:exists 'truncate/replace)
  (check-exn exn:fail?
             (lambda ()
               (parameterize ([current-v10311-clock fixed-clock]
                              [current-v10311-ancestry-check pinned-ancestry])
                 (run-v10311-campaign! #:manifest manifest-path
                                       #:authorization bad-auth
                                       #:review review-path
                                       #:workspace-root (fresh-path "ws-auth")
                                       #:consumption-record (fresh-path "consume-auth.json")
                                       #:out (fresh-path "auth-failure.json")
                                       #:simulated? #t)))))

(test-case "W5: expired authorization and bad lineage fail closed with durable evidence"
  (for ([mode '(expired lineage review)])
    (define out (fresh-path (format "refusal-~a.json" mode)))
    (define clock
      (if (eq? mode 'expired)
          (lambda () (* 1000 (+ (hash-ref auth 'expiry_unix) 10)))
          fixed-clock))
    (define ancestry
      (if (eq? mode 'lineage)
          (lambda (sha head) #f)
          pinned-ancestry))
    (define review
      (if (eq? mode 'review)
          (let ([p (fresh-path "review-tamper.md")])
            (call-with-output-file p
                                   (lambda (o)
                                     (display "Decision: APPROVED\nno exact manifest SHA\n" o))))
          review-path))
    (check-exn exn:fail?
               (lambda ()
                 (parameterize ([current-v10311-clock clock]
                                [current-v10311-ancestry-check ancestry])
                   (run-v10311-campaign! #:manifest manifest-path
                                         #:authorization auth-path
                                         #:review review
                                         #:workspace-root (fresh-path (format "ws-~a" mode))
                                         #:consumption-record
                                         (fresh-path (format "consume-~a.json" mode))
                                         #:out out
                                         #:simulated? #t))))
    (check-true (file-exists? out) (format "mode=~a out=~a" mode out))
    (define evidence (call-with-input-file out read-json))
    (check-true (hash? (hash-ref evidence 'failure #f)))))

(test-case "W5: v2 transport failure leaves incomplete evidence without imputation"
  (define root (fresh-path "ws-fault"))
  (make-directory* root)
  (define out (fresh-path "fault-report.json"))
  (define count (box 0))
  (define ids (box '()))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record (fresh-path "consume-fault.json")
                               #:out out
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:faults (hasheq 1 'http-500)
     #:count-box count
     #:id-box ids))
  (check-equal? (hash-ref report 'schema) "q-v10313-campaign-manifest-v2")
  (check-true (<= (length (hash-ref report 'runs)) 8))
  (check-true (for/or ([r (in-list (hash-ref report 'runs))])
                (equal? (hash-ref r 'status) "incomplete")))
  (check-true (file-exists? out))
  (check-equal? (call-with-input-file out read-json) report))

(test-case "W5: growing-history budget exhaustion leaves redacted evidence and no imputed usage"
  (define exhaustion-limits
    (hasheq 'per-run-tokens
            25000
            'per-run-requests
            15
            'total-tokens
            1760000
            'total-requests
            240
            'cumulative-model-time-ms
            960000
            'total-elapsed-ms
            10800000
            'elapsed-start-ms
            (* 1000 (hash-ref auth 'grant_unix))
            'prior-tokens
            0
            'prior-requests
            0
            'prior-model-time-ms
            0
            'input-tokens
            100000
            'output-tokens
            100000
            'provider-quota
            15
            'spend-usd
            #f
            'retries
            0
            'arm-time-ms
            60000
            'campaign-time-ms
            10800000))
  (define usage-sequence
    '((6392 30) (6568 27)
                (6685 47)
                (6768 130)
                (7103 95)
                (7238 48)
                (7388 31)
                (7432 56)
                (7528 52)
                (7600 50)
                (7700 50)
                (7800 50)))
  (define out (fresh-path "budget-report.json"))
  (define count (box 0))
  (define ids
    (box (for/list ([i (in-range 5000)])
           (format "loopback-request-~a" i))))
  (define result
    (with-handlers ([exn:fail? (lambda (e) (list 'failed e))])
      (list 'ok
            (call-with-v10311-loopback
             (lambda (endpoint)
               (parameterize ([current-v10311-clock fixed-clock]
                              [current-v10311-ancestry-check pinned-ancestry]
                              [current-campaign-limits exhaustion-limits])
                 (run-v10311-campaign! #:manifest manifest-path
                                       #:authorization auth-path
                                       #:review review-path
                                       #:workspace-root (fresh-path "ws-budget")
                                       #:consumption-record (fresh-path "consume-budget.json")
                                       #:out out
                                       #:simulated? #t
                                       #:rehearsal-endpoint endpoint)))
             #:usage-sequence usage-sequence
             #:count-box count
             #:id-box ids))))
  (check-true (file-exists? out))
  (define evidence (call-with-input-file out read-json))
  (cond
    [(eq? (car result) 'ok)
     (check-equal? (hash-ref evidence 'schema) "q-v10313-campaign-manifest-v2")
     (check-equal? (length (hash-ref evidence 'runs)) 8)
     (define usage (hash-ref (hash-ref evidence 'e3-attribution) 'realised-provider-usage))
     (check-true (<= (+ (hash-ref usage 'off-input) (hash-ref usage 'on-input)) 1760000))
     (check-true (<= (+ (hash-ref usage 'off-requests) (hash-ref usage 'on-requests)) 240))]
    [else
     (check-equal? (hash-ref evidence 'schema) "q-v10311-failure-v1")
     (check-not-false (member (hash-ref (hash-ref evidence 'failure) 'code)
                              '("budget-exhaustion" "adapter-reconciliation")))
     (check-not-false
      (member (hash-ref (hash-ref (hash-ref evidence 'failure) 'detail) 'diagnostic-class #f)
              '("budget-exhaustion" "local-accounting")))
     (check-true (> (unbox count) 0))
     (check-false (regexp-match? #px"(?i:bearer|api[-_]?key|secret|password)"
                                 (with-output-to-string (lambda () (write evidence)))))]))

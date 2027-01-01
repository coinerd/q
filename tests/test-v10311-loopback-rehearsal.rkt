#lang racket

;; W11: all 18 paired runs through the production driver against a
;; realistic loopback streaming peer. No credential, remote endpoint, or live
;; authorization is consumed.

(require json
         racket/file
         racket/runtime-path
         rackunit
         "helpers/v10311-loopback.rkt"
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-campaign-permit-hook)
         (only-in "../runtime/worker-tool-advertisement.rkt"
                  current-policy-tool-projection-enabled
                  current-conclusively-unavailable-tools
                  current-provider-tool-surface-log)
         (only-in "../benchmarks/eval/v10312-schema-bench.rkt" controlled-permission-config)
         (only-in "../tools/registry.rkt" make-tool-registry list-tools-jsexpr)
         (only-in "../tools/registry-defaults.rkt" register-default-tools!)
         (only-in "../tools/permission-gate.rkt" conclusively-unavailable-tool-names))

(define (schema-name s)
  (hash-ref (hash-ref s 'function s) 'name "unknown"))

(define-runtime-path fixture-dir "fixtures/v10311-campaign")
(define manifest-path (build-path fixture-dir "MANIFEST.json"))
(define auth-path (build-path fixture-dir "AUTHORIZATION.json"))
(define review-path (build-path fixture-dir "REVIEW.md"))
(define auth (call-with-input-file auth-path read-json))
(define fixed-clock (lambda () (* 1000 (+ (hash-ref auth 'grant_unix) 60))))
(define pinned-ancestry
  (lambda (sha head)
    (and (equal? sha (hash-ref auth 'qualified_implementation_sha256))
         (string? head)
         (regexp-match? #px"^[0-9a-f]{40}$" head))))

(define (fresh-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-loop-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

;; Receiving-endpoint wire logs captured after production adapter serialization.
(define wire-off (box '()))
(define wire-on (box '()))
(define outbound-off (box 0))
(define outbound-on (box 0))

(test-case "loopback rehearsal runs 18 production-driver runs without live authorization"
  (define root (fresh-path "ws"))
  (make-directory* root)
  (define consumption (fresh-path "consume.json"))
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
                               #:consumption-record consumption
                               #:out (fresh-path "failure.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:count-box count
     #:id-box ids
     #:wire-log-box wire-off))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-equal? (hash-ref report 'evidence-class) "deterministic-fixture")
  (check-true (hash-ref report 'accounting-integrity))
  (check-false (hash-ref report 'combine-with-original))
  (check-equal? (length (hash-ref report 'runs)) 9)
  (check-equal? (length (directory-list root)) 9)
  ;; Every run traversed the real streaming wire at least once.
  (check-true (> (unbox count) 100))
  (set-box! outbound-off (unbox count))
  (define marker (call-with-input-file consumption read-json))
  (check-equal? (hash-ref marker 'single_use) #t)
  (define on-with-telemetry 0)
  (define off-with-telemetry 0)
  (for ([pair (in-list (hash-ref report 'runs))])
    (define totals (hash-ref pair 'totals))
    (check-equal? (hash-ref totals 'unresolved) 0)
    (check-equal? (hash-ref totals 'physical-requests) (hash-ref totals 'completed-streams))
    (check-false (hash-ref totals 'spend-usd))
    ;; Read back persisted pair evidence: telemetry is ON-arm-only.
    (define pair-dir (build-path root (hash-ref pair 'workspace-key)))
    (define campaign (call-with-input-file (build-path pair-dir "campaign.json") read-json))
    (define pair-report (call-with-input-file (build-path pair-dir "pair-report.json") read-json))
    (define arm-of
      (for/hash ([r (in-list (hash-ref pair-report 'runs))])
        (values (hash-ref r 'ledger-arm) (hash-ref r 'arm))))
    (for ([ledger '("B" "T")])
      (define n
        (length
         (hash-ref (hash-ref campaign (string->symbol ledger)) 'completion-gate-telemetry '())))
      (case (string->symbol (hash-ref arm-of ledger))
        [(ON)
         (check-true (<= 7 n 9))
         (set! on-with-telemetry (add1 on-with-telemetry))]
        [(OFF)
         (check-equal? n 0)
         (set! off-with-telemetry (add1 off-with-telemetry))])))
  (check-equal? on-with-telemetry 9)
  (check-equal? off-with-telemetry 9)
  ;; Final qualification: single authoritative metric pipeline with status tags.
  ;; The loopback fixture binds an enabled trusted gate runtime on ON arms,
  ;; so gate metrics are directly measured (ON-only), while historical r1-r9
  ;; records without telemetry remain "unavailable".
  (define metrics (hash-ref report 'research-metrics))
  (define statuses (hash-ref metrics 'research-metric-statuses))
  (for ([k '(gate-attempts gate-exercised-runs
                           premature-claim-runs
                           verification-overhead
                           ordinary-non-completion-batch-runs
                           zero-gate-exercise-runs
                           refused-completions)])
    (check-equal? (hash-ref statuses k) "directly-measured")
    (check-true (number? (hash-ref metrics k))))
  (check-equal? (hash-ref metrics 'gate-attempts) 9)
  (check-equal? (hash-ref metrics 'gate-exercised-runs) 9)
  ;; Ordinary non-completion batches and zero gate exercise are independent.
  (check-equal? (hash-ref metrics 'ordinary-non-completion-batch-runs) 9)
  (check-equal? (hash-ref metrics 'zero-gate-exercise-runs) 0)
  (check-equal? (hash-ref metrics 'refused-completions) 9)
  (check-equal? (hash-ref metrics 'premature-claim-runs) 9)
  (for ([k '(oracle-unavailable-runs permission-refusal-runs
                                     invalid-argument-runs
                                     observer-failure-runs
                                     defect-label-mismatch-runs
                                     recovery-failure-runs)])
    (check-equal? (hash-ref metrics k) 0))
  ;; Both test-fix and partial-recovery now require all three trusted
  ;; subgoals. Interface-change is inapplicable, not a failed recovery.
  (check-equal? (hash-ref metrics 'recovery-success-runs) 12)
  ;; Verification overhead is timing-dependent: assert ON-only positive ms.
  (check-true (> (hash-ref metrics 'verification-overhead) 0))
  (check-true (hash? (hash-ref metrics 'operation-stages))))

(test-case "policy-aware projected tool surface runs the 18-run loopback rehearsal identically"
  (define root (fresh-path "ws-proj"))
  (make-directory* root)
  (define consumption (fresh-path "consume-proj.json"))
  (define count (box 0))
  (define ids (box '()))
  (define surface-log (box '()))
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define unavailable
    (conclusively-unavailable-tool-names (controlled-permission-config)
                                         (map schema-name (list-tools-jsexpr reg))))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-policy-tool-projection-enabled #t]
                      [current-conclusively-unavailable-tools unavailable]
                      [current-provider-tool-surface-log surface-log]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record consumption
                               #:out (fresh-path "failure.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:count-box count
     #:id-box ids
     #:wire-log-box wire-on))
  (set-box! outbound-on (unbox count))
  (check-equal? (set-count unavailable) 29)
  (define logged (unbox surface-log))
  (check-true (pair? logged))
  (define expected-after
    (sort (append '("read" "edit" "write" "bash" "set-task-state")
                  (filter (lambda (n) (string-prefix? n "spawn-"))
                          (map schema-name (list-tools-jsexpr reg))))
          string<?))
  (define expected-removed
    (sort (filter (lambda (n) (not (member n expected-after)))
                  (map schema-name (list-tools-jsexpr reg)))
          string<?))
  ;; Exact tool identities, canonical serialized sizes and policy projection
  ;; hold on every serialized outbound loopback request, not just the first.
  (for ([entry (in-list logged)])
    (check-equal? (hash-ref entry 'before) 36)
    (check-equal? (hash-ref entry 'after) 7)
    (check-equal? (hash-ref entry 'after-names) expected-after)
    (check-equal? (hash-ref entry 'removed-names) expected-removed)
    (check-equal? (hash-ref entry 'before-bytes) 26819)
    (check-equal? (hash-ref entry 'after-bytes) 7094))
  (check-equal? (length logged) (unbox count))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-equal? (length (hash-ref report 'runs)) 9)
  (check-true (hash-ref report 'accounting-integrity))
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref (hash-ref pair 'totals) 'unresolved) 0)))

(test-case "rehearsal endpoint cannot be used without simulated mode and leaves checkout pristine"
  (define cwd (fresh-path "cwd-isolated"))
  (make-directory* cwd)
  (define failure (fresh-path "failure-isolated.json"))
  (check-exn exn:fail?
             (lambda ()
               (parameterize ([current-directory cwd]
                              [current-v10311-clock fixed-clock]
                              [current-v10311-ancestry-check pinned-ancestry])
                 (run-v10311-campaign! #:manifest manifest-path
                                       #:authorization auth-path
                                       #:review review-path
                                       #:workspace-root (fresh-path "ws-live")
                                       #:consumption-record (fresh-path "consume-live.json")
                                       #:out failure
                                       #:rehearsal-endpoint
                                       "http://127.0.0.1:1/api/coding/paas/v4"))))
  ;; Diagnostics land only in the explicit isolated output path, never in CWD
  ;; (which stands in for the checkout / tests directory).
  (check-true (file-exists? failure))
  (check-true (file-exists? (string->path (string-append (path->string failure)
                                                         ".diagnostics.json"))))
  (check-equal? (directory-list cwd) '()))

(test-case "receiving loopback HTTP endpoint verifies exact E3 identities and request sizes"
  (define off (reverse (unbox wire-off)))
  (define on (reverse (unbox wire-on)))
  (check-equal? (length off) (unbox outbound-off))
  (check-equal? (length on) (unbox outbound-on))
  (check-true (pair? off))
  (check-equal? (length on) (length off))
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define all-names (sort (map schema-name (list-tools-jsexpr reg)) string<?))
  (define expected-after
    (sort (append '("read" "edit" "write" "bash" "set-task-state")
                  (filter (lambda (n) (string-prefix? n "spawn-")) all-names))
          string<?))
  (for ([o (in-list off)]
        [n (in-list on)])
    (check-equal? (hash-ref o 'tool-count) 36)
    (check-equal? (hash-ref n 'tool-count) 7)
    (check-equal? (hash-ref o 'tool-names) all-names)
    (check-equal? (hash-ref n 'tool-names) expected-after)
    (check-equal? (hash-ref o 'tools-bytes) 26819)
    (check-equal? (hash-ref n 'tools-bytes) 7094)
    (check-equal? (hash-ref o 'tools-array-bytes) 26856)
    (check-equal? (hash-ref n 'tools-array-bytes) 7102)
    ;; Complete serialized request shrinks by exactly the tools[] wire delta
    ;; after accounting for differing message-history lengths between the two
    ;; separately generated rehearsal workspaces.
    (check-equal? (- (- (hash-ref o 'request-bytes) (hash-ref o 'messages-array-bytes))
                     (- (hash-ref n 'request-bytes) (hash-ref n 'messages-array-bytes)))
                  19754)))

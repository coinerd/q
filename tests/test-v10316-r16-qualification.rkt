#lang racket

;; @covers benchmarks/eval/v10315-evidence-audit.rkt
;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @speed fast
;; @suite default
;; @boundary integration
;; @timeout 1800

;; Offline qualification of the proposed r16 allocation: 125000 tokens per run,
;; unchanged 1760000 cumulative ceiling, unchanged conservative serialized-byte
;; admission and every other safeguard. No live request, no marker consumption.

(require rackunit
         racket/file
         json
         (only-in "../util/json/checksum.rkt" sha256-file)
         (only-in "../benchmarks/eval/v10315-evidence-audit.rkt"
                  r16-allocation-replay
                  candidate-admission-rule-replay
                  trusted-gate-availability)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  remaining-quota?
                  budget-exhaustion-continuable?
                  current-v10311-clock
                  current-v10311-ancestry-check)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  current-campaign-monotonic-ms
                  current-campaign-wall-ms)
         (only-in "../benchmarks/eval/campaign-timing.rkt" current-campaign-local-delay-hook)
         (only-in "helpers/v10311-loopback.rkt" call-with-v10311-loopback))

(define repo (simplify-path (build-path (current-directory) "..")))
(define fixture (build-path repo "tests/fixtures/v10315-audit"))
(define ledgers (build-path fixture "LEDGERS"))
(define r16-manifest (call-with-input-file (build-path fixture "MANIFEST.json") read-json))
(define auth-fixture
  (call-with-input-file (build-path repo "tests/fixtures/v10313-campaign/AUTHORIZATION.json")
                        read-json))

(test-case "r16 allocation admits all 109 retained measurements and all three rejected sizes"
  (define rejected
    (hash-ref (call-with-input-file (build-path fixture "R16-REJECTIONS.json") read-json)
              'rejected-wire-bytes))
  (define replay (r16-allocation-replay ledgers #:rejected-sizes rejected))
  (check-equal? (hash-ref replay 'per-run-tokens) 125000)
  (check-equal? (hash-ref replay 'total-tokens) 1760000)
  (check-equal? (hash-ref replay 'measured-requests) 109)
  (check-equal? (hash-ref replay 'measured-admitted) 109)
  (check-equal? (hash-ref replay 'measured-refusals) 0)
  (check-equal? (hash-ref replay 'rejected-admitted) 3)
  (check-equal? (hash-ref replay 'per-send-output-tokens) 3333)
  (check-true (hash-ref replay 'cumulative-stricter-than-sum-of-runs?))
  (check-equal? (hash-ref replay 'verdict) "admit-all-measured-and-rejected")
  ;; No empirical estimate replaces conservative serialized-byte admission.
  (define rules (candidate-admission-rule-replay ledgers))
  (define bytes4
    (first (filter (lambda (r) (equal? (hash-ref r 'rule) "bytes-over-4-estimate"))
                   (hash-ref rules 'rules))))
  (check-equal? (hash-ref bytes4 'verdict) "reject-underreserve"))

(test-case "cumulative 1760000 ceiling stops fail-closed under 125000 per-run allocation"
  (define ceiling (hash-ref r16-manifest 'ceilings))
  (define (state-with tokens)
    (hasheq 'attempts
            (list (hasheq 'arm
                          "OFF"
                          'purpose
                          "task"
                          'actual
                          #f
                          'reserved
                          (list tokens 0)
                          'identity-disposition
                          "match"
                          'diagnostic-class
                          #f
                          'start-ms
                          0
                          'end-ms
                          1000))))
  (define sixteen-runs-at-110000
    (for/list ([i (in-range 16)])
      (state-with 110000)))
  (check-false (remaining-quota? sixteen-runs-at-110000 ceiling 0))
  (check-false (budget-exhaustion-continuable? #t #t #f))
  (check-true (budget-exhaustion-continuable? #t #t #t))
  ;; One token below cumulative exhaustion still leaves quota.
  (define almost-exhaustion (cons (state-with 109999) (rest sixteen-runs-at-110000)))
  (check-true (remaining-quota? almost-exhaustion ceiling 0)))

(test-case "trusted-gate non-exercise is directly measured, not forced or inferred"
  (define report (call-with-input-file (build-path fixture "REPORT.json") read-json))
  (define gate (trusted-gate-availability report))
  (check-equal? (hash-ref gate 'status) "unavailable")
  (check-equal? (hash-ref gate 'telemetry-events) 48)
  (check-equal? (hash-ref gate 'gate-enabled-events) 48)
  (check-equal? (hash-ref gate 'task-complete-call-events) 0)
  (check-equal? (hash-ref gate 'evidence-produced-events) 0)
  (check-true (string-contains? (hash-ref gate 'reason) "non-exercise directly measured")))

(test-case "complete 16-run offline rehearsal under exact r16 ceilings"
  (define dir (make-temporary-file "q-v10316-r16~a" 'directory))
  (file-or-directory-permissions dir #o700)
  (define ws (build-path dir "ws"))
  (make-directory* ws)
  (file-or-directory-permissions ws #o700)
  (define m
    (hash-set* r16-manifest
               'timing_version
               2
               'ceilings
               (hash-set (hash-ref r16-manifest 'ceilings) 'per_run_tokens 125000)))
  (define mp (build-path dir "MANIFEST.json"))
  (call-with-output-file mp (lambda (o) (write-json m o)) #:exists 'truncate/replace)
  (define manifest-sha (sha256-file mp))
  (define rp (build-path dir "REVIEW.md"))
  (call-with-output-file
   rp
   (lambda (o) (display (format "Decision: APPROVED\nManifest SHA-256: ~a\n" manifest-sha) o))
   #:exists 'truncate/replace)
  (define review-sha (sha256-file rp))
  (define a
    (hash-set* auth-fixture
               'manifest_sha256
               manifest-sha
               'review
               (hash-set (hash-ref auth-fixture 'review) 'review_sha256 review-sha)
               'net_ceilings
               (hash-set (hash-ref auth-fixture 'net_ceilings) 'per_run_tokens 125000)))
  (define ap (build-path dir "AUTHORIZATION.json"))
  (call-with-output-file ap (lambda (o) (write-json a o)) #:exists 'truncate/replace)
  (define start-clock 1798200060)
  (define clock-box (box start-clock))
  (define (clock-now)
    (exact->inexact (* 1000 (unbox clock-box))))
  (define (advance! ms)
    (set-box! clock-box (+ (unbox clock-box) (/ ms 1000))))
  (define ids (box '()))
  (define out (build-path dir "report.json"))
  (define report
    (parameterize ([current-v10311-clock clock-now]
                   [current-v10311-ancestry-check
                    (lambda (sha head)
                      (and (equal? sha (hash-ref a 'qualified_implementation_sha256))
                           (string? head)
                           (regexp-match? #px"^[0-9a-f]{40}$" head)))]
                   [current-campaign-monotonic-ms clock-now]
                   [current-campaign-wall-ms clock-now]
                   [current-campaign-local-delay-hook (lambda (_phase) (advance! 12000))])
      (call-with-v10311-loopback (lambda (endpoint)
                                   (run-v10311-campaign! #:manifest mp
                                                         #:authorization ap
                                                         #:review rp
                                                         #:workspace-root ws
                                                         #:consumption-record
                                                         (build-path dir "consume.json")
                                                         #:out out
                                                         #:simulated? #t
                                                         #:rehearsal-endpoint endpoint))
                                 #:id-box ids)))
  (check-equal? (hash-ref report 'run-count) 16)
  (check-equal? (hash-ref report 'pair-count) 8)
  (check-equal? (hash-ref (hash-ref report 'summary) 'complete-pairs) 8)
  (check-true (hash-ref report 'accounting-integrity))
  (check-equal? (hash-ref (hash-ref report 'ceilings) 'per_run_tokens) 125000)
  (check-equal? (hash-ref (hash-ref report 'ceilings) 'total_tokens) 1760000)
  (check-equal? (hash-ref (hash-ref report 'ceilings) 'per_send_output_tokens) 3333)
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref pair 'status) "complete"))
  (delete-directory/files dir))

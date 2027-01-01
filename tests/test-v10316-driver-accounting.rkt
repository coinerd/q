#lang racket

;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @covers benchmarks/eval/v10315-evidence-audit.rkt
;; @speed fast
;; @suite default
;; @boundary integration
;; @timeout 1800

(require rackunit
         json
         "helpers/v10311-loopback.rkt"
         (only-in "../util/json/checksum.rkt" sha256-file)
         (only-in "../benchmarks/eval/v10315-evidence-audit.rkt" r16-allocation-replay)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" campaign-state)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check))

(define (load-json p)
  (call-with-input-file p read-json))
(define (save-json p v)
  (call-with-output-file p (lambda (o) (write-json v o))))

;; Use only disposable fixture grants and the local SSE peer. Lowering total in
;; boundary cases simulates the remaining allocation at the start of a late pair.
(define (run-driver check-result #:total [total 1760000] #:faults [faults (hasheq)])
  (define dir (make-temporary-file "q-r16-driver~a" 'directory))
  (define ws (build-path dir "ws"))
  (make-directory ws)
  (file-or-directory-permissions ws #o700)
  (define m (load-json "fixtures/v10315-audit/MANIFEST.json"))
  (define a (load-json "fixtures/v10313-campaign/AUTHORIZATION.json"))
  (define limits (hash-set* (hash-ref m 'ceilings) 'per_run_tokens 125000 'total_tokens total))
  (define mp (build-path dir "MANIFEST.json"))
  (define ap (build-path dir "AUTHORIZATION.json"))
  (define rp (build-path dir "REVIEW.md"))
  (define out (build-path dir "report.json"))
  (save-json mp (hash-set m 'ceilings limits))
  (call-with-output-file rp
                         (lambda (o)
                           (fprintf o "Decision: APPROVED\nManifest SHA-256: ~a\n" (sha256-file mp))))
  (save-json ap
             (hash-set* a
                        'manifest_sha256
                        (sha256-file mp)
                        'review
                        (hash-set (hash-ref a 'review) 'review_sha256 (sha256-file rp))
                        'net_ceilings
                        limits))
  (define root (build-path ws (hash-ref (first (hash-ref m 'runs)) 'workspace_key)))
  (define ids (box '()))
  (dynamic-wind void
                (lambda ()
                  (define result
                    (with-handlers ([exn:fail? (lambda (e)
                                                 (if (file-exists? out)
                                                     (load-json out)
                                                     (raise e)))])
                      (parameterize ([current-v10311-clock (lambda () 1798200060000.0)]
                                     [current-v10311-ancestry-check
                                      (lambda (sha _head)
                                        (equal? sha (hash-ref a 'qualified_implementation_sha256)))])
                        (call-with-v10311-loopback
                         (lambda (endpoint)
                           (run-v10311-campaign! #:manifest mp
                                                 #:authorization ap
                                                 #:review rp
                                                 #:workspace-root ws
                                                 #:out out
                                                 #:simulated? #t
                                                 #:consumption-record
                                                 (build-path dir "fixture-only.json")
                                                 #:rehearsal-endpoint endpoint))
                         #:wire-log-box ids
                         #:faults faults
                         ;; B settles once, then its next wire body cannot fit into 1,617.
                         #:usage-sequence '((120000 50) (120 20))))))
                  (check-result result (campaign-state root) root (unbox ids)))
                (lambda () (delete-directory/files dir))))

(test-case "isolated record-level exhaustion is checkpointed and independent pairs finish"
  (run-driver (lambda (report state root ids)
                (check-equal? (hash-ref (hash-ref state 'B) 'admission-outcome) "budget-exhaustion")
                (check-equal? (hash-ref (hash-ref state 'T) 'admission-outcome) "complete")
                (define first-pair (load-json (build-path root "pair-report.json")))
                (check-equal? (hash-ref first-pair 'status) "incomplete")
                (check-equal? (hash-ref first-pair 'diagnostic-class) "budget-exhaustion")
                (check-true (hash-ref first-pair 'accounting-conclusive?))
                (check-false (hash-ref first-pair 'stop-reason))
                (check-true (hash-ref report 'accounting-integrity))
                (define summary (hash-ref report 'summary))
                (check-equal? (hash-ref summary 'complete-pairs) 7)
                (check-equal? (hash-ref summary 'incomplete-pairs) 1)
                (check-equal? (hash-ref summary 'budget-exhaustion-count) 1)
                (check-equal? (hash-ref summary 'transport-failure-count) 0))))

(test-case "second-arm protocol fault outranks first-arm rejection even with a tight cumulative reservation"
  (run-driver (lambda (report state root ids)
                (check-equal? (length ids) 2)
                (define rows (hash-ref state 'attempts))
                (check-equal? (map (lambda (r) (hash-ref r 'arm)) rows) '("B" "T"))
                (check-equal? (hash-ref (second rows) 'reserved) (list (- 165000 120050 3333) 3333))
                (check-false (hash-ref (second rows) 'actual))
                (define ctx (hash-ref report 'context))
                (check-equal? (hash-ref ctx 'ledger-arm) "T")
                (check-equal? (hash-ref ctx 'continuation) "stop")
                (check-not-equal? (hash-ref ctx 'diagnostic-class) "budget-exhaustion")
                (check-equal? (hash-ref (load-json (build-path root "campaign-progress.json"))
                                        'budget-exhaustion-count)
                              0))
              #:total 165000
              #:faults (hasheq 2 'malformed)))

(test-case "insufficient second-arm wire authority rejects locally, not during reservation"
  (run-driver (lambda (report state root ids)
                (check-equal? (length ids) 1)
                (check-equal? (length (hash-ref state 'attempts)) 1)
                (define rejections (hash-ref state 'admission-rejections))
                (check-equal? (map (lambda (r) (hash-ref r 'arm)) rejections) '("B" "T"))
                (check-equal? (hash-ref (second rejections) 'bound) (- 125000 120050 3333))
                (check-equal? (hash-ref (hash-ref report 'context) 'continuation) "stop"))
              #:total 125000))

(test-case "replay uses per-run output capacity and carries consumption across arms"
  (define dir (make-temporary-file "q-r16-replay~a" 'directory))
  (define (row arm i wire usage)
    (hasheq 'arm arm 'logical i 'wire-bytes wire 'actual usage))
  (save-json (build-path dir "V10313-TEST.json")
             (hasheq 'attempts
                     (list (row "B" 1 8000 '(6000 3000))
                           (row "B" 2 9000 '(6000 2000))
                           (row "B" 3 108000 '(1000 100))
                           (row "T" 1 106000 '(1000 100)))))
  ;; B3: 125000 - 17000 - 3333 = 104667; T1: 125000 - 17000 - 3333 too.
  (define replay (r16-allocation-replay dir #:total-tokens 125000 #:rejected-sizes '(104667 104668)))
  (check-equal? (hash-ref replay 'measured-admitted) 2)
  (check-equal? (hash-ref replay 'rejected-admitted) 1)
  (delete-directory/files dir))

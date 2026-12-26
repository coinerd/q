#lang racket

;; W6 driver qualification. The live campaign path is never taken:
;; every test uses the deterministic fixture and a non-consuming rehearsal.

(require json
         racket/file
         racket/runtime-path
         rackunit
         "../benchmarks/eval/v10311-driver.rkt"
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  current-v10311-ancestry-check
                  live-reconciliation-extras
                  v10311-verify-settings)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" initialize-campaign!)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  controlled-config-ceilings
                  controlled-ceilings-spend-usd
                  controlled-ceilings-input-tokens
                  controlled-ceilings-output-tokens
                  controlled-ceilings-provider-quota
                  controlled-ceilings-retries
                  controlled-ceilings-wall-ms))

(define-runtime-path fixture-dir "fixtures/v10311-campaign")
(define manifest-path (build-path fixture-dir "MANIFEST.json"))
(define auth-path (build-path fixture-dir "AUTHORIZATION.json"))
(define review-path (build-path fixture-dir "REVIEW.md"))

(define (read-json-file p)
  (call-with-input-file p read-json))
(define auth-fixture (read-json-file auth-path))
(define fixed-clock (lambda () (* 1000 (+ (hash-ref auth-fixture 'grant_unix) 60))))

;; Rehearsals run in shallow CI checkouts, where the qualified parent commit is
;; not present as a git object. Use a pinned ancestry oracle for the fixture and
;; leave the production default (git merge-base) unchanged.
(define fixture-ancestry-check
  (lambda (sha head)
    (and (equal? sha (hash-ref auth-fixture 'qualified_implementation_sha256))
         (string? head)
         (regexp-match? #px"^[0-9a-f]{40}$" head))))

(define (temp-root)
  (define p (build-path (find-system-path 'temp-dir) (format "q-v10311-ws-~a" (random 1000000000))))
  (make-directory* p)
  p)

(define (temp-consumption)
  (define p
    (build-path (find-system-path 'temp-dir) (format "q-v10311-consume-~a.json" (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (temp-failure)
  (define dir
    (build-path (find-system-path 'temp-dir) (format "q-v10311-failure-~a" (random 1000000000))))
  (make-directory* dir)
  (build-path dir "v10311-failure.json"))

(define (run-fixture-campaign #:root [root (temp-root)]
                              #:consumption [consumption (temp-consumption)]
                              #:manifest [manifest manifest-path]
                              #:clock [clock fixed-clock]
                              #:out [out (temp-failure)]
                              #:simulated? [simulated? #t])
  (parameterize ([current-v10311-clock clock]
                 [current-v10311-ancestry-check fixture-ancestry-check])
    (run-v10311-campaign! #:manifest manifest
                          #:authorization auth-path
                          #:review review-path
                          #:workspace-root root
                          #:consumption-record consumption
                          #:out out
                          #:simulated? simulated?)))

(define (tampered-manifest)
  (define m (read-json-file manifest-path))
  (define b (hash-ref m 'backend))
  (define bad (hash-set b 'model "glm-5.3"))
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-bad-manifest-~a.json" (random 1000000000))))
  (call-with-output-file p
                         (lambda (out) (write-json (hash-set m 'backend bad) out))
                         #:exists 'truncate/replace)
  p)

(test-case "v10311 manifest validation accepts the immutable fixture"
  (check-true (hash? (validate-v10311-manifest! (read-json-file manifest-path)))))

(test-case "v10311 manifest validation refuses a substituted model"
  (define bad (tampered-manifest))
  (check-exn exn:fail? (lambda () (validate-v10311-manifest! (read-json-file bad))))
  (delete-file bad))

(test-case "v10311 expired authorization fails before consumption"
  (define consumption (temp-consumption))
  (define root (temp-root))
  (define expired (lambda () (* 1000 (+ (hash-ref auth-fixture 'expiry_unix) 60))))
  (check-exn exn:fail?
             (lambda () (run-fixture-campaign #:root root #:consumption consumption #:clock expired)))
  (check-false (file-exists? consumption))
  (check-equal? (directory-list root) '()))

(test-case "v10311 refuses a workspace root inside the checkout"
  (define inside (build-path (current-directory) (format ".tmp-v10311-~a" (random 1000000))))
  (define consumption (temp-consumption))
  (check-exn exn:fail? (lambda () (run-fixture-campaign #:root inside #:consumption consumption)))
  (check-false (file-exists? consumption))
  (when (directory-exists? inside)
    (delete-directory inside)))

(test-case "v10311 rehearsal runs all 18 isolated paired runs without provider use"
  (define root (temp-root))
  (define consumption (temp-consumption))
  (define report (run-fixture-campaign #:root root #:consumption consumption))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-equal? (hash-ref report 'evidence-class) "deterministic-fixture")
  (check-equal? (length (hash-ref report 'runs)) 9)
  (check-true (hash-ref report 'accounting-integrity))
  (check-false (hash-ref report 'combine-with-original))
  (check-equal? (length (directory-list root)) 9)
  (define marker (call-with-input-file consumption read-json))
  (check-equal? (hash-ref marker 'single_use) #t)
  (check-equal? (hash-ref marker 'manifest_sha256) (hash-ref report 'manifest-sha256))
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (length (hash-ref pair 'runs)) 2)
    (check-equal? (length (remove-duplicates (map (lambda (r) (hash-ref r 'arm))
                                                  (hash-ref pair 'runs))))
                  2)
    (check-equal? (hash-ref (hash-ref pair 'totals) 'unresolved) 0)))

(test-case "v10311 consumption marker is single use"
  (define consumption (temp-consumption))
  (run-fixture-campaign #:consumption consumption)
  (check-exn exn:fail? (lambda () (run-fixture-campaign #:consumption consumption))))

(test-case "v10311 live reconciliation extras come from the campaign ledger"
  (define root (temp-root))
  (file-or-directory-permissions root #o700)
  (initialize-campaign! root)
  (define extras (live-reconciliation-extras root 'B))
  (check-equal? (hash-ref extras 'completed-streams) 0)
  (check-equal? (hash-ref extras 'observed-input) 0)
  (check-equal? (hash-ref extras 'observed-output) 0))

(test-case "v10311 live settings carry the manifest thinking and effort pins"
  (define settings (v10311-verify-settings (hash-ref (read-json-file manifest-path) 'backend)))
  (check-equal? settings (hasheq 'thinking (hasheq 'type "enabled") 'reasoning-effort "low")))

(test-case "v10311 subscription config performs no monetary calculation but keeps hard ceilings"
  (define ceilings (controlled-config-ceilings (make-v10311-cfg 'controlled-real-model)))
  (check-false (controlled-ceilings-spend-usd ceilings))
  (check-equal? (controlled-ceilings-input-tokens ceilings) 100000)
  (check-equal? (controlled-ceilings-output-tokens ceilings) 100000)
  (check-equal? (controlled-ceilings-provider-quota ceilings) 15)
  (check-equal? (controlled-ceilings-retries ceilings) 0)
  (check-equal? (controlled-ceilings-wall-ms ceilings) 60000)
  (define c (hash-ref (read-json-file manifest-path) 'ceilings))
  (define limits (v10311-manifest-limits c '() 0 0))
  (check-false (hash-ref limits 'spend-usd))
  (check-false (hash-ref limits 'monetary-calculation?))
  (check-equal? (hash-ref limits 'total-tokens) 1800000)
  (check-equal? (hash-ref limits 'total-requests) 270)
  (check-equal? (hash-ref limits 'arm-time-ms) 60000))

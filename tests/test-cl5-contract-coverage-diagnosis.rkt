#lang racket

(require json
         rackunit
         racket/file
         racket/list
         racket/runtime-path
         racket/string
         "../scripts/cl5/contract-coverage-diagnosis.rkt"
         "../scripts/cl5/contract-escalation.rkt")

(define-runtime-path repo-root "..")
(define diagnosis-path
  (build-path repo-root "docs" "reports" "CL5-CONTRACT-COVERAGE-GAP-DIAGNOSIS.json"))
(define report-path (build-path repo-root "docs" "reports" "CL5-CONTRACT-COVERAGE-GAP-DIAGNOSIS.md"))
(define workload-path (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-WORKLOAD.json"))
(define result-path (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-RESULT.json"))
(define diagnosis (call-with-input-file diagnosis-path read-json))
(define workload (call-with-input-file workload-path read-json))
(define result (call-with-input-file result-path read-json))
(define report (file->string report-path))
(define historical-registry
  (filter (lambda (e) (not (equal? (hash-ref e 'module) "extensions/gsd/delivery-outcome.rkt")))
          default-registry))

(define (contains? text needle)
  (let loop ([i 0])
    (cond
      [(> i (- (string-length text) (string-length needle))) #f]
      [(string=? (substring text i (+ i (string-length needle))) needle) #t]
      [else (loop (add1 i))])))

(define (module-record case-id module)
  (define c
    (for/first ([c (in-list (hash-ref diagnosis 'cases))]
                #:when (equal? (hash-ref c 'id) case-id))
      c))
  (for/first ([m (in-list (hash-ref c 'modules))]
              #:when (equal? (hash-ref m 'module) module))
    m))

(test-case "diagnosis is regenerable and stays aligned with frozen evidence"
  (check-equal? (hash-ref diagnosis 'schema) "cl5-contract-coverage-diagnosis/1")
  (check-equal? (hash-ref diagnosis 'revision) "6690a3c76cff250e7ca9a97eedfaf436b60c7872")
  (check-equal? (map (lambda (c) (hash-ref c 'id)) (hash-ref diagnosis 'cases))
                (map (lambda (c) (hash-ref c 'id)) (hash-ref workload 'cases)))
  (check-equal? (map (lambda (c) (hash-ref c 'id)) (hash-ref diagnosis 'cases))
                (map (lambda (c) (hash-ref c 'case)) (hash-ref result 'pairs)))
  (check-equal? (diagnose-workload repo-root workload #:registry historical-registry)
                (hash-ref diagnosis 'cases)))

(test-case "diagnosis separates metadata gaps from global coupling"
  (define d5 (module-record "d5" "extensions/gsd/wave-status.rkt"))
  (check-true (hash-ref d5 'in_registry))
  (check-equal? (hash-ref d5 'fan_in) 8)
  (check-equal? (map (lambda (e) (hash-ref e 'code)) (hash-ref d5 'escalations))
                '("no-consumer-detector"))
  (check-false (for/or ([c (in-list (hash-ref diagnosis 'cases))])
                 (for/or ([m (in-list (hash-ref c 'modules))]
                          #:when (equal? (hash-ref m 'module) "extensions/gsd/projection-kernel.rkt"))
                   #t))))

(test-case "unmapped cases retain their declared detectors and admission facts"
  (define scratch (module-record "5a6dd759" "tools/scratch.rkt"))
  (check-false (hash-ref scratch 'in_registry))
  (check-equal? (hash-ref scratch 'fan_in) 8)
  (check-equal? (hash-ref scratch 'declared_detectors) '())
  (check-equal? (sort (map (lambda (e) (hash-ref e 'code)) (hash-ref scratch 'escalations)) string<?)
                '("no-required-tests" "unmapped-contract"))
  (define outcome (module-record "f264b06d" "extensions/gsd/delivery-outcome.rkt"))
  (check-equal? (length (hash-ref outcome 'declared_detectors)) 1)
  (define detector (first (hash-ref outcome 'declared_detectors)))
  (check-equal? (hash-ref detector 'test) "tests/test-gsd-delivery-stop-decision.rkt")
  (check-true (hash-ref detector 'audited_owner))
  (check-equal? (hash-ref detector 'admission) "admitted"))

(test-case "no dynamic dependency calls were observed in frozen modules"
  (for* ([c (in-list (hash-ref diagnosis 'cases))]
         [m (in-list (hash-ref c 'modules))])
    (check-equal? (hash-ref m 'dynamic_markers) '())))

(test-case "report is diagnostic only and does not authorize repairs"
  (for ([needle (in-list '("diagnosis only"
                           "No contract declaration, test, selector, scheduler, CI policy or run was"
                           "Declared detectors are candidates, not proof of detection"
                           "Not candidates for a metadata-only repair"
                           "W3.3 mutation execution remains held"))])
    (check-true (contains? report needle) needle))
  (check-false (contains? report "authorized to add"))
  (check-false (contains? report "40 % improvement")))

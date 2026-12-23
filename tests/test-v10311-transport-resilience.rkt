#lang racket

;; v1.03.11 W13: deterministic diagnosis, bounded redacted diagnostics and
;; resilient 18-run offline rehearsals with early/intermediate/late isolated
;; transport failures. No credential, remote endpoint or live authorization is
;; used.

(require json
         racket/file
         racket/runtime-path
         rackunit
         "helpers/v10311-loopback.rkt"
         (only-in "../llm/openai-compatible.rkt"
                  exn:fail:q-local-protocol
                  exn:fail:q-local-protocol?
                  exn:fail:q-local-protocol-diagnostic-class
                  openai-wrap-stream-error)
         (only-in "../llm/provider-errors.rkt" provider-error)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  transport-diagnostic-class
                  transport-diagnostic-origin
                  transport-failure-stage
                  current-campaign-permit-hook)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  failure-classification
                  failure-stage
                  current-v10311-clock
                  current-v10311-ancestry-check
                  V10311-CONTINUATION-POLICY))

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
                (format "q-v10311-w13-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (run-rehearsal #:faults [faults (hasheq)] #:count-box [count (box 0)] #:out [out-path #f])
  (define root (fresh-path "ws"))
  (make-directory* root)
  (define consumption (fresh-path "consume.json"))
  (define ids (box '()))
  (define result
    (call-with-v10311-loopback
     (lambda (endpoint)
       (with-handlers ([exn:fail? (lambda (e) (list 'failed e))])
         (list 'ok
               (parameterize ([current-v10311-clock fixed-clock]
                              [current-v10311-ancestry-check pinned-ancestry]
                              [current-campaign-permit-hook
                               (lambda (id) (set-box! ids (append (unbox ids) (list id))))])
                 (run-v10311-campaign! #:manifest manifest-path
                                       #:authorization auth-path
                                       #:review review-path
                                       #:workspace-root root
                                       #:consumption-record consumption
                                       #:out out-path
                                       #:simulated? #t
                                       #:rehearsal-endpoint endpoint)))))
     #:faults faults
     #:count-box count
     #:id-box ids))
  (values root consumption result (unbox count)))

(define baseline-count #f)

(test-case "typed local protocol failures never masquerade as provider-network"
  (for ([cls (in-list '(normalization parse validation status timeout accounting))])
    (define e
      (exn:fail:q-local-protocol "redacted local failure"
                                 (current-continuation-marks)
                                 cls
                                 'openai-stream))
    (check-equal? (transport-diagnostic-class e) (string-append "local-" (symbol->string cls)))
    (check-equal? (transport-diagnostic-origin e) "openai-stream")
    (check-equal? (transport-failure-stage e) (string-append "local-" (symbol->string cls)))
    (check-equal? (failure-stage e) (string-append "local-" (symbol->string cls)))
    (check-equal? (hash-ref (hash-ref (failure-classification e (hasheq)) 'detail) 'diagnostic-class)
                  (string-append "local-" (symbol->string cls))))
  (define net (provider-error "Stream read error" (current-continuation-marks) (hash) 'network #f))
  (check-equal? (transport-diagnostic-class net) "genuine-transport")
  (check-equal? (transport-failure-stage net) "provider-network")
  (check-equal? (failure-stage net) "provider-network")
  ;; Regression for r6: a local fixture/text message containing "incomplete"
  ;; must not be classified as a genuine provider-network failure.
  (define local-msg (exn:fail "fixture: incomplete evidence" (current-continuation-marks)))
  (check-not-equal? (failure-stage local-msg) "provider-network")
  (check-not-equal? (transport-diagnostic-class local-msg) "genuine-transport")
  (check-equal? (transport-diagnostic-origin local-msg) "campaign-local")
  (define typed
    (exn:fail:q-local-protocol "redacted validation failure"
                               (current-continuation-marks)
                               'validation
                               'openai-stream))
  (define preserved
    (with-handlers ([exn:fail:q-local-protocol? values])
      (openai-wrap-stream-error typed)))
  (check-equal? (exn:fail:q-local-protocol-diagnostic-class preserved) 'validation)
  (check-equal? (hash-ref V10311-CONTINUATION-POLICY 'no-retries) #t)
  (check-equal? (hash-ref V10311-CONTINUATION-POLICY 'no-replacement-runs) #t))

(test-case "clean 18-run rehearsal establishes physical request baseline"
  (define-values (root consumption result count) (run-rehearsal))
  (check-equal? (car result) 'ok)
  (define report (cadr result))
  (check-equal? (hash-ref report 'status) "completed")
  (check-equal? (hash-ref (hash-ref report 'summary) 'complete-pairs) 9)
  (check-equal? (hash-ref (hash-ref report 'summary) 'incomplete-pairs) 0)
  (check-true (hash-ref report 'accounting-integrity))
  (check-true (> count 100))
  (set! baseline-count count))

(define (check-isolated-rehearsal position label)
  (unless baseline-count
    (define-values (_root _consumption result count) (run-rehearsal))
    (check-equal? (car result) 'ok)
    (set! baseline-count count))
  (define fault-at
    (case position
      [(early) 1]
      [(intermediate) (quotient baseline-count 2)]
      [(late) (quotient (* baseline-count 8) 9)]))
  (define out (fresh-path (format "fail-~a.json" label)))
  (define-values (root consumption result count)
    (run-rehearsal #:faults (hasheq fault-at 'http-500) #:out out))
  (check-equal? (car result) 'ok)
  (define report (cadr result))
  (check-equal? (hash-ref report 'status) "partial")
  (define summary (hash-ref report 'summary))
  (check-equal? (hash-ref summary 'complete-pairs) 8)
  (check-equal? (hash-ref summary 'incomplete-pairs) 1)
  (check-equal? (hash-ref summary 'transport-failure-count) 1)
  (check-true (hash-ref report 'accounting-integrity))
  ;; No hidden retries or replacement runs are recorded in the campaign ledger.
  (for ([r (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref (hash-ref r 'totals) 'retries) 0))
  (check-equal? (length (hash-ref report 'runs)) 9)
  (define incomplete
    (filter (lambda (r) (equal? (hash-ref r 'status) "incomplete")) (hash-ref report 'runs)))
  (check-equal? (length incomplete) 1)
  (check-equal? (hash-ref (first incomplete) 'diagnostic-class) "provider-response")
  (check-true (hash-ref (first incomplete) 'accounting-conclusive?))
  ;; Durable campaign.json evidence is preserved even without ledger.jsonl.
  (define pair-root (build-path root (hash-ref (first incomplete) 'workspace-key)))
  (define ledger (call-with-input-file (build-path pair-root "campaign.json") read-json))
  (check-true (> (length (hash-ref ledger 'attempts '())) 0))
  (define totals (hash-ref (first incomplete) 'totals))
  (check-equal? (hash-ref totals 'unsettled) 0)
  (check-true (>= (hash-ref totals 'settled-failures) 1))
  (check-equal? (hash-ref totals 'observed-input) (hash-ref totals 'measured-input))
  (check-equal? (hash-ref totals 'observed-output) (hash-ref totals 'measured-output))
  (check-false (hash-ref totals 'spend-usd))
  (define progress
    (call-with-input-file (build-path root "V10311-INTERFACE_CHANGE-R1" "campaign-progress.json")
                          read-json))
  (check-equal? (hash-ref progress 'complete-pairs) 8)
  (check-equal? (hash-ref progress 'incomplete-pairs) 1))

(test-case "isolated early transport failure continues remaining pairs"
  (check-isolated-rehearsal 'early "early"))

(test-case "isolated intermediate transport failure continues remaining pairs"
  (check-isolated-rehearsal 'intermediate "intermediate"))

(test-case "isolated late transport failure continues final pair"
  (check-isolated-rehearsal 'late "late"))

(test-case "consecutive transport failures stop fail-closed with redacted durable evidence"
  (define out (fresh-path "fail-systemic.json"))
  (define-values (root consumption result count)
    (run-rehearsal #:faults (hasheq 1 'http-500 2 'http-500) #:out out))
  (check-equal? (car result) 'failed)
  (check-true (file-exists? out))
  (define failure (call-with-input-file out read-json))
  (check-equal? (hash-ref failure 'status) "failed")
  (check-equal? (hash-ref failure 'schema) "q-v10311-failure-v1")
  (define f (hash-ref failure 'failure))
  (define detail (hash-ref f 'detail))
  (check-equal? (hash-ref detail 'diagnostic-class) "provider-response")
  (check-equal? (hash-ref detail 'stop-reason) "systemic-infrastructure")
  (check-equal? (hash-ref detail 'continuation) "stop")
  (check-true (hash-ref (hash-ref failure 'ledger) 'available?))
  (check-true (> (length (hash-ref (hash-ref failure 'ledger) 'rows)) 0)))

#lang racket

;; @covers benchmarks/eval/coding.rkt
;; @covers benchmarks/eval/real-provider.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require rackunit
         "../benchmarks/eval/coding.rkt"
         "../benchmarks/eval/real-provider.rkt"
         (submod "../benchmarks/eval/real-provider.rkt" test-support)
         (only-in "../benchmarks/mission/missions.rkt" mission-spec-script)
         (only-in "../benchmarks/mission/provider.rkt" make-scripted-provider scripted-provider-impl)
         (only-in "../llm/model.rkt" make-model-request)
         (only-in "../llm/provider.rkt" provider-send))

(define task (lookup-coding-task 'bug-fix))
(define name (coding-task-model-id task))
(define cfg
  (make-controlled-config #:authorized? #t
                          #:identity (make-controlled-identity #:requested-provider name
                                                               #:effective-provider name
                                                               #:requested-model name
                                                               #:effective-model name
                                                               #:requested-reasoning 'fixture
                                                               #:effective-reasoning 'fixture)
                          #:ceilings (make-controlled-ceilings #:input-tokens 1000000
                                                               #:output-tokens 1000000
                                                               #:provider-quota 100
                                                               #:retries 20
                                                               #:wall-ms 120000)
                          #:tool-set '("read" "edit" "write" "bash")
                          #:evidence-class 'deterministic-fixture))

(define (scripted spec project _sessions)
  (scripted-provider-impl (make-scripted-provider ((mission-spec-script spec) project) #:name name)))

;; No rates, even in the positive controls. Count entries rather than inspecting
;; the result alone: a lookup in an empty table also returns #f.
(define (check-pricing-entries expected thunk)
  (define entries 0)
  (parameterize ([current-coding-price-table (hash)]
                 [current-pricing-observer (lambda () (set! entries (add1 entries)))])
    (thunk)
    (check-equal? entries expected)))

(module+ test
  (test-case "subscription snapshot is unpriced inside and outside its creation scope"
    (check-pricing-entries 0
                           (lambda ()
                             (define spend
                               (parameterize ([current-monetary-accounting? #f])
                                 (define producer (make-controlled-provider-factory cfg scripted))
                                 (define-values (_impl accounts _perm)
                                   (producer (coding-task-spec task) (current-directory) #f))
                                 (define snapshot (hash-ref accounts 'spend-usd))
                                 (check-false (snapshot))
                                 snapshot))
                             (check-false (spend)))))

  (test-case "escaped subscription factory keeps preflight and snapshots unpriced"
    (define producer
      (parameterize ([current-monetary-accounting? #f])
        (make-controlled-provider-factory cfg scripted)))
    (parameterize ([current-pricing-observer (lambda () (error 'pricing "unexpected entry"))])
      (define-values (impl accounts _perm) (producer (coding-task-spec task) (current-directory) #f))
      (provider-send impl (make-model-request '() '() (hasheq 'model name)))
      (check-true (positive? ((hash-ref accounts 'input-tokens))))
      (check-false ((hash-ref accounts 'spend-usd)))))

  (test-case "controlled subscription completion retains tokens without pricing the final record"
    (check-pricing-entries 0
                           (lambda ()
                             (parameterize ([current-monetary-accounting? #f])
                               (define record (run-controlled-coding-task task 0 cfg scripted))
                               (check-true (hash-ref record 'verified-completion?))
                               (check-true (positive? (hash-ref record 'tokens-per-completed-task)))
                               (check-false (hash-ref record 'cost-usd))
                               (check-false (hash-ref record 'cost-per-completed-task))))))

  (test-case "subscription aggregation does not read or sum monetary fields"
    (parameterize ([current-monetary-accounting? #f])
      (define totals (aggregate-controlled-records (list (hasheq 'provider-input-tokens 7))))
      (check-equal? (hash-ref totals 'total-input-tokens) 7)
      (check-false (hash-ref totals 'total-cost-usd))))

  (test-case "verified coding uses the same accounting switch and observer"
    (for ([enabled? '(#f #t)])
      (check-pricing-entries
       (if enabled? 1 0)
       (lambda ()
         (parameterize ([current-monetary-accounting? enabled?])
           (define record (run-coding-task task 0))
           (check-true (hash-ref record 'verified-completion?))
           (check-false (hash-ref record 'cost-per-completed-task))
           (define guarded
             (chaperone-hash record
                             (lambda (_ k)
                               (when (and (not enabled?) (eq? k 'cost-per-completed-task))
                                 (error 'pricing "subscription read a monetary field"))
                               (values k (lambda (_ _key v) v)))
                             (lambda (_ k v) (values k v))
                             (lambda (_ k) k)
                             (lambda (_ k) k)))
           (define totals (aggregate-coding-task (list guarded)))
           (check-false (hash-ref totals 'cost-per-completed-task-p50)))))))

  (test-case "enabled snapshot honors subscription scope at creation or read time"
    (define ceilings (struct-copy controlled-ceilings (controlled-config-ceilings cfg) [spend-usd 0]))
    (define producer
      (parameterize ([current-coding-price-table (hash)])
        (make-controlled-provider-factory (struct-copy controlled-config cfg [ceilings ceilings])
                                          scripted)))
    (define (snapshot)
      (define-values (_impl accounts _perm) (producer (coding-task-spec task) (current-directory) #f))
      (hash-ref accounts 'spend-usd))
    (define enabled (snapshot))
    (define disabled
      (parameterize ([current-monetary-accounting? #f])
        (snapshot)))
    (check-pricing-entries 0
                           (lambda ()
                             (parameterize ([current-monetary-accounting? #f])
                               (check-false (enabled)))
                             (check-false (disabled))))
    (check-pricing-entries 1 (lambda () (check-false (enabled))))))

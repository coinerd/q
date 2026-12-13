;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; tests/test-controlled-campaign.rkt — W3 deterministic qualification.
;; No provider is contacted: the campaign driver is qualified with the existing
;; scripted provider seam and with negative controls only.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/path
         json
         (only-in "../benchmarks/mission/provider.rkt" make-scripted-provider scripted-provider-impl)
         (only-in "../benchmarks/mission/missions.rkt" mission-spec-script)
         (only-in "../benchmarks/mission/runner.rkt"
                  run-mission/checkout
                  remove-mission-dirs
                  current-mission-config-extras)
         (only-in "../interfaces/sdk.rkt" runtime-rt-session)
         (only-in "../runtime/agent-session.rkt" close-session!)
         (only-in "../runtime/session/session-types.rkt" agent-session-config)
         (only-in "../benchmarks/eval/coding.rkt"
                  lookup-coding-task
                  coding-task-spec
                  current-coding-price-table)
         "../benchmarks/eval/real-provider.rkt"
         "../benchmarks/eval/controlled-campaign.rkt")

(define here (path->directory-path (simple-form-path (current-directory))))
(define repo
  (if (directory-exists? (build-path here "benchmarks"))
      here
      (simplify-path (build-path here ".."))))
(define cfg
  (load-campaign-config (build-path repo "benchmarks" "eval" "controlled-campaign-config.rktd")))

(define (scripted-builder name)
  (lambda (_arm-cfg)
    (lambda (spec project _sessions)
      (scripted-provider-impl (make-scripted-provider ((mission-spec-script spec) project)
                                                      #:name name)))))

(define frozen-config-tests
  (test-suite "frozen W3 campaign configuration"
    (test-case "config pins provider alias, adapter, model, reasoning and ceilings"
      (check-equal? (hash-ref cfg 'provider-alias) "glm-5.3-flash")
      (check-equal? (hash-ref cfg 'provider-name) "openai-compatible")
      (check-equal? (hash-ref cfg 'model) "glm-5.3-flash")
      (check-equal? (hash-ref cfg 'reasoning) "default-no-override")
      (check-equal? (hash-ref (hash-ref cfg 'per-run) 'output-tokens) 8000)
      (check-equal? (hash-ref (hash-ref cfg 'campaign) 'output-tokens) 48000)
      (check-equal? (hash-count (hash-ref cfg 'a3-flags)) 5))
    (test-case "campaign cumulative ceiling check refuses an over-budget total"
      (check-exn
       exn:fail:controlled-run?
       (lambda ()
         (campaign-ceilings-check! (hasheq 'output-tokens 48001) (hash-ref cfg 'campaign) cfg))))
    (test-case "campaign cumulative ceiling check accepts an in-budget total"
      (check-not-exn
       (lambda ()
         (campaign-ceilings-check! (hasheq 'output-tokens 1000) (hash-ref cfg 'campaign) cfg))))))

(define live-producer-shape-tests
  (test-suite "live producer seam shape (no network)"
    (test-case "credential-name keyword is accepted without constructing a provider"
      (define live-cfg
        (make-controlled-config
         #:authorized? #t
         #:identity (make-controlled-identity #:requested-provider (hash-ref cfg 'provider-name)
                                              #:requested-model (hash-ref cfg 'model)
                                              #:effective-provider (hash-ref cfg 'provider-name)
                                              #:effective-model (hash-ref cfg 'model)
                                              #:requested-reasoning (hash-ref cfg 'reasoning)
                                              #:effective-reasoning (hash-ref cfg 'reasoning))
         #:ceilings (make-controlled-ceilings #:input-tokens 1
                                              #:output-tokens 1
                                              #:provider-quota 1
                                              #:spend-usd 1.0
                                              #:retries 1
                                              #:wall-ms 1)))
      (parameterize ([current-coding-price-table (hash-ref cfg 'price-table)])
        (check-true (procedure? (make-live-provider-producer live-cfg
                                                             #:provider-config #f
                                                             #:project-dir repo
                                                             #:base-url (hash-ref cfg 'base-url)
                                                             #:max-tokens (hash-ref cfg 'max-tokens)
                                                             #:credential-name
                                                             (hash-ref cfg 'provider-alias))))))))

(define config-extras-tests
  (test-suite "mission config extras seam"
    (test-case "default extras are empty"
      (check-equal? (hash-count (current-mission-config-extras)) 0))
    (test-case "A3 flags reach the live session config"
      (define task (lookup-coding-task 'bug-fix))
      (define-values (_metrics project sessions runtimes)
        (parameterize ([current-mission-config-extras (hash-ref cfg 'a3-flags)])
          (run-mission/checkout (coding-task-spec task) 0)))
      (with-handlers ([exn:fail? void])
        (define sess (runtime-rt-session (hash-ref (unbox (car runtimes)) 'rt)))
        (for ([(key value) (in-hash (hash-ref cfg 'a3-flags))])
          (check-equal? (dict-ref (agent-session-config sess) key #f) value))
        (close-session! sess)
        (remove-mission-dirs project sessions)))))

(require "../benchmarks/eval/campaign-accounting.rkt")
(define campaign-tests
  (test-suite "v2 campaign"
    (test-case "closed historical CLI cannot dispatch with old authorization"
      (check-exn exn:fail? (lambda () (run-campaign #:config cfg #:authorize? #t))))
    (test-case "scripted smoke is accounted and redacted, never real evidence"
      (for ([task '(bug-fix feature refactor diagnose)])
        (define d (make-temporary-file "q-smoke~a" 'directory))
        (file-or-directory-permissions d #o700)
        (dynamic-wind
         void
         (lambda ()
           (initialize-campaign! d)
           (define result (run-campaign #:root d #:stage 'smoke #:task task #:repo-dir repo))
           (check-equal? (hash-ref result 'evidence-class) "deterministic-fixture")
           (check-equal? (hash-ref (hash-ref result 'totals) 'unresolved) 0)
           (check-equal? (map (lambda (r) (hash-ref r 'arm)) (hash-ref result 'records)) '("B" "T"))
           (for ([row (hash-ref result 'records)])
             (check-true (hash-ref row 'verified) (symbol->string task))
             (define economy (hash-ref row 'economy))
             (check-true (hash-ref economy 'complete))
             (check-true (positive? (hash-ref economy 'product-changes)))
             (check-equal? (hash-ref economy 'independent-checks) (if (eq? task 'feature) 2 1))
             (when (eq? task 'bug-fix)
               (check-equal? (hash-ref (hash-ref result 'totals) 'provider-quota) 8)
               (check-equal? (hash-ref economy 'bash-starts) 1)))
           (check-false (regexp-match? #rx"final-text|preview|abandoned-work|src/"
                                       (jsexpr->string result)))
           (check-exn exn:fail? (lambda () (run-campaign #:root d #:repo-dir repo))))
         (lambda () (delete-directory/files d)))))))

(run-tests (test-suite "controlled campaign"
             frozen-config-tests
             live-producer-shape-tests
             config-extras-tests
             campaign-tests))

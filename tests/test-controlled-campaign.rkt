;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; tests/test-controlled-campaign.rkt — v1.03.00 W3 deterministic qualification.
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

(define campaign-tests
  (test-suite "campaign driver with scripted provider"
    (test-case "smoke runs A1 then A3 and keeps one controlled evidence class"
      (define scripted-cfg (hash-set* cfg 'provider-name "glm-5.3-flash" 'model "glm-5.3-flash"))
      (define result
        (run-campaign #:config scripted-cfg
                      #:stage 'smoke
                      #:repo-dir repo
                      #:authorize? #t
                      #:producer (scripted-builder "glm-5.3-flash")))
      (check-equal? (hash-ref result 'requested-runs) 2)
      (check-equal? (hash-ref result 'completed-runs) 2)
      (check-equal? (hash-ref result 'arms) '("a1" "a3"))
      (check-false (hash-ref result 'abort))
      (define aggregate (hash-ref result 'aggregate))
      (check-equal? (hash-ref aggregate 'evidence-class) 'controlled-real-model)
      (check-equal? (hash-ref aggregate 'rounds) 2)
      (check-not-exn (lambda () (with-output-to-string (lambda () (write-json (jsonable result)))))))
    (test-case "pilot can be capped to the owner-directed minimal run count"
      (define scripted-cfg (hash-set* cfg 'provider-name "glm-5.3-flash" 'model "glm-5.3-flash"))
      (define result
        (run-campaign #:config scripted-cfg
                      #:stage 'pilot
                      #:repo-dir repo
                      #:authorize? #t
                      #:max-runs 4
                      #:producer (scripted-builder "glm-5.3-flash")))
      (check-equal? (hash-ref result 'requested-runs) 4)
      (check-equal? (hash-ref result 'completed-runs) 4)
      (check-false (hash-ref result 'abort)))))

(run-tests (test-suite "controlled campaign"
             frozen-config-tests
             live-producer-shape-tests
             config-extras-tests
             campaign-tests))

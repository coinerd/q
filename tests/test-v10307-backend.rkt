#lang racket

;; @speed fast
;; @suite default
;; @boundary integration

;; W1 qualification of the fixed backend. All offline: config fixtures plus a
;; 127.0.0.1 loopback adapter. No provider is contacted and no quota is used.

(require rackunit
         rackunit/text-ui
         json
         (only-in "../util/version.rkt" q-version)
         "../benchmarks/eval/v10307-backend.rkt"
         "../benchmarks/eval/real-provider.rkt")

(define (config #:provider [provider "glm-5.3-flash"]
                #:route [route "https://api.z.ai/api/coding/paas/v4"]
                #:model [model "glm-5.3-flash"]
                #:extra [extra (hash)])
  (hash 'default-provider
        "zai-coding-plan"
        'providers
        (hash-set extra provider (hasheq 'base-url route 'model model 'max-tokens 131072))))

(define resolution-tests
  (test-suite "backend alias resolution"
    (test-case "alias resolves to a unique matching registration"
      (define resolved (resolve-backend (config)))
      (check-equal? (hash-ref resolved 'provider) "glm-5.3-flash")
      (check-equal? (hash-ref resolved 'model) "glm-5.3-flash")
      (check-equal? (hash-ref resolved 'endpoint) "https://api.z.ai/api/coding/paas/v4")
      (check-equal? (hash-ref resolved 'thinking) 'low))
    (test-case "missing providers and wrong default fail closed"
      (check-exn exn:fail? (lambda () (resolve-backend (hash))))
      (check-exn exn:fail?
                 (lambda () (resolve-backend (hasheq 'providers (hash) 'default-provider 42)))))
    (test-case "route mismatch and no match fail closed"
      (check-exn exn:fail?
                 (lambda () (resolve-backend (config #:route "https://example.invalid/v1"))))
      (check-exn exn:fail? (lambda () (resolve-backend (config #:model "other-model")))))
    (test-case "ambiguous matching registrations fail closed"
      (check-exn exn:fail?
                 (lambda ()
                   (resolve-backend (config #:extra
                                            (hash "openai-compatible"
                                                  (hasheq 'base-url
                                                          "https://api.z.ai/api/coding/paas/v4"
                                                          'model
                                                          "glm-5.3-flash")))))))))

(define verification-tests
  (test-suite "identity, thinking and wall-time verification"
    (test-case "verification record is fail-closed and deterministic"
      (define record (verify-backend! (config)))
      (check-equal? (hash-ref record 'evidence-class) 'deterministic-fixture)
      (check-equal? (hash-ref record 'alias) "zai-coding-plan")
      (check-equal? (hash-ref record 'provider) "glm-5.3-flash")
      (check-equal? (hash-ref record 'thinking) "low")
      (check-equal? (hash-ref record 'outbound-thinking)
                    (hasheq 'thinking (hasheq 'type "enabled") 'reasoning-effort "low"))
      (check-equal? (hash-ref record 'outbound-reasoning-effort) "low")
      (check-true (hash-ref record 'identity-ok)))
    (test-case "controlled identity accepts matching requested and effective values"
      (check-true (controlled-identity? (backend-controlled-identity (resolve-backend (config))))))
    (test-case "thinking levels serialize only for supported values"
      (check-equal? (serialize-backend-thinking 'low)
                    (hasheq 'thinking (hasheq 'type "enabled") 'reasoning-effort "low"))
      (check-equal? (serialize-backend-thinking 'off) (hasheq 'thinking (hasheq 'type "disabled")))
      (check-exn exn:fail? (lambda () (serialize-backend-thinking 'bogus))))
    (test-case "wall-time recommendation distinguishes per-request from per-run"
      (check-equal? (hash-ref wall-time-recommendation 'proposed-cumulative-ms) 60000)
      (check-equal? (hash-ref wall-time-recommendation 'recommended-per-request-ms) 60000)
      (check-equal? (hash-ref wall-time-recommendation 'recommended-per-run-cumulative-ms) 300000)
      (check-equal? (hash-ref wall-time-recommendation 'campaign-elapsed-ms) 10800000)
      (check-true (string-contains? (hash-ref wall-time-recommendation 'rationale) "multi-turn")))))

(define loopback-tests
  (test-suite "loopback adapter fixture"
    (test-case "streaming, thinking wire field, accounting and cancellation are observed"
      (define result (run-backend-loopback-fixture))
      (check-equal? (hash-ref result 'evidence-class) "deterministic-fixture")
      (for ([key '(streaming-ok accounting-ok request-limit-ok cancellation-ok)])
        (check-true (hash-ref result key) (symbol->string key)))
      (define wire (hash-ref result 'outbound-thinking))
      (check-equal? (hash-ref wire 'thinking) (hasheq 'type "enabled"))
      (check-equal? (hash-ref wire 'reasoning_effort) "low")
      (check-false (hash-has-key? wire 'level)))))

(run-tests (test-suite (format "v~a backend" q-version)
             resolution-tests
             verification-tests
             loopback-tests))

#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit

(require rackunit
         "../scripts/cl5/experiment-config.rkt"
         "../scripts/cl5/trial-config-amendment.rkt")

(module+ test
  (test-case "amended config keeps both pinned arms and validation identity"
    (define config (amended-config #:pi-version "1.7.0"))
    (check-equal? (hash-ref config 'id) amendment-id)
    (check-equal? (hash-ref config 'provider) "openrouter")
    (check-equal? (hash-ref config 'model) "~deepseek/deepseek-flash-latest")
    (check-equal? (hash-ref config 'full-id) amended-full-id)
    (check-equal? (hash-ref config 'baseline-revision) "003e425d2f1206436eb9c0b84353604ce85bb082")
    (check-equal? (hash-ref config 'intervention-revision) "ec88d4638483a8fb4710ed20872d790d7457a8c6")
    (check-equal? (validate-experiment-config config) config))

  (test-case "amended config differs from the original owner-approved identity"
    (define original (experiment-config))
    (define amended (amended-config))
    (check-not-equal? (hash-ref original 'full-id) (hash-ref amended 'full-id))
    (check-equal? (hash-ref original 'thinking) (hash-ref amended 'thinking))
    (check-equal? (hash-ref original 'tool-allowlist) (hash-ref amended 'tool-allowlist))))

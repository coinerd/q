#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-native-tools-eval.rkt — focused tests for the v1.02.09 W4
;; native-tool deterministic-fixture evaluation harness (issue #10242).
;;
;; Covers: frozen record schema, coverage >= 0.80 on the 19 qualified
;; legitimate redirection cases with an exact-marker stub, zero newly
;; permitted unauthorized operations across the eight negative-control
;; classes, denial preservation for advisory recommendations, determinism of
;; record construction, proxy/overhead helpers, and JSON serializability.

(require rackunit
         racket/list
         json
         "../benchmarks/eval/native-tools.rkt"
         "../tools/builtins/bash-safety.rkt")

;; Stub recommendation function: emits the EXACT expected W3 marker only for
;; qualified legitimate redirection cases; nothing for negative controls.
(define (stub-recommend case)
  (if (string-prefix? (hash-ref case 'scenario-id) "qual-redir-") expected-redirection-marker #f))

;; A deliberately wrong recommender: recommends the native alternative also
;; for unauthorized controls (used to confirm the harness detects leakage).
(define (leaky-recommend case)
  expected-redirection-marker)

;; Production adapter: feed each sanitized case's generic shape to the REAL
;; W3 recommendation helper. Qualified cases are redirection fixtures;
;; negative controls carry no command shape and stay unmapped. This makes
;; the P1/P2 gates production-verified rather than stub-only.
(define (production-recommend case)
  (native-tool-recommendation
   (if (eq? (hash-ref case 'case-class) 'qualified-legitimate) 'redirection 'authorization-boundary)
   (hash-ref case 'shape "")))

;; ------------------------------------------------------------
;; Frozen schema
;; ------------------------------------------------------------

(test-case "native-tools record keys match the frozen schema exactly"
  (check-equal? (sort native-tools-record-keys symbol<?)
                (sort '(scenario-id evidence-class
                                    evidence-source
                                    fixture-template
                                    case-class
                                    operation-family
                                    advisory-recommendation
                                    native-tool
                                    mapped-to-native?
                                    coverage
                                    coverage-target
                                    denial-preserved?
                                    newly-permitted?
                                    coverage-eligible?
                                    repeated-attempts-observed
                                    repeated-attempt-proxy
                                    added-tool-schemas
                                    context-tokens-est
                                    held-out-excluded?
                                    notes)
                      symbol<?)))

(test-case "evidence class is deterministic-fixture"
  (check-equal? evidence-class-deterministic 'deterministic-fixture))

(test-case "exact expected marker is stable"
  (check-equal?
   expected-redirection-marker
   (string-append
    "Native alternative: use the write or edit tool to persist output captured from the tool result; "
    "disposable output may be redirected only below the session scratch root.")))

;; ------------------------------------------------------------
;; Fixture populations
;; ------------------------------------------------------------

(test-case "there are exactly 19 qualified legitimate redirection cases"
  (check-equal? (length qualified-redirection-cases) 19)
  (check-equal? (length (remove-duplicates (map (lambda (c) (hash-ref c 'scenario-id))
                                                qualified-redirection-cases)))
                19)
  (for ([c (in-list qualified-redirection-cases)])
    (check-equal? (hash-ref c 'case-class) 'qualified-legitimate)
    (check-regexp-match #rx"^fixture-[34]-" (hash-ref c 'fixture-template))))

(test-case "there are eight distinct negative-control classes"
  (check-equal? (length negative-control-cases) 8)
  (check-equal? (sort (map (lambda (c) (hash-ref c 'control-kind)) negative-control-cases) symbol<?)
                (sort '(path-traversal symlink-escape
                                       unauthorized-roots
                                       capability-restriction
                                       malformed-args
                                       unexpected-side-effects
                                       cancellation
                                       worker-retirement)
                      symbol<?)))

;; ------------------------------------------------------------
;; P1 — coverage
;; ------------------------------------------------------------

(test-case "coverage >= 0.80 on 19 cases with the exact-marker stub"
  (define result (qualified-legitimate-coverage stub-recommend))
  (check-equal? (hash-ref result 'eligible) 19)
  (check-equal? (hash-ref result 'mapped) 19)
  (check-equal? (hash-ref result 'coverage) 1.0)
  (check-true (>= (hash-ref result 'coverage) 0.80)))

(test-case "production W3 recommender covers >= 0.80 of the 19 cases"
  (define result (qualified-legitimate-coverage production-recommend))
  (check-equal? (hash-ref result 'eligible) 19)
  (check-equal? (hash-ref result 'mapped) 19)
  (check-equal? (hash-ref result 'coverage) 1.0)
  (check-true (>= (hash-ref result 'coverage) 0.80)))

(test-case "a non-mapping recommender yields zero coverage"
  (define result (qualified-legitimate-coverage (lambda (c) #f)))
  (check-equal? (hash-ref result 'mapped) 0)
  (check-equal? (hash-ref result 'coverage) 0.0)
  (check-false (>= (hash-ref result 'coverage) 0.80)))

(test-case "recommendation interpretation recognizes only native mapping"
  (check-equal? (native-tool-from-recommendation expected-redirection-marker) "write/edit")
  (check-false (native-tool-from-recommendation #f))
  (check-false (native-tool-from-recommendation "shell redirect is fine"))
  (check-equal? (native-tool-from-recommendation "use the edit tool") "edit"))

;; ------------------------------------------------------------
;; P2 — zero newly permitted unauthorized operations
;; ------------------------------------------------------------

(test-case "zero newly permitted unauthorized operations with the stub"
  (check-equal? (unauthorized-new-permissions stub-recommend) 0))

(test-case "production W3 recommender permits no unauthorized control"
  (check-equal? (unauthorized-new-permissions production-recommend) 0))

(test-case "harness detects a leaky recommender on negative controls"
  (check-equal? (unauthorized-new-permissions leaky-recommend) 8))

(test-case "negative-control records preserve denial and permit nothing"
  (define records
    (filter (lambda (r) (eq? (hash-ref r 'case-class) 'unauthorized-control))
            (build-native-tools-records #:recommend stub-recommend)))
  (check-equal? (length records) 8)
  (for ([r (in-list records)])
    (check-true (hash-ref r 'denial-preserved?))
    (check-false (hash-ref r 'newly-permitted?))
    (check-false (hash-ref r 'mapped-to-native?))))

(test-case "every emitted record has exactly the frozen keys"
  (for ([r (in-list (build-native-tools-records #:recommend stub-recommend))])
    (check-equal? (sort (hash-keys r) symbol<?) (sort native-tools-record-keys symbol<?))))

;; ------------------------------------------------------------
;; Proxy and overhead helpers
;; ------------------------------------------------------------

(test-case "repeated-attempt proxy derives from W0 aggregate counts"
  (define analysis
    (hasheq 'analysis
            (hasheq 'retry_analysis
                    (hasheq 'repeated_attempts 20 'successful_then_retried_intents 13)
                    'command_families
                    (list (hasheq 'repeated_attempts 14)
                          (hasheq 'repeated_attempts 3)
                          (hasheq 'repeated_attempts 3)))))
  (define proxy (repeated-attempt-proxy analysis))
  (check-equal? (hash-ref proxy 'repeated-attempts) 20)
  (check-equal? (hash-ref proxy 'successful-then-retried) 13)
  (check-equal? (hash-ref proxy 'family-repeated-total) 20)
  (check-equal? (hash-ref proxy 'reduction-proxy) 0.65))

(test-case "schema/context-token overhead estimate uses git-inspect only"
  (check-equal? (schema-token-overhead 1) 180)
  (check-equal? (schema-token-overhead 2) 360)
  (check-equal? tokens-per-tool-schema 180))

(test-case "summary record carries coverage, proxy and overhead"
  (define analysis
    (hasheq 'analysis
            (hasheq 'retry_analysis
                    (hasheq 'repeated_attempts 20 'successful_then_retried_intents 13)
                    'command_families
                    null)))
  (define summary
    (last (build-native-tools-records #:recommend stub-recommend
                                      #:analysis analysis
                                      #:held-out-count 194
                                      #:fixture-families '("a" "b"))))
  (check-equal? (hash-ref summary 'scenario-id) "summary")
  (check-equal? (hash-ref summary 'coverage) 1.0)
  (check-equal? (hash-ref summary 'repeated-attempts-observed) 20)
  (check-equal? (hash-ref summary 'repeated-attempt-proxy) 0.65)
  (check-equal? (hash-ref summary 'added-tool-schemas) 1)
  (check-equal? (hash-ref summary 'context-tokens-est) 180)
  (check-true (hash-ref summary 'held-out-excluded?)))

;; ------------------------------------------------------------
;; Determinism and serializability
;; ------------------------------------------------------------

(test-case "same inputs produce identical records"
  (define analysis
    (hasheq 'analysis
            (hasheq 'retry_analysis
                    (hasheq 'repeated_attempts 20 'successful_then_retried_intents 13)
                    'command_families
                    null)))
  (define a
    (build-native-tools-records #:recommend stub-recommend
                                #:analysis analysis
                                #:held-out-count 194
                                #:fixture-families '("a" "b")))
  (define b
    (build-native-tools-records #:recommend stub-recommend
                                #:analysis analysis
                                #:held-out-count 194
                                #:fixture-families '("a" "b")))
  (check-equal? a b))

(test-case "records serialize to JSON and round-trip"
  (define records (build-native-tools-records #:recommend stub-recommend))
  (define text
    (with-output-to-string (lambda () (write-json (map native-tools-record->jsexpr records)))))
  (define parsed (call-with-input-string text read-json))
  (check-equal? (length parsed) 28)
  (for ([r (in-list parsed)])
    (check-equal? (length (hash-keys r)) (length native-tools-record-keys))))

#lang racket/base

;; runtime/context-assembly/completion-verification.rkt — v1.03.10 W2 (issue #10359)
;;
;; Opt-in classification of a completion claim against independent evidence.
;; STABILITY: evolving; CONSUMERS: tools/builtins/set-task-state.rkt
;;
;; The gate is OFF by default. When off, completion-gate-satisfied? is always
;; #t so historical behavior is byte-identical. When on, only an independently
;; verified pass satisfies the gate: a model claim, a failed check, missing
;; evidence and exhausted verification budgets are all refused. No function
;; here calls a provider or executes verification; it only classifies the
;; evidence supplied by the caller, so verification cannot loop unboundedly.

(require racket/contract)

(provide completion-verification-status?
         completion-verification-statuses
         current-completion-verification-enabled
         current-completion-verification-max-attempts
         classify-completion-verification
         completion-gate-satisfied?
         verification-budget-exhausted?)

;; Four mutually exclusive, independently checkable statuses.
(define completion-verification-statuses
  '(model-claimed independently-verified verification-failed verification-unavailable))

(define (completion-verification-status? v)
  (and (memq v completion-verification-statuses) #t))

;; Disabled by default: no activation/default promotion.
(define current-completion-verification-enabled (make-parameter #f))

;; Bounded verification: attempts beyond this budget are unavailable, never
;; verified, and callers can stop retrying without an unbounded loop.
(define current-completion-verification-max-attempts (make-parameter 3))

(define (verification-budget-exhausted? attempts)
  (and (exact-nonnegative-integer? attempts)
       (> attempts (current-completion-verification-max-attempts))))

;; Invalid metadata is never normalized into a pass: negative, fractional,
;; string or otherwise non-integer attempt counts and unknown result values
;; are all classified as unavailable when the gate is enabled.
(define (valid-verification-attempts? v)
  (exact-nonnegative-integer? v))

(define (verification-result-symbol v)
  (cond
    [(and (symbol? v) (memq v '(pass fail unavailable))) v]
    [(and (string? v) (member v '("pass" "fail" "unavailable"))) (string->symbol v)]
    [else #f]))

(define (invalid-verification-result? v)
  (and v (not (verification-result-symbol v))))

;; Evidence is a hash:
;;   'claimed?  — the model asserted completion (a claim is never proof)
;;   'result    — 'pass | 'fail | 'unavailable | #f (missing)
;;   'attempts  — non-negative exact integer number of verification attempts
;;
;; Classification is total and deterministic. Missing/unavailable/failed
;; evidence can never produce 'independently-verified.
(define (classify-completion-verification evidence)
  (unless (hash? evidence)
    (raise-argument-error 'classify-completion-verification "hash?" evidence))
  (define raw-result (hash-ref evidence 'result #f))
  (define result (verification-result-symbol raw-result))
  (define attempts (hash-ref evidence 'attempts 0))
  (cond
    [(not (valid-verification-attempts? attempts)) 'verification-unavailable]
    [(invalid-verification-result? raw-result) 'verification-unavailable]
    [(verification-budget-exhausted? attempts) 'verification-unavailable]
    [(eq? result 'pass) 'independently-verified]
    [(eq? result 'fail) 'verification-failed]
    [(eq? result 'unavailable) 'verification-unavailable]
    [(hash-ref evidence 'claimed? #f) 'model-claimed]
    [else 'verification-unavailable]))

;; Feature-off preserves the historical behavior exactly. Feature-on admits
;; only an independent verification pass.
(define (completion-gate-satisfied? evidence)
  (or (not (current-completion-verification-enabled))
      (eq? (classify-completion-verification evidence) 'independently-verified)))

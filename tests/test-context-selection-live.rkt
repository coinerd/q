#lang racket
;; @covers runtime/context-selection/live-authority.rkt
;; @speed fast  ;; @suite default
;; @boundary unit
;; v1.02.08 W2 (#10219): focused evidence that the live checkpoint producer
;; uses the single context-selection authority when opted in, that selection
;; inputs invalidate the incremental cache, and that feature-off is unchanged.

(require rackunit
         "../runtime/context-selection/live-authority.rkt"
         "../runtime/context-assembly/turn-context.rkt"
         "../runtime/session/session-checkpoint.rkt")

(test-case "context authority gate defaults off"
  (check-false (context-authority-enabled? '()))
  (check-false (context-authority-enabled? (hasheq 'context-selection-authority-enabled? #f)))
  (check-true (context-authority-enabled? (hasheq 'context-selection-authority-enabled? #t))))

(test-case "live checkpoint injection exposes authority decision trace when enabled"
  (define cfg (hasheq 'context-selection-authority-enabled? #t))
  (define-values (_msg trace) (ledger-checkpoint-context/trace #f '() #:config cfg))
  (check-true (pair? trace) "authority decision trace must be observable in the live path"))

(test-case "feature-off live checkpoint injection has no authority trace"
  (define-values (msg trace) (ledger-checkpoint-context/trace #f '() #:config #f))
  (check-equal? msg '())
  (check-equal? trace '()))

(test-case "selection inputs invalidate the assembly cache only when enabled"
  (define off (hasheq 'context-selection-authority-enabled? #f))
  (define on (hasheq 'context-selection-authority-enabled? #t))
  (check-false (assembly-selection-input-fingerprint off 'planning '() '()))
  (define k1 (assembly-selection-input-fingerprint on 'planning '() '()))
  (define k2 (assembly-selection-input-fingerprint on 'verification '() '()))
  (check-not-equal? k1 k2 "task-state change must invalidate the enabled cache")
  (define k3 (assembly-selection-input-fingerprint on 'planning '(c1) '()))
  (check-not-equal? k1 k3 "conclusion change must invalidate the enabled cache"))

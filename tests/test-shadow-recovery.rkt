#lang racket/base
;; @covers runtime/iteration/shadow-recovery.rkt
;; @covers runtime/iteration/retry-policy.rkt

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-shadow-recovery.rkt — v1.03.10 W4 (issue #10360)
;; Shadow-only recovery assessment controls. Existing detection/cooldown
;; behavior is asserted unchanged; the new hint is observation only.

(require racket/list
         racket/string
         rackunit
         rackunit/text-ui
         "../runtime/iteration/shadow-recovery.rkt"
         (only-in "../runtime/iteration/retry-policy.rkt"
                  detect-exploration-loop
                  exploration-loop-pair-kind
                  current-loop-cooldown-left))

(define (same-entry n entry)
  (make-list n entry))

(define suite
  (test-suite "shadow-recovery"

    (test-case "below-threshold repetition is not assessed"
      (check-false (shadow-recovery-assessment (same-entry 5 (list "read" "foo")))))

    (test-case "identical arguments are ineffective repetition with a hint"
      (define a (shadow-recovery-assessment (same-entry 7 (list "read" "foo"))))
      (check-equal? (hash-ref a 'kind) 'ineffective-equivalent-repeat)
      (check-true (shadow-recovery-kind? (hash-ref a 'kind)))
      (check-regexp-match #px"different approach" (shadow-recovery-hint a)))

    (test-case "changed arguments are a legitimate retry, with no hint"
      (define entries
        (for/list ([i (in-range 16)])
          (list "read" (format "file-~a" (modulo i 4)))))
      (define a (shadow-recovery-assessment entries))
      (check-equal? (hash-ref a 'kind) 'legitimate-changed-conditions)
      (check-false (shadow-recovery-hint a)))

    (test-case "name-only repetition stays ambiguous with no hint"
      (define a (shadow-recovery-assessment (same-entry 7 "read")))
      (check-equal? (hash-ref a 'kind) 'name-only-repeat)
      (check-false (shadow-recovery-hint a)))

    (test-case "exact threshold boundary is respected"
      (check-false (shadow-recovery-assessment (same-entry 7 (list "read" "foo")) 7))
      (check-equal? (hash-ref (shadow-recovery-assessment (same-entry 8 (list "read" "foo")) 7) 'kind)
                    'ineffective-equivalent-repeat))

    (test-case "existing detector and cooldown behavior are unchanged"
      (parameterize ([current-loop-cooldown-left 0])
        (define entries (same-entry 13 (list "read" "foo")))
        (check-regexp-match #px"exploration loop detected" (detect-exploration-loop entries))
        ;; Cooldown suppresses the immediately following detection.
        (check-false (detect-exploration-loop entries))
        (check-equal? (exploration-loop-pair-kind entries) 'equivalent-argument-repeat)))

    (test-case "production steering is untouched: no hint is sent by detection"
      (parameterize ([current-loop-cooldown-left 0])
        (define entries (same-entry 13 (list "read" "foo")))
        (define message (detect-exploration-loop entries))
        (check-false (string-contains? message "different approach"))))))

(module+ main
  (exit (run-tests suite 'verbose)))

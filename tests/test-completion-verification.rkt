#lang racket/base
;; @covers runtime/context-assembly/completion-verification.rkt
;; @covers tools/builtins/set-task-state.rkt

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-completion-verification.rkt — current-release W2 (issue #10359)
;; Positive/negative controls for the opt-in verification gate. The feature is
;; off by default; when on, only runtime-supplied independent evidence can
;; admit completion. Model-written tool arguments are never evidence.

(require racket/list
         rackunit
         rackunit/text-ui
         "../runtime/context-assembly/completion-verification.rkt"
         "../tools/builtins/set-task-state.rkt"
         (only-in "../tools/exec-context.rkt" make-exec-context)
         (only-in "../tools/tool.rkt" tool-result-content tool-result-details)
         (only-in "../util/tool/tool-types.rkt" tool-result-is-error?))

(define (with-gate enabled thunk)
  (parameterize ([current-completion-verification-enabled enabled])
    (thunk)))

(define (completion-args #:event [event "task-complete"])
  (hasheq 'state "idle" 'event event))

(define (completion-ctx #:result [result #f] #:attempts [attempts 0])
  (make-exec-context #:session-metadata (hasheq 'completion-verification
                                                (hasheq 'result result 'attempts attempts))))

(define (result-details r)
  (tool-result-details r))

(define suite
  (test-suite "completion-verification"

    (test-case "feature is disabled by default"
      (check-false (current-completion-verification-enabled)))

    (test-case "model claim alone is never independently verified"
      (check-equal? (classify-completion-verification (hasheq 'claimed? #t 'result #f))
                    'model-claimed)
      (check-false
       (with-gate #t (lambda () (completion-gate-satisfied? (hasheq 'claimed? #t 'result #f))))))

    (test-case "independent pass verifies; failed and unavailable do not"
      (check-equal? (classify-completion-verification (hasheq 'claimed? #t 'result 'pass))
                    'independently-verified)
      (check-equal? (classify-completion-verification (hasheq 'claimed? #t 'result 'fail))
                    'verification-failed)
      (check-equal? (classify-completion-verification (hasheq 'claimed? #t 'result 'unavailable))
                    'verification-unavailable))

    (test-case "missing evidence is unavailable, never verified"
      (check-equal? (classify-completion-verification (hasheq)) 'verification-unavailable)
      (check-equal? (classify-completion-verification (hasheq 'claimed? #f))
                    'verification-unavailable))

    (test-case "bounded verification budget stops ineffective retries"
      (parameterize ([current-completion-verification-max-attempts 3])
        (check-false (verification-budget-exhausted? 3))
        (check-true (verification-budget-exhausted? 4))
        (check-equal?
         (classify-completion-verification (hasheq 'claimed? #t 'result 'pass 'attempts 4))
         'verification-unavailable)
        (check-false (with-gate #t
                                (lambda ()
                                  (completion-gate-satisfied?
                                   (hasheq 'claimed? #t 'result 'pass 'attempts 4)))))))

    (test-case "feature-off: set-task-state completion is unchanged"
      (define r (with-gate #f (lambda () (set-task-state-handler (completion-args) #f))))
      (check-false (tool-result-is-error? r))
      (check-equal? (hash-ref (result-details r) '_task-state-event) "task-complete")
      (check-false (hash-has-key? (result-details r) '_completion-verification)))

    (test-case "feature-on: unverified completion is refused with a status"
      (define r (with-gate #t (lambda () (set-task-state-handler (completion-args) #f))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"model-claimed" (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-on: model-supplied args cannot forge verification"
      (define forged
        (hasheq 'state
                "idle"
                'event
                "task-complete"
                'verification-result
                "pass"
                'verification-attempts
                0))
      (define r (with-gate #t (lambda () (set-task-state-handler forged #f))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"model-claimed" (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-on: failed verification is refused"
      (define r
        (with-gate #t
                   (lambda ()
                     (set-task-state-handler (completion-args) (completion-ctx #:result 'fail)))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"verification-failed" (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-on: independent pass is admitted and annotated"
      (define r
        (with-gate #t
                   (lambda ()
                     (set-task-state-handler (completion-args) (completion-ctx #:result "pass")))))
      (check-false (tool-result-is-error? r))
      (check-equal? (hash-ref (result-details r) '_completion-verification) 'independently-verified))

    (test-case "feature-on: exhausted budget refuses even a pass"
      (define r
        (with-gate #t
                   (lambda ()
                     (set-task-state-handler (completion-args)
                                             (completion-ctx #:result 'pass #:attempts 4)))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"verification-unavailable"
                          (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-on: non-completion transitions keep the old result shape"
      (define r
        (with-gate #t
                   (lambda ()
                     (set-task-state-handler (completion-args #:event "begin-verify")
                                             (completion-ctx #:result 'pass)))))
      (check-false (tool-result-is-error? r))
      (check-false (hash-has-key? (result-details r) '_completion-verification)))))

;; Follow-up hardening: invalid verification metadata must never be promoted
;; to an independent pass when the opt-in gate is enabled.
(define metadata-hardening-tests
  (test-suite "completion verification metadata hardening"

    (test-case "malformed or negative attempts never verify a pass"
      (for ([bad (list -1 -10 1.5 "2" 'two (vector 0) #t)])
        (check-equal? (classify-completion-verification (hasheq 'result 'pass 'attempts bad))
                      'verification-unavailable
                      (format "attempts value: ~a" bad)))
      ;; A missing attempts key is still the historical default of zero.
      (check-equal? (classify-completion-verification (hasheq 'result 'pass))
                    'independently-verified))

    (test-case "invalid result metadata never verifies"
      (for ([bad (list 'approved "PASS" 42 #t (list 'pass))])
        (check-equal? (classify-completion-verification (hasheq 'result bad 'attempts 0))
                      'verification-unavailable
                      (format "result value: ~a" bad)))
      ;; The trusted runtime may deliver a string spelling of a valid result.
      (check-equal? (classify-completion-verification (hasheq 'result "pass" 'attempts 0))
                    'independently-verified))

    (test-case "bounded verification semantics are preserved"
      (parameterize ([current-completion-verification-max-attempts 3])
        (check-equal? (classify-completion-verification (hasheq 'result 'pass 'attempts 3))
                      'independently-verified)
        (check-equal? (classify-completion-verification (hasheq 'result 'pass 'attempts 4))
                      'verification-unavailable)))

    (test-case "feature-on: negative attempts in trusted metadata are refused"
      (define ctx
        (make-exec-context #:session-metadata (hasheq 'completion-verification
                                                      (hasheq 'result 'pass 'attempts -1))))
      (define r (with-gate #t (lambda () (set-task-state-handler (completion-args) ctx))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"verification-unavailable"
                          (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-on: invalid result in trusted metadata is refused"
      (define ctx
        (make-exec-context #:session-metadata (hasheq 'completion-verification
                                                      (hasheq 'result "approved" 'attempts 0))))
      (define r (with-gate #t (lambda () (set-task-state-handler (completion-args) ctx))))
      (check-true (tool-result-is-error? r))
      (check-regexp-match #px"verification-unavailable"
                          (hash-ref (first (tool-result-content r)) 'text)))

    (test-case "feature-off: malformed metadata preserves the historical result shape"
      (define ctx
        (make-exec-context #:session-metadata (hasheq 'completion-verification
                                                      (hasheq 'result "bogus" 'attempts -1))))
      (define r (with-gate #f (lambda () (set-task-state-handler (completion-args) ctx))))
      (check-false (tool-result-is-error? r))
      (check-equal? (hash-ref (result-details r) '_task-state-event) "task-complete")
      (check-false (hash-has-key? (result-details r) '_completion-verification)))))

(module+ main
  (exit (run-tests (test-suite "completion-verification-all"
                     suite
                     metadata-hardening-tests)
                   'verbose)))

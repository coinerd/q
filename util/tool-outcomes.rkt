#lang racket/base

;; Passive, redacted tool-outcome observation for controlled experiments.
;; The observer is advisory only: it never receives arguments, payloads, or
;; paths, cannot authorize or deny anything, and cannot change tool results.
;; Production permissions and scheduler behavior are unchanged when it is #f.

(provide current-tool-phase-observer
         call-with-tool-phase
         current-tool-outcome-observer
         note-tool-outcome!
         tool-outcome-class?)

(define current-tool-outcome-observer (make-parameter #f))

;; The observer receives just a bounded label, never the action, its
;; arguments, approval grant or result. Its optional return is a stop clock.
(define current-tool-phase-observer (make-parameter #f))
(define (call-with-tool-phase label action)
  (define observer (current-tool-phase-observer))
  (define (observer-fault? v)
    (not (exn:break? v)))
  (cond
    [(and observer (memq label '(permission-check permission-request tool-execution)))
     (define finish #f)
     (dynamic-wind
      (lambda ()
        (set! finish
              (with-handlers ([observer-fault? (lambda (_) #f)])
                (call-with-values (lambda () (observer label))
                                  (case-lambda
                                    [(v) (and (procedure? v) (procedure-arity-includes? v 0) v)]
                                    [ignored #f])))))
      action
      (lambda ()
        (when (procedure? finish)
          (with-handlers ([observer-fault? void])
            (finish)))))]
    [else (action)]))

(define tool-outcome-classes
  '(attempted committed
              executed
              rejected-invalid-arguments
              rejected-malformed-authorization
              denied-capability
              denied-hook
              denied-safe-mode
              denied-worker-policy
              denied-permission-config
              denied-approval
              observer-failure
              failed-execution
              completed))

(define (tool-outcome-class? v)
  (memq v tool-outcome-classes))

(define (note-tool-outcome! class tool-name)
  (define observer (current-tool-outcome-observer))
  (when (and observer (tool-outcome-class? class) (string? tool-name))
    ;; A broken experiment observer must never alter execution or permissions.
    (with-handlers ([exn:fail? void])
      (observer class tool-name))))

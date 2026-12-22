#lang racket/base

;; tools/builtins/set-task-state.rkt — Set task state tool
;;
;; Layer: tools (built-in)
;; Purpose: Allows the agent to transition between task states (idle,
;; exploration, planning, implementation, verification, debugging).
;; The current state drives context assembly optimization.

(require racket/contract
         racket/string
         "../tool.rkt"
         "../define-tool.rkt"
         (only-in "../../runtime/context-assembly/task-state.rkt"
                  task-state?
                  task-valid-transition?
                  task-next-state
                  task-idle
                  task-exploration
                  task-planning
                  task-implementation
                  task-verification
                  task-debugging
                  task-begin-explore
                  task-begin-plan
                  task-begin-implement
                  task-begin-verify
                  task-begin-debug
                  task-task-complete
                  task-revisit
                  task-force-transition
                  task-states-list)
         (only-in "../../util/fsm/fsm.rkt" fsm-state-name fsm-state?)
         (only-in "../exec-context.rkt"
                  exec-context-event-publisher
                  exec-context?
                  exec-context-session-metadata)
         ;; v1.03.10 W2 (issue #10359): opt-in completion verification gate.
         (only-in "../../runtime/context-assembly/completion-verification.rkt"
                  current-completion-verification-enabled
                  classify-completion-verification
                  completion-gate-satisfied?))

;; State name → singleton mapping
(define state-lookup
  (hasheq 'idle
          task-idle
          'exploration
          task-exploration
          'planning
          task-planning
          'implementation
          task-implementation
          'verification
          task-verification
          'debugging
          task-debugging))

;; Event name → singleton mapping
(define event-lookup
  (hasheq 'begin-explore
          task-begin-explore
          'begin-plan
          task-begin-plan
          'begin-implement
          task-begin-implement
          'begin-verify
          task-begin-verify
          'begin-debug
          task-begin-debug
          'task-complete
          task-task-complete
          'revisit
          task-revisit
          'force-transition
          task-force-transition))

;; --------------------------------------------------
;; Handler function
;; --------------------------------------------------

(define (set-task-state-handler args [exec-ctx #f])
  (define state-name (hash-ref args 'state #f))
  (define event-name (hash-ref args 'event #f))
  (define force-reset (hash-ref args 'force-reset #f))
  ;; Convert strings to symbols for hasheq lookup (LLM sends strings)
  (define state-sym
    (if (string? state-name)
        (string->symbol state-name)
        state-name))
  (define event-sym
    (if (string? event-name)
        (string->symbol event-name)
        event-name))
  ;; v1.03.10 W2: classify completion evidence without trusting the claim.
  ;; Evidence is read only from the runtime-owned exec-context session
  ;; metadata, never from tool arguments (which the model writes). A missing
  ;; trusted record stays a claim and can never verify completion.
  ;; These bindings are inert when the feature is off (the default).
  (define completion-event? (eq? event-sym 'task-complete))
  (define trusted-evidence
    (let ([metadata (and exec-ctx (exec-context-session-metadata exec-ctx))])
      (and (hash? metadata)
           (let ([v (hash-ref metadata
                              'completion-verification
                              (hash-ref metadata "completion-verification" #f))])
             (and (hash? v) v)))))
  (define verification-result
    (let ([v (and trusted-evidence (hash-ref trusted-evidence 'result #f))])
      (cond
        [(memq v '(pass fail unavailable)) v]
        [(and (string? v) (member v '("pass" "fail" "unavailable"))) (string->symbol v)]
        [else #f])))
  (define verification-attempts
    (let ([v (and trusted-evidence (hash-ref trusted-evidence 'attempts 0))])
      (if (exact-nonnegative-integer? v) v 0)))
  (define completion-evidence
    (hasheq 'claimed? completion-event? 'result verification-result 'attempts verification-attempts))
  (cond
    [(not state-name) (make-error-result "Missing required argument: state")]
    [(not event-name) (make-error-result "Missing required argument: event")]
    [else
     (define target-state (hash-ref state-lookup state-sym #f))
     (define event (hash-ref event-lookup event-sym #f))
     (cond
       [(not target-state)
        (make-error-result (format "Unknown state: ~a. Valid: ~a" state-name (task-states-list)))]
       [(not event)
        (make-error-result
         (format
          "Unknown event: ~a. Valid: begin-explore, begin-plan, begin-implement, begin-verify, begin-debug, task-complete, revisit, force-transition"
          event-name))]
       ;; v1.03.10 W2: opt-in refusal of unverified completion. Feature-off
       ;; skips this clause entirely, preserving the exact prior behavior.
       [(and completion-event?
             (current-completion-verification-enabled)
             (not (completion-gate-satisfied? completion-evidence)))
        (make-error-result (format "Completion requires independent verification: ~a"
                                   (classify-completion-verification completion-evidence)))]
       [else
        ;; v0.76.7 C3: Emit event for session layer to consume
        ;; v0.76.8 I2: Guard event emission against failures
        (with-handlers ([exn:fail? (lambda (e)
                                     (log-warning "set-task-state: event emission failed: ~a"
                                                  (exn-message e)))])
          (define ev-pub (and exec-ctx (exec-context-event-publisher exec-ctx)))
          (when ev-pub
            (define base-payload
              (hasheq 'target-state
                      state-name
                      'event-name
                      event-name
                      'force-reset
                      (if force-reset #t #f)))
            (define payload
              (if (and completion-event? (current-completion-verification-enabled))
                  (hash-set base-payload
                            'completion-verification
                            (classify-completion-verification completion-evidence))
                  base-payload))
            (ev-pub "tool.set-task-state.completed" payload)))
        ;; Here we just package the request
        (define base-result
          (hasheq '_task-state-target
                  state-name
                  '_task-state-event
                  event-name
                  '_task-state-force-reset
                  force-reset))
        (define result-payload
          (if (and completion-event? (current-completion-verification-enabled))
              (hash-set base-result
                        '_completion-verification
                        (classify-completion-verification completion-evidence))
              base-result))
        (make-success-result (list (hasheq 'type
                                           "text"
                                           'text
                                           (format "Task state transition requested: ~a via ~a~a"
                                                   state-name
                                                   event-name
                                                   (if force-reset " (with working-set reset)" ""))))
                             result-payload)])]))

;; --------------------------------------------------
;; Tool definition via define-tool macro
;; --------------------------------------------------

(define-tool
 set-task-state
 #:description
 "Transition the current task state. Valid states: idle, exploration, planning, implementation, verification, debugging."
 #:required ("state" "event")
 #:properties
 [(state "string"
         "Target state: idle, exploration, planning, implementation, verification, debugging")
  (event
   "string"
   "Transition event: begin-explore, begin-plan, begin-implement, begin-verify, begin-debug, task-complete, revisit, force-transition")
  (force-reset "boolean"
               "Optional: when true, resets the working-set before transitioning (default: false)")]
 set-task-state-handler)

(provide (contract-out [set-task-state tool?])
         set-task-state-handler)

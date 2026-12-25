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
                  binding-complete?
                  classify-bound-completion-verification)
         (only-in "../../runtime/context-assembly/completion-verification.rkt"
                  verification-budget-exhausted?)
         ;; v1.03.11 W2 (#10366): runtime-owned expected binding.
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  verification-expected-binding)
         ;; v1.03.12 P1 (T1): bounded/redacted gate decision telemetry.
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  make-completion-gate-event))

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

;; Bounded gate telemetry: emitted only when the opt-in gate is enabled and
;; the call is a completion event. Feature-off behavior stays byte-identical.
(define (emit-gate-telemetry! ev-pub name fields)
  (when ev-pub
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning "set-task-state: gate telemetry failed: ~a"
                                              (exn-message e)))])
      (ev-pub name (make-completion-gate-event name fields)))))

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
  ;; Pass the raw trusted metadata through: the gate classifies malformed
  ;; values as unavailable instead of silently normalizing them into a pass.
  (define verification-result (and trusted-evidence (hash-ref trusted-evidence 'result #f)))
  (define verification-attempts
    (if trusted-evidence
        (hash-ref trusted-evidence 'attempts 0)
        0))
  (define completion-evidence
    (hasheq 'claimed? completion-event? 'result verification-result 'attempts verification-attempts))
  ;; v1.03.11 W2: a fully-bound trusted record is validated against the
  ;; runtime's current expected binding (task/session/turn/scope/check-digest)
  ;; and re-checked for revision freshness at decision time. Legacy unbound
  ;; records keep the v1.03.10 classification, preserving existing behavior.
  ;; Deliberate compatibility path: the production channel never emits
  ;; unbound records (trusted-completion-metadata is #f or fully bound), so
  ;; this fallback only serves v1.03.10-era tests and callers. New callers
  ;; must emit a bound record; never populate this map from tool arguments.
  (define completion-status
    (if (and trusted-evidence (binding-complete? trusted-evidence))
        (classify-bound-completion-verification trusted-evidence (verification-expected-binding))
        (classify-completion-verification completion-evidence)))
  (cond
    [(not state-name) (make-error-result "Missing required argument: state")]
    [(not event-name) (make-error-result "Missing required argument: event")]
    [else
     (define target-state (hash-ref state-lookup state-sym #f))
     (define event (hash-ref event-lookup event-sym #f))
     (define ev-pub (and exec-ctx (exec-context-event-publisher exec-ctx)))
     (define gate-fields
       (hasheq 'task-complete #t
               'completion-status completion-status
               'evidence-present? (if trusted-evidence #t #f)
               'binding-complete? (if (and trusted-evidence
                                           (binding-complete? trusted-evidence))
                                      #t
                                      #f)
               'attempts (if (exact-nonnegative-integer? verification-attempts)
                             verification-attempts
                             0)
               'budget-exhausted? (if (verification-budget-exhausted? verification-attempts)
                                      #t
                                      #f)))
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
             (not (eq? completion-status 'independently-verified)))
        (emit-gate-telemetry! ev-pub
                              "tool.completion-gate.refused"
                              (hash-set gate-fields 'admitted? #f))
        (make-error-result (format "Completion requires independent verification: ~a"
                                   completion-status))]
       [else
        (when (and completion-event? (current-completion-verification-enabled))
          (emit-gate-telemetry! ev-pub
                                "tool.completion-gate.admitted"
                                (hash-set gate-fields 'admitted? #t)))
        ;; v0.76.7 C3: Emit event for session layer to consume
        ;; v0.76.8 I2: Guard event emission against failures
        (with-handlers ([exn:fail? (lambda (e)
                                     (log-warning "set-task-state: event emission failed: ~a"
                                                  (exn-message e)))])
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
                  (hash-set base-payload 'completion-verification completion-status)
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
              (hash-set base-result '_completion-verification completion-status)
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

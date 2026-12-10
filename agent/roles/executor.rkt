#lang racket/base

;; agent/roles/executor.rkt — Executor agent role
;; STABILITY: evolving
;;
;; The executor role runs INSIDE the worker process.
;; It has shell-exec and file-write capabilities but no
;; network, git-write, or browser access.
;;
;; This resolves A5 finding: 'executor is no longer vestigial —
;; it has a struct, capabilities, and a purpose (validate requests
;; inside the execution plane worker).

(require racket/generic
         racket/string
         (only-in "base.rkt" gen:agent-role agent-role-capabilities make-capability-guarded-handler)
         (only-in "../../util/capability.rkt" ROLE-CAPABILITIES)
         (only-in "../../util/message/mas-envelope.rkt" mas-envelope-payload mas-envelope-capability))

;; ============================================================
;; Deterministic execution contract (v1.02.07 W2, issue #10213)
;; ============================================================

;; The executor role validates a bounded work order and returns a typed
;; execution receipt - no LLM call, no side effects:
;;   payload (hash):
;;     'action     symbol - 'validate (check a work order) or 'describe
;;     'work-order (hash) - 'objective string, 'correlation-id string
;; A receipt records the validated objective, its correlation id and the
;; required capability so a parent can account the delegation (P1/P7 fields).
(define (executor-execute payload required-capability)
  (define action (and (hash? payload) (hash-ref payload 'action #f)))
  (define order (and (hash? payload) (hash-ref payload 'work-order #f)))
  (define objective
    (and (hash? order) (string? (hash-ref order 'objective #f)) (hash-ref order 'objective)))
  (define correlation
    (and (hash? order)
         (string? (hash-ref order 'correlation-id #f))
         (hash-ref order 'correlation-id)))
  (cond
    [(not (hash? payload)) (hasheq 'status 'error 'reason "payload must be a hash")]
    [(not (memq action '(validate describe)))
     (hasheq 'status 'error 'reason "unknown action" 'action action)]
    [(not (and (string? objective) (> (string-length (string-trim objective)) 0)))
     (hasheq 'status 'error 'reason "work order needs a non-empty objective")]
    [(not (and (string? correlation) (> (string-length correlation) 0)))
     (hasheq 'status 'error 'reason "work order needs a correlation id")]
    [else
     (hasheq 'status
             'ok
             'action
             action
             'objective
             objective
             'correlation-id
             correlation
             'capability-required
             required-capability)]))

;; ============================================================
;; Struct Definition
;; ============================================================

(struct executor-role ()
  #:transparent
  #:methods gen:agent-role
  [(define (agent-role-capabilities self)
     (hash-ref ROLE-CAPABILITIES 'executor))
   (define (agent-role-system-prompt self)
     (string-append "You are the Executor agent running inside the execution plane worker. "
                    "Your role is to execute dangerous tool operations (shell commands, "
                    "file writes) in an isolated process. You have shell-exec and file-write "
                    "capabilities only. You cannot perform network requests, git operations, "
                    "or browser automation."))
   (define agent-role-handle-envelope
     (make-capability-guarded-handler (lambda (self) (agent-role-capabilities self))
                                      (lambda (self envelope)
                                        (define receipt
                                          (executor-execute (mas-envelope-payload envelope)
                                                            (mas-envelope-capability envelope)))
                                        (hasheq 'status
                                                (hash-ref receipt 'status 'error)
                                                'role
                                                'executor
                                                'receipt
                                                receipt
                                                'payload
                                                (mas-envelope-payload envelope)))))])

;; ============================================================
;; Provides
;; ============================================================

(provide executor-role?
         make-executor-role
         executor-execute)

(define (make-executor-role)
  (executor-role))

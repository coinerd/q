#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-delegation-w12.rkt — focused tests for the v1.02.07 W1/W2
;; functional delegation waves (issues #10212, #10213).
;;
;; W1: minimal task-scoped delegation handoff — bounded correlation +
;; objective block appended to child role prompts (single and batch paths).
;;
;; W2: supervisor routing to registered executor/verifier roles, registry
;; role-pin resolution in spawn planning (stable per session), auditable
;; role-source/model terminal fields, deterministic executor/verifier role
;; contracts with capability guards intact.

(require rackunit
         racket/list
         racket/string
         (only-in "../tools/builtins/spawn-coordinator.rkt" resolve-role-binding resolve-role-prompt)
         (only-in "../tools/builtins/spawn-execution-plan.rkt"
                  delegation-handoff-block
                  DELEGATION-HANDOFF-MAX-CHARS)
         (only-in "../agent/registry-defaults.rkt" register-default-agents!)
         (only-in "../agent/registry.rkt"
                  register-agent!
                  registered-roles
                  session-active?
                  set-session-active!)
         (only-in "../agent/roles/base.rkt"
                  gen:agent-role
                  agent-role?
                  agent-role-capabilities
                  agent-role-system-prompt
                  agent-role-handle-envelope)
         (only-in "../agent/roles/executor.rkt" make-executor-role executor-execute)
         (only-in "../agent/roles/verifier.rkt" make-verifier-role verifier-decide)
         (only-in "../agent/roles/supervisor.rkt"
                  make-supervisor-role
                  supervisor-role-sub-roles
                  supervisor-dispatch
                  current-use-registry)
         (only-in "../util/message/mas-envelope.rkt" mas-envelope make-mas-envelope)
         (only-in "../util/capability.rkt" ROLE-CAPABILITIES))

;; ------------------------------------------------------------
;; W1 — minimal task-scoped handoff
;; ------------------------------------------------------------

(test-case "delegation handoff block carries correlation and bounded objective"
  (define block (delegation-handoff-block "Fix the seeded add bug in src/calc.rkt" "call-123"))
  (check-true (string-contains? block "[delegation] correlation=call-123"))
  (check-true (string-contains? block "objective=Fix the seeded add bug"))
  ;; whitespace is collapsed for deterministic size
  (define block2 (delegation-handoff-block "line one\nline   two\tthree" "c"))
  (check-true (string-contains? block2 "objective=line one line two three"))
  ;; bounded: long objectives truncate at the cap plus an ellipsis marker
  (define long-task (make-string 500 #\x))
  (define long-block (delegation-handoff-block long-task "c"))
  (check-true (<= (string-length long-block)
                  (+ (string-length (delegation-handoff-block "" "c"))
                     DELEGATION-HANDOFF-MAX-CHARS
                     (string-length "..."))))
  (check-true (string-contains? long-block "..."))
  ;; a missing parent call id degrades to the literal none marker
  (check-true (string-contains? (delegation-handoff-block "do it" #f)
                                "[delegation] correlation=none")))

(test-case "every registered role prompt is non-degenerate for the handoff contract"
  ;; the handoff is appended to the role prompt by the plan builders; role
  ;; prompts must be non-empty strings for that composition to be meaningful
  (register-default-agents!)
  (for ([role-sym (in-list (registered-roles))])
    (check-true (string? (resolve-role-prompt (symbol->string role-sym))))
    (check-true (> (string-length (resolve-role-prompt (symbol->string role-sym))) 0)
                (format "role ~a resolved to an empty prompt" role-sym))))

;; ------------------------------------------------------------
;; W2 — registry role-pin resolution
;; ------------------------------------------------------------

(test-case "registered roles resolve to the pinned factory prompt with source registry-pin"
  (register-default-agents!)
  (define-values (prompt source) (resolve-role-binding "executor"))
  (check-eq? source 'registry-pin)
  ;; the executor's pinned system prompt, not the default assistant prompt
  (check-true (string-contains? prompt "Executor agent"))
  (check-equal? prompt (agent-role-system-prompt (make-executor-role))))

(test-case "unknown role names fall back to literal prompts with source literal"
  (define-values (prompt source) (resolve-role-binding "not-a-registered-role"))
  (check-eq? source 'literal)
  (check-equal? prompt "not-a-registered-role")
  ;; default (#f) resolves to the default assistant prompt
  (define-values (p2 s2) (resolve-role-binding #f))
  (check-eq? s2 'literal-default)
  (check-true (> (string-length p2) 0)))

(test-case "a version bump does not change an active session's resolved pin"
  (register-default-agents!)
  (define before (resolve-role-prompt "executor"))
  ;; a session is active: registration must not disturb the resolved prompt
  (set-session-active! #t)
  (register-agent! 'executor "2.0.0" make-executor-role)
  (check-equal? (resolve-role-prompt "executor") before)
  (set-session-active! #f))

;; ------------------------------------------------------------
;; W2 — deterministic role contracts
;; ------------------------------------------------------------

(test-case "executor-execute validates work orders and returns typed receipts"
  (define receipt
    (executor-execute (hasheq 'action
                              'validate
                              'work-order
                              (hasheq 'objective "Fix the add bug" 'correlation-id "d-42"))
                      'file-write))
  (check-eq? (hash-ref receipt 'status) 'ok)
  (check-equal? (hash-ref receipt 'objective) "Fix the add bug")
  (check-equal? (hash-ref receipt 'correlation-id) "d-42")
  (check-eq? (hash-ref receipt 'capability-required) 'file-write)
  ;; malformed orders fail with reasons, never crash
  (check-eq? (hash-ref (executor-execute "not-a-hash" 'file-write) 'status) 'error)
  (check-eq? (hash-ref (executor-execute (hasheq 'action 'nope) 'file-write) 'status) 'error)
  (check-eq? (hash-ref (executor-execute (hasheq 'action 'validate) 'file-write) 'status) 'error)
  (check-eq?
   (hash-ref (executor-execute
              (hasheq 'action 'validate 'work-order (hasheq 'objective "x" 'correlation-id "y"))
              'file-write)
             'status)
   'ok))

(test-case "verifier-decide verifies only matching evidence and rejects bare claims"
  (define claim "child completed the artifact")
  (define digest (number->string 0 16)) ; placeholder replaced below
  ;; compute the deterministic digest the same way verifier-decide does
  (define (fnv-digest s)
    (define h 2166136261)
    (for ([byte (in-bytes (string->bytes/utf-8 s))])
      (set! h (bitwise-and (* (bitwise-xor h byte) 16777619) 4294967295)))
    (format "~a" (number->string h 16)))
  (define matching
    (verifier-decide (hasheq 'claim
                             claim
                             'evidence
                             (hasheq 'digest (fnv-digest claim) 'source "deterministic-check"))))
  (check-eq? (hash-ref matching 'decision) 'verified)
  ;; bare claim: no evidence — never verified
  (check-eq? (hash-ref (verifier-decide (hasheq 'claim claim)) 'decision) 'rejected)
  ;; stale evidence: digest mismatch — rejected
  (check-eq?
   (hash-ref (verifier-decide
              (hasheq 'claim claim 'evidence (hasheq 'digest "deadbeef" 'source "stale-check")))
             'decision)
   'rejected)
  ;; missing claim
  (check-eq? (hash-ref (verifier-decide (hasheq)) 'decision) 'rejected))

(test-case "executor and verifier envelope handlers keep capability guards fail-closed"
  (define executor (make-executor-role))
  (define verifier (make-verifier-role))
  (check-true (agent-role? executor))
  (check-true (agent-role? verifier))
  ;; envelopes beyond the role's grant are denied
  (define denied
    (agent-role-handle-envelope
     executor
     (make-mas-envelope 'supervisor 'executor 'browser (hasheq 'action 'validate))))
  (check-eq? (hash-ref denied 'status) 'error)
  (check-true (string-contains? (hash-ref denied 'message "") "capability denied"))
  ;; granted envelopes produce typed results
  (define claim "the artifact exists")
  (define h 2166136261)
  (for ([byte (in-bytes (string->bytes/utf-8 claim))])
    (set! h (bitwise-and (* (bitwise-xor h byte) 16777619) 4294967295)))
  (define ok-env
    (make-mas-envelope 'supervisor
                       'verifier
                       'read-only
                       (hasheq 'claim
                               claim
                               'evidence
                               (hasheq 'digest (format "~a" (number->string h 16)) 'source "check"))))
  (define verdict (agent-role-handle-envelope verifier ok-env))
  (check-eq? (hash-ref verdict 'status) 'ok)
  (check-eq? (hash-ref (hash-ref verdict 'decision) 'decision) 'verified))

;; ------------------------------------------------------------
;; W2 — supervisor routing to registered executor/verifier
;; ------------------------------------------------------------

(test-case "supervisor dispatch routes executor and verifier envelopes"
  (register-default-agents!)
  (parameterize ([current-use-registry #t])
    (define supervisor (make-supervisor-role))
    (define sub-roles (supervisor-role-sub-roles supervisor))
    ;; routing table includes executor and verifier (previously planner/
    ;; verifier/tool-gateway only)
    (check-true (hash-has-key? sub-roles 'executor))
    (check-true (hash-has-key? sub-roles 'verifier))
    (check-true (hash-has-key? sub-roles 'planner))
    ;; registry-resolved roles: the executor sub-role IS an agent-role
    (check-true (agent-role? (hash-ref sub-roles 'executor)))
    ;; a dispatch to the executor routes and returns a typed receipt
    (define env
      (make-mas-envelope
       'supervisor
       'executor
       'shell-exec
       (hasheq 'action 'validate 'work-order (hasheq 'objective "obj" 'correlation-id "c1"))))
    (define out (supervisor-dispatch supervisor env))
    (check-eq? (hash-ref out 'status) 'ok)
    (check-eq? (hash-ref (hash-ref out 'receipt) 'correlation-id) "c1")
    ;; unknown targets fail closed ('supervisor is a valid role symbol but
    ;; not in the supervisor's sub-role routing table)
    (define bad
      (supervisor-dispatch supervisor
                           (make-mas-envelope 'supervisor 'supervisor 'read-only (hasheq))))
    (check-eq? (hash-ref bad 'status) 'error)))

(test-case "supervisor direct construction also routes executor"
  (parameterize ([current-use-registry #f])
    (define supervisor (make-supervisor-role))
    (check-true (hash-has-key? (supervisor-role-sub-roles supervisor) 'executor))
    (check-true (agent-role? (hash-ref (supervisor-role-sub-roles supervisor) 'executor)))))

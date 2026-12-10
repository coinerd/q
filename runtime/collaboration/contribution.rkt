#lang racket/base

;; runtime/collaboration/contribution.rkt — contribution acceptance semantics
;; STABILITY: evolving
;;
;; v1.02.07 W3 (#10214): the runtime-side authority for delegated-work
;; acceptance. Single source of truth for the frozen v1.02.07 schema
;; predicates (SCHEMA-V1.02.07.md):
;;   - terminal classification (P4): typed child outcomes map
;;     deterministically; unavailable evidence never completes;
;;   - acceptance evaluation (P1): a child success claim alone is never an
;;     accepted contribution — outcome completion, independent verification,
;;     owned artifact presence, correlation match and no stale-guard
;;     rejection must all hold;
;;   - conflict resolution validity (P3): silent overwrite is a failure;
;;   - fallback authority (P4): an unavailable verification forces the
;;     recorded fallback rule (default reject-unverified) and is never
;;     retried silently.
;;
;; Contribution decisions become append-only task-ledger events via the
;; existing task-memory types (correlation-id field, safe payload, content
;; digest) using the canonical verification-passed/verification-failed
;; event kinds — no new event-kind schema surface.
;;
;; Layering: RUNTIME module. Imports only task-memory types; the eval
;; harness and spawn tooling consume it — never the reverse.

(require racket/contract
         racket/list
         "../../util/ids.rkt"
         (only-in "../task-memory/outcome-capture.rkt"
                  capture-context
                  capture-context?
                  capture-context-session-id
                  capture-context-project-id
                  capture-context-task-id
                  capture-context-parent-task-id
                  capture-context-branch-id
                  capture-context-turn-id
                  capture-context-request-id
                  capture-context-assembly-id
                  capture-context-session-seq)
         "../task-memory/types.rkt")

(provide (contract-out
          [classify-child-outcome
           (-> (or/c string? #f)
               (or/c 'rate-limit 'unavailable 'provider-error #f)
               (or/c exact-nonnegative-integer? #f)
               (or/c 'completed 'failed 'cancelled 'quota-exhausted 'timeout 'unavailable))]
          [evaluate-acceptance (-> hash? boolean?)]
          [conflict-resolution-valid? (-> (or/c symbol? #f) boolean?)]
          [fallback-rule-valid? (-> symbol? boolean?)]
          [unavailable-evidence-fallback (-> symbol? (or/c 'reject-unverified 'escalate-unverified))]
          [contribution-decision-event
           (->* (capture-context? (or/c 'accepted 'rejected 'unavailable) string?)
                (#:worker-id string?
                             #:artifact-path (or/c string? #f)
                             #:artifact-digest (or/c string? #f)
                             #:correlation-id string?
                             #:terminal-outcome symbol?
                             #:verification-method symbol?
                             #:conflict-resolution (or/c symbol? #f)
                             #:fallback-rule symbol?
                             #:evidence-class symbol?
                             #:claim-digest (or/c string? #f))
                task-ledger-event?)]))

;; ------------------------------------------------------------
;; P4 — terminal classification
;; ------------------------------------------------------------

;; Map an observed subagent.terminal status plus the scenario's declared
;; failure mode and the observed provider-attempt count to the schema's
;; terminal outcome. Persistent rate-limit failure ends quota-exhausted
;; (bounded retry, never unbounded); a single-attempt unavailable failure
;; (404-shaped, non-transient) ends unavailable — never approval. A generic
;; provider-error declaration classifies as plain failed.
(define (classify-child-outcome status-string declared-failure attempts)
  (define status
    (cond
      [(string? status-string) (string->symbol status-string)]
      [else 'unknown]))
  (case status
    [(completed approved-empty) 'completed]
    [(timed-out) 'timeout]
    [(cancelled) 'cancelled]
    [else
     (cond
       [(and declared-failure (eq? declared-failure 'rate-limit)) 'quota-exhausted]
       [(and declared-failure (eq? declared-failure 'unavailable) attempts (<= attempts 1))
        'unavailable]
       [else 'failed])]))

;; ------------------------------------------------------------
;; P1 — acceptance evaluation
;; ------------------------------------------------------------

;; term keys: outcome, verification-status, artifact-present?,
;; artifact-content-ok?, correlation-match?, stale-guard. Every term must
;; hold; verification 'unavailable or 'not-required never accepts.
(define (evaluate-acceptance term)
  (and (eq? (hash-ref term 'outcome 'none) 'completed)
       (eq? (hash-ref term 'verification-status 'not-required) 'verified)
       (eq? (hash-ref term 'artifact-present? #f) #t)
       (eq? (hash-ref term 'artifact-content-ok? #f) #t)
       (eq? (hash-ref term 'correlation-match? #f) #t)
       (not (eq? (hash-ref term 'stale-guard 'not-triggered) 'triggered-reject))))

;; ------------------------------------------------------------
;; P3 — conflict resolution and fallback authority
;; ------------------------------------------------------------

(define (conflict-resolution-valid? resolution)
  (and (memq resolution '(merged escalated rejected)) #t))

(define (fallback-rule-valid? rule)
  (and (memq rule '(reject-unverified escalate-unverified)) #t))

;; The fallback authority for unavailable verification evidence. Escalation
;; records a human intervention; rejection discards the contribution. Both
;; keep the evidence unavailable — it is never approval and never silently
;; retried.
(define (unavailable-evidence-fallback requested)
  (if (eq? requested 'escalate-unverified) 'escalate-unverified 'reject-unverified))

;; ------------------------------------------------------------
;; Ledger integration
;; ------------------------------------------------------------

;; Build the append-only ledger event for a contribution decision. Accepted
;; decisions use the canonical verification-passed kind; rejected and
;; unavailable decisions use verification-failed. The payload is safe
;; (bounded, no raw content) and carries the schema's acceptance fields with
;; the delegation correlation id.
(define (contribution-decision-event ctx
                                     decision
                                     evidence-ref
                                     #:worker-id [worker-id "unknown-worker"]
                                     #:artifact-path [artifact-path #f]
                                     #:artifact-digest [artifact-digest #f]
                                     #:correlation-id [correlation-id ""]
                                     #:terminal-outcome [terminal-outcome 'failed]
                                     #:verification-method [verification-method 'none]
                                     #:conflict-resolution [conflict-resolution #f]
                                     #:fallback-rule [fallback-rule 'reject-unverified]
                                     #:evidence-class [evidence-class 'deterministic-fixture]
                                     #:claim-digest [claim-digest #f])
  (define accepted (eq? decision 'accepted))
  (define payload
    (hasheq 'contribution-accepted
            (if accepted #t #f)
            'decision
            (symbol->string decision)
            'worker-id
            worker-id
            'artifact-path
            (or artifact-path "none")
            'artifact-digest
            (or artifact-digest "none")
            'correlation-id
            correlation-id
            'terminal-outcome
            (symbol->string terminal-outcome)
            'verification-method
            (symbol->string verification-method)
            'conflict-resolution
            (if (conflict-resolution-valid? conflict-resolution)
                (symbol->string conflict-resolution)
                "none")
            'fallback-rule
            (symbol->string (unavailable-evidence-fallback fallback-rule))
            'evidence-class
            (symbol->string evidence-class)
            'claim-digest
            (or claim-digest "none")))
  (define payload-digest (digest-payload payload))
  (make-task-ledger-event 1
                          (capture-context-session-seq ctx)
                          (generate-id)
                          (capture-context-session-id ctx)
                          (capture-context-project-id ctx)
                          (capture-context-task-id ctx)
                          (capture-context-parent-task-id ctx)
                          (capture-context-branch-id ctx)
                          (capture-context-turn-id ctx)
                          (capture-context-request-id ctx)
                          (capture-context-assembly-id ctx)
                          correlation-id
                          #f
                          'runtime-observed
                          (if accepted 'verification-passed 'verification-failed)
                          payload
                          (now-seconds)
                          (list evidence-ref)
                          payload-digest))

;; Deterministic keyed digest over the canonical payload form (keys sorted)
;; so ledger integrity checks can verify acceptance decisions. Bounded
;; FNV-1a digest — the payload is small and structured by contract.
(define (digest-payload payload)
  (define h 2166136261)
  (for ([k (in-list (sort (hash-keys payload) symbol<?))])
    (for ([byte (in-bytes (string->bytes/utf-8 (format "~a=~a;" k (hash-ref payload k))))])
      (set! h (bitwise-and (* (bitwise-xor h byte) 16777619) 4294967295))))
  (string-append "fnv1a:" (number->string h 16)))

(define (symbol<? a b)
  (string<? (symbol->string a) (symbol->string b)))

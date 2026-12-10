#lang racket/base

;; agent/roles/verifier.rkt — Verifier agent role (stub for Schritt 3)
;; STABILITY: evolving
;;
;; The verifier role has read-only access. It reviews plans,
;; code, and outputs without modification capability.

(require racket/generic
         racket/string
         (only-in "base.rkt" gen:agent-role agent-role-capabilities make-capability-guarded-handler)
         (only-in "../../util/capability.rkt" ROLE-CAPABILITIES)
         (only-in "../../util/message/mas-envelope.rkt" mas-envelope-payload))

;; ============================================================
;; Deterministic review contract (v1.02.07 W2, issue #10213)
;; ============================================================

;; A verifier decision is a typed, reviewable outcome computed from the
;; envelope payload alone — no LLM call, no side effects:
;;   payload (hash):
;;     'claim    string — the success claim under review
;;     'evidence (hash) — verification evidence covering the claim:
;;       'digest string — digest of the claimed content
;;       'source string — where the evidence was produced
;;   decision: 'verified when a non-empty evidence digest matches the claim
;;     digest and the evidence names a source; 'rejected otherwise with a
;;     reason. Absent or stale evidence is never approval (unavailable
;;     evidence semantics, SCHEMA-V1.02.07.md P1/P4).
(define (verifier-decide payload)
  (define claim (and (hash? payload) (hash-ref payload 'claim #f)))
  (define evidence (and (hash? payload) (hash-ref payload 'evidence #f)))
  (define claim-digest (and (string? claim) (sha1-bytes claim)))
  (define ev-digest (and (hash? evidence) (hash-ref evidence 'digest #f)))
  (define ev-source (and (hash? evidence) (hash-ref evidence 'source #f)))
  (cond
    [(not (string? claim)) (hasheq 'decision 'rejected 'reason "no claim string")]
    [(not (hash? evidence)) (hasheq 'decision 'rejected 'reason "no evidence provided")]
    [(not (and (string? ev-digest) (> (string-length ev-digest) 0)))
     (hasheq 'decision 'rejected 'reason "evidence digest empty or missing")]
    [(not (and (string? ev-source) (> (string-length ev-source) 0)))
     (hasheq 'decision 'rejected 'reason "evidence source missing")]
    [(equal? ev-digest claim-digest)
     (hasheq 'decision 'verified 'reason "evidence digest matches claim" 'evidence-source ev-source)]
    [else (hasheq 'decision 'rejected 'reason "evidence digest mismatch")]))

;; Deterministic digest used by the review contract (bounded inputs; fixture
;; and payload sizes are small by contract).
(define (sha1-bytes s)
  (with-handlers ([exn:fail? (lambda (_) "")])
    (define b (string->bytes/utf-8 s))
    ;; FNV-1a 32-bit digest rendered as 8 hex chars — dependency-free and
    ;; deterministic; collisions are acceptable here because the verifier
    ;; additionally requires a named evidence source.
    (define h 2166136261)
    (for ([byte (in-bytes b)])
      (set! h (bitwise-and (* (bitwise-xor h byte) 16777619) 4294967295)))
    (format "~a" (number->string h 16))))

;; ============================================================
;; Struct Definition
;; ============================================================

(struct verifier-role ()
  #:transparent
  #:methods gen:agent-role
  [(define (agent-role-capabilities self)
     (hash-ref ROLE-CAPABILITIES 'verifier))
   (define (agent-role-system-prompt self)
     (string-append "You are the Verifier agent in a multi-agent system. "
                    "Your role is to review, validate, and test outputs "
                    "from other agents. You have read-only access — "
                    "you cannot modify files or execute commands."))
   (define agent-role-handle-envelope
     (make-capability-guarded-handler (lambda (self) (agent-role-capabilities self))
                                      (lambda (self envelope)
                                        (define decision
                                          (verifier-decide (mas-envelope-payload envelope)))
                                        (hasheq 'status
                                                'ok
                                                'role
                                                'verifier
                                                'decision
                                                decision
                                                'payload
                                                (mas-envelope-payload envelope)))))])

;; ============================================================
;; Provides
;; ============================================================

(provide verifier-role?
         make-verifier-role
         verifier-decide)

(define (make-verifier-role)
  (verifier-role))

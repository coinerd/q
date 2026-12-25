#lang racket/base

;; runtime/context-assembly/completion-gate-telemetry.rkt — v1.03.12 P1 (T1-T4)
;;
;; Canonical bounded/redacted telemetry schema for the opt-in trusted
;; completion-verification gate. Every field is an enum, counter or boolean;
;; no tool arguments, payloads, messages, paths, check stdout or stable
;; fingerprints ever enter these events. Content digests stay exclusively in
;; the append-only completion.evidence session JSONL record.
;;
;; STABILITY: internal; CONSUMERS: set-task-state.rkt, tool-coordinator.rkt,
;; benchmarks/mission/runner.rkt, benchmarks/eval/v10311-offline-evaluation.rkt.

(require racket/list)

(provide completion-gate-telemetry-version
         completion-gate-telemetry-event-names
         completion-gate-telemetry-allowed-fields
         completion-gate-telemetry-event?
         make-completion-gate-event
         valid-completion-gate-event?
         completion-gate-claims)

(define completion-gate-telemetry-version "v1")

(define completion-gate-telemetry-event-names
  '("tool.completion-gate.refused"
    "tool.completion-gate.admitted"
    "tool.completion-gate.decision"
    "tool.completion-gate.evidence"))

(define completion-gate-telemetry-allowed-fields
  '(schema-version
    event
    task-complete
    completion-status
    evidence-present?
    binding-complete?
    attempts
    budget-exhausted?
    admitted?
    gate-enabled?
    task-complete-call?
    evidence-produced?
    preflight-reason?
    result
    preflight-reason
    verification-ms
    checks-count
    timed-out-checks))

(define (completion-gate-telemetry-event? name)
  (and (string? name)
       (member name completion-gate-telemetry-event-names) #t))

(define (bounded-value? v)
  (or (boolean? v)
      (not v)
      (and (exact-nonnegative-integer? v) (<= v 1000000000))
      (and (symbol? v) (member v '(task-complete model-claimed verification-failed
                                   verification-unavailable independently-verified
                                   pass fail unavailable
                                   budget-exhausted incomplete-binding
                                   revision-unavailable unsafe-check)))
      (and (string? v) (member v '("task-complete" "verification-failed"
                                   "verification-unavailable" "independently-verified"
                                   "budget-exhausted" "incomplete-binding"
                                   "revision-unavailable" "unsafe-check"
                                   "pass" "fail" "unavailable"))
           (<= (string-length v) 32))))

;; Construct a canonical allowlisted event. Unknown fields are dropped so an
;; unexpected caller cannot widen the redaction boundary; tests assert exact
;; field sets via valid-completion-gate-event?.
(define (make-completion-gate-event name fields)
  (unless (completion-gate-telemetry-event? name)
    (raise-argument-error 'make-completion-gate-event
                          "one of completion-gate-telemetry-event-names"
                          name))
  (unless (hash? fields)
    (raise-argument-error 'make-completion-gate-event "hash?" fields))
  (for/fold ([h (hasheq 'schema-version completion-gate-telemetry-version
                        'event name)])
            ([k (in-list (hash-keys fields))]
             #:when (and (memq k completion-gate-telemetry-allowed-fields)
                         (not (memq k '(schema-version event)))
                         (bounded-value? (hash-ref fields k))))
    (hash-set h k (hash-ref fields k))))

(define (valid-completion-gate-event? ev)
  (and (hash? ev)
       (completion-gate-telemetry-event? (hash-ref ev 'event #f))
       (equal? (hash-ref ev 'schema-version #f) completion-gate-telemetry-version)
       (for/and ([k (in-hash-keys ev)]
                 #:when (not (memq k '(schema-version event))))
         (and (memq k completion-gate-telemetry-allowed-fields)
              (bounded-value? (hash-ref ev k))))
       #t))

;; Bounded claim view for the offline evaluator: returns #f when no gate
;; decision event is present. Historical records therefore stay unavailable.
(define (strip-envelope e)
  (for/hasheq ([(k v) (in-hash e)] #:when (not (memq k '(name ts))))
    (values k v)))

(define (completion-gate-claims events)
  (define allowed
    (filter (lambda (e)
              (and (hash? e)
                   (valid-completion-gate-event? (strip-envelope e))
                   (member (hash-ref e 'event #f)
                           '("tool.completion-gate.refused" "tool.completion-gate.admitted"))))
            (if (list? events) events '())))
  (and (pair? allowed)
       (let* ([refused (filter (lambda (e) (equal? (hash-ref e 'event #f)
                                                   "tool.completion-gate.refused"))
                               allowed)]
              [admitted (filter (lambda (e) (equal? (hash-ref e 'event #f)
                                                    "tool.completion-gate.admitted"))
                                allowed)])
         (hasheq 'admitted
                 (length admitted)
                 'refused
                 (length refused)
                 'premature-claims
                 (length refused)
                 'status
                 (and (pair? refused)
                      (hash-ref (first refused) 'completion-status #f))))))

#lang racket/base

;; runtime/collaboration/delegation-acceptance.rkt — v1.03.00 W2 (#10255)
;;
;; C6 production-boundary adapter. It consults the existing, already-qualified
;; contribution authority for each delegated batch result and appends the
;; decision to the existing append-only task ledger. No new acceptance
;; semantics, no new storage format, no second verifier.
;;
;; SAFETY: a job result's own `success` flag is never used as verification.
;; The caller must supply an independent verifier; the default is
;; 'unavailable, which always yields rejection. Missing artifacts, missing
;; correlation ids and stale-guard rejection also prevent acceptance.
;;
;; Installation is opt-in through current-contribution-acceptor in
;; tools/builtins/spawn-coordinator.rkt. Default remains #f, so feature-off
;; behavior is byte-identical to v1.02.10. Activation is W4 (#10257).

(require racket/base
         racket/string
         (only-in "contribution.rkt"
                  classify-child-outcome
                  evaluate-acceptance
                  contribution-decision-event)
         (only-in "../task-memory/task-ledger-store.rkt"
                  append-task-ledger-event!
                  task-ledger-enabled?)
         (only-in "../task-memory/outcome-capture.rkt" make-capture-context))

(provide make-delegation-acceptor
         default-delegation-verifier
         safe-contribution-evidence)

;; Fail-closed verifier: unavailable evidence is never approval.
(define (default-delegation-verifier _job-result)
  'unavailable)

(define (nonempty-string? v)
  (and (string? v) (> (string-length (string-trim v)) 0)))

;; Build only bounded, secret-safe fields from a batch job result. Raw child
;; content is deliberately excluded: it is the tool-result content channel,
;; not ledger evidence.
(define (safe-contribution-evidence job-result)
  (hasheq 'terminal-status
          (let ([s (hash-ref job-result 'terminalStatus "failed")]) (if (string? s) s "failed"))
          'artifact-present?
          (eq? #t (hash-ref job-result 'resultPresent? #f))
          'artifact-digest
          (let ([d (hash-ref job-result 'contentDigest "")]) (if (string? d) d ""))
          'child-id
          (let ([c (hash-ref job-result 'childId "")]) (if (string? c) c ""))
          'job-id
          (let ([j (hash-ref job-result 'jobId "")]) (if (string? j) j ""))))

;; A minimal safe capture context for call sites that do not have a live
;; session capture. All ids are bounded strings and the sequence is positive.
(define (context-for-job job-result #:session-seq [seq 1])
  (make-capture-context
   #:session-id (let ([v (hash-ref job-result 'sessionId "")]) (if (string? v) v ""))
   #:project-id "delegation"
   #:task-id (let ([v (hash-ref job-result 'jobId "")]) (if (string? v) v ""))
   #:parent-task-id #f
   #:branch-id "delegation"
   #:turn-id "delegation"
   #:request-id (let ([v (hash-ref job-result 'toolCallId "")]) (if (string? v) v ""))
   #:assembly-id "delegation"
   #:session-seq (if (exact-positive-integer? seq) seq 1)))

;; Create an acceptor procedure suitable for current-contribution-acceptor.
;; Returns a fresh safe hash for every job result; never mutates its input.
(define (make-delegation-acceptor #:cfg cfg
                                  #:session-dir session-dir
                                  #:verifier [verifier default-delegation-verifier]
                                  #:artifact-check
                                  [artifact-check
                                   (lambda (jr) (nonempty-string? (hash-ref jr 'contentDigest "")))]
                                  #:evidence-class [evidence-class 'deterministic-fixture]
                                  #:session-seq [session-seq 1])
  (lambda (job-result)
    (define evidence (safe-contribution-evidence job-result))
    (define outcome
      (classify-child-outcome (hash-ref evidence 'terminal-status)
                              (hash-ref job-result 'declaredFailure #f)
                              (hash-ref job-result 'providerAttempts #f)))
    (define verification-status
      (let ([v (verifier job-result)])
        (if (memq v '(verified unverified unavailable)) v 'unavailable)))
    (define term
      (hasheq 'outcome
              outcome
              'verification-status
              verification-status
              'artifact-present?
              (hash-ref evidence 'artifact-present? #f)
              'artifact-content-ok?
              (and (artifact-check job-result) #t)
              'correlation-match?
              (and (nonempty-string? (hash-ref evidence 'child-id))
                   (nonempty-string? (hash-ref evidence 'job-id)))
              'stale-guard
              'not-triggered))
    (define decision
      (cond
        [(evaluate-acceptance term) 'accepted]
        [(eq? verification-status 'unavailable) 'unavailable]
        [else 'rejected]))
    (define correlation-id
      (format "delegation:~a:~a" (hash-ref evidence 'job-id) (hash-ref evidence 'child-id)))
    (define appended?
      (and (task-ledger-enabled? cfg)
           (begin
             (append-task-ledger-event!
              session-dir
              (contribution-decision-event
               (context-for-job job-result #:session-seq session-seq)
               decision
               correlation-id
               #:worker-id (hash-ref evidence 'child-id)
               #:artifact-digest (hash-ref evidence 'artifact-digest)
               #:correlation-id correlation-id
               #:terminal-outcome outcome
               #:verification-method (if (eq? verification-status 'verified) 'independent-check 'none)
               #:fallback-rule 'reject-unverified
               #:evidence-class evidence-class
               #:claim-digest (hash-ref evidence 'artifact-digest)))
             #t)))
    (hasheq 'decision
            decision
            'outcome
            outcome
            'verification-status
            verification-status
            'correlation-id
            correlation-id
            'evidence-class
            evidence-class
            'ledger-appended?
            (and appended? #t))))

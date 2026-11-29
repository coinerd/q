#lang racket/base

;; @covers extensions/gsd/delivery-retry-decision.rkt
;; @speed fast
;; @suite unit-fast
;; @boundary unit

;; Pure retry-authorization detector. No fixture, journal, filesystem, process,
;; clock, parameter or network access: every case passes already-observed
;; values into the one production decision owner.

(require rackunit
         (only-in json jsexpr->string)
         (only-in "../extensions/gsd/delivery-outcome.rkt"
                  delivery-outcome
                  delivery-outcome-kind
                  delivery-outcome-data)
         (only-in "../extensions/gsd/delivery-retry-decision.rkt"
                  delivery-retry-decision
                  delivery-retry-decision?
                  delivery-retry-decision-status
                  delivery-retry-decision-reason
                  normalize-review-findings))

(define receipt
  (hasheq 'head (make-string 40 #\b) 'branch "campaign/w0" 'attempt-id "author-1" 'attempt-fence 4))

(define findings '("Fix quoted delimiters: a=b; findings: exact"))

(define valid (hash-set* receipt 'findings findings 'postmerge #f))

(define (status data [kind 'review-rejected] [r receipt])
  (delivery-retry-decision-status (delivery-retry-decision kind data r)))

(define (reason data [kind 'review-rejected] [r receipt])
  (delivery-retry-decision-reason (delivery-retry-decision kind data r)))

(test-case "typed receipt-bound rejection is eligible"
  (define d (delivery-retry-decision 'review-rejected valid receipt))
  (check-true (delivery-retry-decision? d))
  (check-eq? (delivery-retry-decision-status d) 'advance)
  (check-eq? (delivery-retry-decision-reason d) 'eligible))

(test-case "negative: mutated operator text does not change the typed decision"
  ;; The human-readable message is deliberately unrelated. It is not an input
  ;; to the decision at all; the typed payload from the same outcome is.
  (define outcome (delivery-outcome 'review-rejected "MUTATED WORDING" valid))
  (check-eq? (status (delivery-outcome-data outcome) (delivery-outcome-kind outcome)) 'advance)
  (check-eq? (reason (delivery-outcome-data outcome) (delivery-outcome-kind outcome)) 'eligible))

(test-case "negative: each stale receipt identity blocks"
  (for ([key '(head branch attempt-id attempt-fence)])
    (define stale (hash-set valid key (if (eq? key 'attempt-fence) 99 "stale")))
    (check-eq? (status stale) 'blocked)
    (check-eq? (reason stale) 'stale-identity)))

(test-case "negative: missing, blank and malformed findings block"
  (for ([v (list #f '() '("") '("ok" 7) 7)])
    (define data (hash-set valid 'findings v))
    (check-eq? (status data) 'blocked)
    (check-eq? (reason data) 'missing-findings)))

(test-case "negative: absent typed payload is malformed and never parsed as text"
  (define legacy-text (string-append "review-rejected: " (jsexpr->string valid)))
  (for ([v (list #f legacy-text '(review-rejected "x"))])
    (check-eq? (status v) 'blocked)
    (check-eq? (reason v) 'malformed-payload)))

(test-case "negative: malformed receipt or postmerge bit blocks"
  (check-eq? (status valid 'review-rejected #f) 'blocked)
  (check-eq? (reason valid 'review-rejected #f) 'malformed-payload)
  (for ([v (list 'absent "no" 1)])
    (check-eq? (status (hash-set valid 'postmerge v)) 'blocked)
    (check-eq? (reason (hash-set valid 'postmerge v)) 'malformed-payload)))

(test-case "negative: postmerge rejection is distinct from malformed/stale"
  (define data (hash-set valid 'postmerge #t))
  (check-eq? (status data) 'blocked)
  (check-eq? (reason data) 'postmerge))

(test-case "negative: wrong outcome kind cannot authorize"
  (check-eq? (status valid 'ok) 'blocked)
  (check-eq? (reason valid 'ok) 'kind-mismatch))

(test-case "refusal ordering is unchanged for combined mutations"
  ;; The original caller's malformed/stale conjunction runs findings and all
  ;; identity checks before the postmerge refusal, so combined mutations keep
  ;; that class. Shape wins over everything.
  (check-eq? (reason (hash-set (hash-set valid 'postmerge #t) 'head "stale")) 'stale-identity)
  (check-eq? (reason (hash-set (hash-set valid 'postmerge #t) 'findings '())) 'missing-findings)
  (check-eq? (reason (hash-set (hash-set valid 'findings '()) 'head "stale")) 'missing-findings)
  (check-eq? (reason (hash-set (hash-set valid 'postmerge 'absent) 'head "stale"))
             'malformed-payload))

(test-case "findings normalization accepts strings and non-empty string lists only"
  (check-equal? (normalize-review-findings " Fix it ") '(" Fix it "))
  (check-equal? (normalize-review-findings '("one" "two")) '("one" "two"))
  (check-false (normalize-review-findings "   "))
  (check-false (normalize-review-findings '()))
  (check-false (normalize-review-findings (list "one" #f))))

(test-case "corrected: missing or explicitly #f identity fields never authorize retry"
  ;; Historical characterization is retained in CL5-B1-QUALIFICATION.md; this
  ;; pins the reviewed semantic delta. Presence and equality are both required.
  (define no-identity (hash 'findings findings 'postmerge #f))
  (check-eq? (status no-identity 'review-rejected (hasheq)) 'blocked)
  (check-eq? (reason no-identity 'review-rejected (hasheq)) 'stale-identity)
  (define false-identity (hash-set* no-identity 'head #f 'branch #f 'attempt-id #f 'attempt-fence #f))
  (check-eq? (status false-identity 'review-rejected (hasheq)) 'blocked)
  (check-eq? (reason false-identity 'review-rejected (hasheq)) 'stale-identity)
  (define partial-receipt (hash 'head (make-string 40 #\b) 'branch "campaign/w0"))
  (define partial-data
    (hash-set* no-identity
               'head
               (make-string 40 #\b)
               'branch
               "campaign/w0"
               'attempt-id
               #f
               'attempt-fence
               #f))
  (check-eq? (status partial-data 'review-rejected partial-receipt) 'blocked)
  (check-eq? (reason partial-data 'review-rejected partial-receipt) 'stale-identity))

(test-case "corrected: whitespace-only findings inside a list are refused"
  ;; The scalar trim rule is now applied uniformly to list members.
  (check-false (normalize-review-findings "   "))
  (check-false (normalize-review-findings '("   ")))
  (check-false (normalize-review-findings (list "ok" "   ")))
  (check-eq? (status (hash-set valid 'findings '("   "))) 'blocked)
  (check-eq? (reason (hash-set valid 'findings '("   "))) 'missing-findings))

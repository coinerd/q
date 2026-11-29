#lang racket/base
;; Pure retry-authorization decision for typed review rejections.
;;
;; This module owns the eligibility judgment that used to be embedded in the
;; effectful review-checkpoint resolver. It decides only from already-observed
;; values: the delivery outcome kind, the typed rejection payload and the
;; durable receipt. It never reads or writes a journal, campaign record, lease,
;; fence counter, process, clock, parameter or network/filesystem resource.
;;
;; The result is deliberately named 'advance for compatibility with the A1
;; candidate contract, but it means ONLY "eligible to attempt resolution".
;; The caller still performs the authoritative durable checks and writes.

(require racket/string)

(provide delivery-retry-decision
         delivery-retry-decision?
         delivery-retry-decision-status
         delivery-retry-decision-reason
         normalize-review-findings)

;; status: 'advance (eligible to attempt resolution) or 'blocked
;; reason: 'eligible, 'kind-mismatch, 'malformed-payload, 'postmerge,
;;         'missing-findings or 'stale-identity
(struct retry-decision (status reason) #:transparent)

(define delivery-retry-decision? retry-decision?)
(define delivery-retry-decision-status retry-decision-status)
(define delivery-retry-decision-reason retry-decision-reason)

;; Findings normalization is owned here so the pure decision and the effectful
;; resolver share one implementation. A single non-empty string becomes a
;; one-element list; a non-empty list of non-empty strings is kept verbatim;
;; blank or non-string findings never authorize a retry.
(define (normalize-review-findings v)
  (cond
    [(and (string? v) (positive? (string-length (string-trim v)))) (list v)]
    [(and (list? v) (pair? v) (andmap (lambda (f) (and (string? f) (positive? (string-length f)))) v))
     v]
    [else #f]))

(define (receipt-identity-matches? data receipt)
  (for/and ([key '(head branch attempt-id attempt-fence)])
    (equal? (hash-ref data key #f) (hash-ref receipt key #f))))

;; delivery-retry-decision : symbol any/c any/c -> delivery-retry-decision?
;;
;; Check order is intentional and matches the previous effectful caller:
;; kind, payload shape, postmerge bit validity, findings, receipt identity,
;; then the postmerge refusal itself. A payload that is postmerge AND stale or
;; missing findings still takes the old combined malformed/stale class.
(define (delivery-retry-decision kind data receipt)
  (cond
    [(not (eq? kind 'review-rejected)) (retry-decision 'blocked 'kind-mismatch)]
    [(not (and (hash? data) (hash? receipt))) (retry-decision 'blocked 'malformed-payload)]
    [(not (boolean? (hash-ref data 'postmerge 'absent))) (retry-decision 'blocked 'malformed-payload)]
    [(not (normalize-review-findings (hash-ref data 'findings #f)))
     (retry-decision 'blocked 'missing-findings)]
    [(not (receipt-identity-matches? data receipt)) (retry-decision 'blocked 'stale-identity)]
    [(hash-ref data 'postmerge) (retry-decision 'blocked 'postmerge)]
    [else (retry-decision 'advance 'eligible)]))

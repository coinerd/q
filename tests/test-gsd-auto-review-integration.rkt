#lang racket/base
;; @speed fast
;; @suite extensions
;; @boundary integration
;; @covers extensions/gsd/delivery-finalize.rkt
;; @covers extensions/gsd/delivery-coordinator.rkt
;; @covers extensions/gsd/review-checkpoint.rkt
(require rackunit
         racket/file
         json
         "../extensions/gsd/campaign-state.rkt"
         "../extensions/gsd/campaign-repository.rkt"
         "../extensions/gsd/delivery-journal.rkt"
         "../extensions/gsd/delivery-finalize.rkt"
         "../extensions/gsd/delivery-coordinator.rkt"
         (only-in "../extensions/gsd/review-checkpoint.rkt" resolve-review-checkpoint!)
         (only-in "../extensions/gsd/delivery-retry-decision.rkt"
                  delivery-retry-decision
                  delivery-retry-decision-status
                  delivery-retry-decision-reason)
         (only-in "../extensions/gsd/delivery-finalize.rkt" current-gsd-review-infra-retry-limit)
         (only-in "../extensions/gsd/campaign-result.rkt"
                  campaign-result?
                  campaign-result-status
                  campaign-result-findings)
         "../extensions/gsd/policy.rkt")
(define manifest (make-campaign-manifest 1 "w0" '() '() "constraints"))
(define plan (campaign-manifest-hash manifest))
(define receipt
  (hasheq 'repo
          "/repo"
          'branch
          "campaign/w0"
          'head
          (make-string 40 #\b)
          'tree
          (make-string 40 #\c)
          'origin
          "https://github.com/example/q.git"
          'verified-at
          1
          'evidence
          "genuine Verify"
          'attempt-id
          "author-1"
          'attempt-fence
          4))
(define rejection
  (hash-set* receipt
             'findings
             '("Fix quoted delimiters: a=b; findings: exact\nsecond line")
             'postmerge
             #f))
(define (fixture f)
  (define root (make-temporary-file "auto-review-integration-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (define rec
       (make-campaign-record
        plan
        manifest
        (list (make-campaign-wave 0 "w0" 'awaiting-delivery 1 (campaign-attempt "author-1" 4 0)))
        #f
        4
        'test
        0
        0))
     (persist-campaign! root rec)
     (record-delivery-receipt! root plan 0 receipt)
     (f root rec))
   (lambda () (delete-directory/files root))))
(define (checkpoint root rec data)
  (run-coordinator-checkpoint root
                              plan
                              (car (campaign-record-waves rec))
                              "pending"
                              (lambda (_root _plan _wave)
                                (delivery-outcome 'review-rejected (review-rejected-message data)))
                              #:on-cancel (lambda (_) 'cancelled)
                              #:on-advance (lambda () 'retry)
                              #:on-blocked (lambda (_) 'blocked)))
(module+ test
  (test-case "real coordinator rejection checkpoint persists ordinary retry plus verbatim findings"
    (fixture (lambda (root rec)
               (check-equal? (checkpoint root rec rejection) 'retry)
               (define live (load-campaign-record root plan))
               (check-equal? (campaign-wave-status (car (campaign-record-waves live))) 'failed)
               (define journal (load-delivery-journal root plan 0))
               (check-equal? (hash-ref journal 'review-rejection-count 0) 1)
               (check-equal? (hash-ref (hash-ref journal 'review-rejection (hash)) 'findings #f)
                             (hash-ref rejection 'findings)))))
  (test-case "typed rejection authorizes regardless of the operator message wording"
    ;; Red-first wording mutation: the operator text is deliberately unrelated.
    ;; Authorization comes ONLY from the typed payload on the delivery outcome.
    (fixture (lambda (root rec)
               (define outcome (delivery-outcome 'review-rejected "MUTATED WORDING" rejection))
               (check-equal? (run-coordinator-checkpoint root
                                                         plan
                                                         (car (campaign-record-waves rec))
                                                         "pending"
                                                         (lambda (_d _p _w) outcome)
                                                         #:on-cancel (lambda (_) 'cancelled)
                                                         #:on-advance (lambda () 'retry)
                                                         #:on-blocked (lambda (_) 'blocked))
                             'retry)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'failed))))

  (test-case "typed rejection payload identity still guards the retry"
    ;; The typed payload is authoritative but NOT trusted blindly: a payload
    ;; whose identity does not match the durable receipt refuses exactly like
    ;; the legacy message path.
    (fixture (lambda (root rec)
               (define stale-data (hash-set rejection 'head (make-string 40 #\d)))
               (define outcome
                 (delivery-outcome 'review-rejected (review-rejected-message stale-data) stale-data))
               (check-equal? (run-coordinator-checkpoint root
                                                         plan
                                                         (car (campaign-record-waves rec))
                                                         "pending"
                                                         (lambda (_d _p _w) outcome)
                                                         #:on-cancel (lambda (_) 'cancelled)
                                                         #:on-advance (lambda () 'retry)
                                                         #:on-blocked (lambda (_) 'blocked))
                             'blocked)
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0))))

  (test-case "blocked typed rejection carries findings without message parsing"
    ;; The typed findings ride the blocked outcome's typed payload all the way
    ;; into the campaign result, so no consumer has to parse the JSON message.
    (fixture (lambda (root rec)
               (define blocked #f)
               (parameterize ([current-gsd-wave-review-rejection-retries 0])
                 (run-coordinator-checkpoint
                  root
                  plan
                  (car (campaign-record-waves rec))
                  "pending"
                  (lambda (_d _p _w) (delivery-outcome 'review-rejected "MUTATED WORDING" rejection))
                  #:on-cancel (lambda (_) 'cancelled)
                  #:on-advance (lambda () 'retry)
                  #:on-blocked (lambda (v)
                                 (set! blocked v)
                                 'blocked)))
               (check-true (campaign-result? blocked))
               (check-eq? (campaign-result-status blocked) 'wave-blocked)
               (check-equal? (campaign-result-findings blocked) (hash-ref rejection 'findings)))))

  (test-case "cancel, exhausted retry, stale identity, and postmerge never reenter implementation"
    (for ([mode '(cancel exhausted stale postmerge malformed)])
      (fixture
       (lambda (root rec)
         (when (eq? mode 'cancel)
           (set-campaign-cancellation! rec (make-campaign-cancellation "operator" 0))
           (persist-campaign! root rec))
         (define data
           (case mode
             [(stale) (hash-set rejection 'head (make-string 40 #\d))]
             [(postmerge) (hash-set rejection 'postmerge #t)]
             [(malformed) (hash-set rejection 'findings '())]
             [else rejection]))
         (define result
           (parameterize ([current-gsd-wave-review-rejection-retries (if (eq? mode 'exhausted) 0 1)])
             (checkpoint root rec data)))
         (check-equal? result (if (eq? mode 'cancel) 'cancelled 'blocked))
         (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0) 0)))))
  (test-case "journal-first crash window rederives persisted retry without a second reviewer"
    (fixture (lambda (root rec)
               (record-review-rejection! root
                                         plan
                                         0
                                         #:findings (hash-ref rejection 'findings)
                                         #:expected-attempt-id "author-1"
                                         #:expected-fence 4
                                         #:max-rejection-retries 1)
               (check-equal? (run-coordinator-checkpoint
                              root
                              plan
                              (car (campaign-record-waves rec))
                              "pending"
                              (lambda (_d _p _w)
                                (error 'test "durable rejection must replay without dispatch"))
                              #:on-advance (lambda () 'retry)
                              #:on-blocked (lambda (_) 'blocked))
                             'retry)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'failed)
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count)
                             1))))
  (test-case "infrastructure failure does not consume rejection budget"
    ;; BUG-0084: a typed review-infra outcome relaunches the review from the
    ;; separate durable per-round budget; only exhaustion stops blocked. The
    ;; rejection budget is never touched in either case.
    (fixture
     (lambda (root rec)
       (define (infra reason)
         (run-coordinator-checkpoint root
                                     plan
                                     (car (campaign-record-waves rec))
                                     "pending"
                                     (lambda (_d _p _w) (delivery-outcome 'review-infra reason))
                                     #:on-advance (lambda () 'retry)
                                     #:on-blocked (lambda (_) 'blocked)))
       (parameterize ([current-gsd-review-infra-retry-limit 1])
         (check-equal? (infra "timeout") 'retry)
         (check-equal? (infra "timeout again") 'blocked))
       (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0) 0))))

  (test-case "extracted pure decision and effectful resolver agree on the authorization matrix"
    (define malformed-message "malformed or stale review rejection checkpoint; no retry authorized")
    (define postmerge-message
      "postmerge binding review rejected: artifact repair unsupported; merged source is not rewound")
    (define cases
      (list (list 'eligible rejection 'advance #t 1)
            (list 'stale (hash-set rejection 'head (make-string 40 #\d)) 'blocked malformed-message 0)
            (list 'missing-findings (hash-set rejection 'findings '()) 'blocked malformed-message 0)
            (list 'postmerge (hash-set rejection 'postmerge #t) 'blocked postmerge-message 0)
            (list 'postmerge-stale
                  (hash-set (hash-set rejection 'postmerge #t) 'head (make-string 40 #\d))
                  'blocked
                  malformed-message
                  0)
            (list 'postmerge-missing-findings
                  (hash-set (hash-set rejection 'postmerge #t) 'findings '())
                  'blocked
                  malformed-message
                  0)
            (list 'absent-payload #f 'blocked malformed-message 0)))
    (for ([row (in-list cases)])
      (define label (list-ref row 0))
      (define data (list-ref row 1))
      (define expected-status (list-ref row 2))
      (define expected-result (list-ref row 3))
      (define expected-count (list-ref row 4))
      (fixture (lambda (root rec)
                 (define durable-receipt (hash-ref (load-delivery-journal root plan 0) 'receipt #f))
                 (define decision (delivery-retry-decision 'review-rejected data durable-receipt))
                 (define tag (format "~a" label))
                 (check-eq? (delivery-retry-decision-status decision) expected-status tag)
                 (define resolved (resolve-review-checkpoint! root plan 0 data))
                 (check-equal? resolved expected-result tag)
                 (check-equal?
                  (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                  expected-count
                  tag)))))

  (test-case "typed accessor corruption never parses the human-readable message"
    (fixture (lambda (root rec)
               (define legacy-text (review-rejected-message rejection))
               ;; A typed outcome whose data is a string is corruption, not a legacy
               ;; caller. The dated reader must not rescue it from the message text.
               (define corrupted (delivery-outcome 'review-rejected legacy-text legacy-text))
               (check-equal? (run-coordinator-checkpoint root
                                                         plan
                                                         (car (campaign-record-waves rec))
                                                         "pending"
                                                         (lambda (_d _p _w) corrupted)
                                                         #:on-cancel (lambda (_) 'cancelled)
                                                         #:on-advance (lambda () 'retry)
                                                         #:on-blocked (lambda (_) 'blocked))
                             'blocked)
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0))))

  (test-case "the dated message reader still authorizes legacy external callers"
    (fixture (lambda (root rec)
               (define legacy-text (review-rejected-message rejection))
               (define outcome (delivery-outcome 'review-rejected legacy-text))
               (check-false (delivery-outcome-data outcome))
               (check-equal? (run-coordinator-checkpoint root
                                                         plan
                                                         (car (campaign-record-waves rec))
                                                         "pending"
                                                         (lambda (_d _p _w) outcome)
                                                         #:on-cancel (lambda (_) 'cancelled)
                                                         #:on-advance (lambda () 'retry)
                                                         #:on-blocked (lambda (_) 'blocked))
                             'retry)
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             1))))

  (test-case "pure eligibility alone never advances durable campaign state"
    (fixture (lambda (root rec)
               (define decision (delivery-retry-decision 'review-rejected rejection receipt))
               (check-eq? (delivery-retry-decision-status decision) 'advance)
               (check-eq? (campaign-wave-status (car (campaign-record-waves rec))) 'awaiting-delivery)
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'awaiting-delivery))))

  (test-case "effect boundary refuses missing attempt identity before a durable rejection marker"
    ;; Negative control for the historical #f-default equality: the corrected
    ;; pure decision refuses first, and the journal write port still requires
    ;; a real pin.
    (fixture (lambda (root rec)
               (define message
                 (with-handlers ([exn:fail? exn-message])
                   (record-review-rejection! root
                                             plan
                                             0
                                             #:findings (hash-ref rejection 'findings)
                                             #:expected-attempt-id #f
                                             #:expected-fence 4
                                             #:max-rejection-retries 2)
                   "unexpected-success"))
               (check-true (regexp-match? #rx"expected attempt identity is missing" message))
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0)
               (check-eq? (campaign-wave-status (car (campaign-record-waves rec))) 'awaiting-delivery)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'awaiting-delivery))))

  (test-case "typed checkpoint refuses absent identity without durable effects"
    (fixture (lambda (root rec)
               (define data (hash-remove rejection 'attempt-id))
               (define outcome (delivery-outcome 'review-rejected "" data))
               (define result
                 (resolve-review-checkpoint! root
                                             plan
                                             0
                                             data
                                             (delivery-outcome-kind outcome)
                                             #:typed-source? #t))
               (check-true (string? result))
               (check-true (regexp-match? #rx"malformed or stale review rejection" result))
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0)
               (check-eq? (campaign-wave-status (car (campaign-record-waves rec))) 'awaiting-delivery)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'awaiting-delivery))))

  (test-case "typed checkpoint refuses whitespace-only findings without durable effects"
    (fixture (lambda (root rec)
               (define data (hash-set rejection 'findings '("   ")))
               (define result
                 (resolve-review-checkpoint! root plan 0 data 'review-rejected #:typed-source? #t))
               (check-true (string? result))
               (check-true (regexp-match? #rx"malformed or stale review rejection" result))
               (check-equal? (hash-ref (load-delivery-journal root plan 0) 'review-rejection-count 0)
                             0)
               (check-eq? (campaign-wave-status (car (campaign-record-waves rec))) 'awaiting-delivery)
               (check-equal?
                (campaign-wave-status (car (campaign-record-waves (load-campaign-record root plan))))
                'awaiting-delivery)))))

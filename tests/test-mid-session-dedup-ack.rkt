#lang racket/base

;; @speed slow
;; @suite runtime
;; @boundary integration

;; tests/test-mid-session-dedup-ack.rkt — RKT-F1-N1 (#10107): a NONTHROWING
;; failed backend result must not advance the session-owned dedup registry.
;; The failed id must be retried on the next eligible transition; only
;; acknowledged stores are marked persisted. No transaction/rollback or
;; durable resume is implied — this is in-memory progress for this session.

(require rackunit
         (only-in "../runtime/session/session-events.rkt"
                  maybe-persist-mid-session!
                  seed-mid-session-dedup!
                  current-mid-session-bridge-enabled)
         (only-in "../runtime/memory/conclusion-bridge.rkt"
                  current-conclusion-to-memory-bridge-enabled)
         (only-in "../runtime/memory/service.rkt" current-memory-backend)
         (only-in "../runtime/memory/protocol.rkt" memory-backend)
         (only-in "../runtime/memory/types.rkt" memory-item-id memory-result make-memory-error)
         (only-in "../runtime/context-assembly/task-conclusion.rkt" task-conclusion)
         (only-in (submod "../runtime/session/session-types.rkt" internal)
                  set-agent-session-task-conclusions!)
         (only-in "helpers/session-fixture.rkt" make-test-session))

(define rejected-result
  (memory-result #f #f (make-memory-error 'store-failed "transient failure" #t) (hasheq)))

;; Real recording backend: records every store attempt, returns a nonthrowing
;; failure on the first attempt for each item, then acknowledges the retry.
;; A rejected item is NOT added to the successful-store box.
(define (make-recording-backend #:attempts attempts
                                #:successes successes
                                #:fail-first? [fail-first? #f]
                                #:fail-ids [fail-ids #f]
                                #:failure [failure rejected-result])
  (define states (make-hash)) ; item id -> attempt count
  (memory-backend "recording"
                  (lambda (item)
                    (define id (memory-item-id item))
                    (set-box! attempts (cons id (unbox attempts)))
                    (define prior (hash-ref states id 0))
                    (cond
                      [(and (zero? prior) (or fail-first? (and fail-ids (member id fail-ids))))
                       (hash-set! states id 1)
                       failure]
                      [else
                       (hash-set! states id (add1 prior))
                       (set-box! successes (cons id (unbox successes)))
                       (memory-result #t id #f (hasheq))]))
                  (lambda (q) '())
                  (lambda (id p) (hasheq 'ok #f))
                  (lambda (id s) (hasheq 'ok #f))
                  (lambda (q) '())
                  (lambda () #t)
                  (lambda (p) (hasheq 'ok #f))))

(define (make-conclusion id)
  (task-conclusion id
                   (format "conclusion ~a" id)
                   'decision
                   'active
                   '()
                   (current-seconds)
                   '()
                   (hasheq)))

(define (with-bridges backend thunk)
  (parameterize ([current-mid-session-bridge-enabled #t]
                 [current-conclusion-to-memory-bridge-enabled #t]
                 [current-memory-backend backend])
    (thunk)))

;; ---------------------------------------------------------------------
;; RED: failed result leaves the id unmarked, so the next transition retries
;; ---------------------------------------------------------------------

(test-case "nonthrowing memory-result failure is retried, not marked persisted"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend (make-recording-backend #:attempts attempts #:successes successes #:fail-first? #t))
  (define sess (make-test-session #:dir "/tmp/q-dedup-ack-memory-result"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "retry-1")))
  (with-bridges backend
                (lambda ()
                  (maybe-persist-mid-session! sess 'exploration 'planning)
                  (check-equal? (length (unbox attempts)) 1 "first store was attempted")
                  (check-equal? (length (unbox successes)) 0 "first store was rejected")
                  ;; Current code marks the id after the rejected result, so this call
                  ;; drops the retry: RED is attempts = 1 instead of 2.
                  (maybe-persist-mid-session! sess 'planning 'implementation)
                  (check-equal? (length (unbox attempts)) 2 "failed store must be retried")
                  (check-equal? (length (unbox successes)) 1 "retry was acknowledged")
                  ;; Acknowledged ids are marked exactly once and are not replayed.
                  (maybe-persist-mid-session! sess 'implementation 'verification)
                  (check-equal? (length (unbox attempts)) 2 "acknowledged id must not replay"))))

(test-case "unknown nonthrowing failure shape '(error ...) is also retried"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend
    (make-recording-backend #:attempts attempts
                            #:successes successes
                            #:fail-first? #t
                            #:failure '(error "backend unavailable")))
  (define sess (make-test-session #:dir "/tmp/q-dedup-ack-error-shape"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "retry-2")))
  (with-bridges backend
                (lambda ()
                  (maybe-persist-mid-session! sess 'exploration 'planning)
                  (maybe-persist-mid-session! sess 'planning 'implementation)
                  (check-equal? (length (unbox attempts)) 2 "non-acknowledged return must be retried")
                  (check-equal? (length (unbox successes)) 1 "retry was acknowledged"))))

;; ---------------------------------------------------------------------
;; Controls: acknowledgment dedup, repeated events, and fork inheritance
;; ---------------------------------------------------------------------

(test-case "control: successful acknowledgment is marked once by repeated events"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend (make-recording-backend #:attempts attempts #:successes successes))
  (define sess (make-test-session #:dir "/tmp/q-dedup-ack-success"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "ack-1")))
  (with-bridges backend
                (lambda ()
                  (maybe-persist-mid-session! sess 'exploration 'planning)
                  (maybe-persist-mid-session! sess 'planning 'implementation)
                  (maybe-persist-mid-session! sess 'implementation 'verification)
                  (check-equal? (length (unbox successes)) 1 "one acknowledged store")
                  (check-equal? (length (unbox attempts)) 1 "no replay after acknowledgment"))))

(test-case "control: only acknowledged conclusions are marked, others retry"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend
    (make-recording-backend #:attempts attempts #:successes successes #:fail-ids '("conc_flaky-1")))
  (define sess (make-test-session #:dir "/tmp/q-dedup-ack-mixed"))
  (set-agent-session-task-conclusions! sess
                                       (list (make-conclusion "flaky-1") (make-conclusion "flaky-2")))
  (with-bridges backend
                (lambda ()
                  (maybe-persist-mid-session! sess 'exploration 'planning)
                  (check-equal? (length (unbox successes)) 1 "only the acknowledged item stored")
                  (maybe-persist-mid-session! sess 'planning 'implementation)
                  (check-equal? (length (unbox successes)) 2 "rejected item acknowledged after retry")
                  (check-equal? (length (unbox attempts)) 3 "acknowledged item must not replay")
                  (maybe-persist-mid-session! sess 'implementation 'verification)
                  (check-equal? (length (unbox attempts)) 3 "no replay after both acknowledgments"))))

(test-case "control: fork inherits only acknowledged dedup progress"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend (make-recording-backend #:attempts attempts #:successes successes))
  (define parent (make-test-session #:dir "/tmp/q-dedup-ack-parent"))
  (define child (make-test-session #:dir "/tmp/q-dedup-ack-child"))
  (define conclusions (list (make-conclusion "fork-1")))
  (set-agent-session-task-conclusions! parent conclusions)
  (set-agent-session-task-conclusions! child conclusions)
  (with-bridges
   backend
   (lambda ()
     (maybe-persist-mid-session! parent 'exploration 'planning)
     (check-equal? (length (unbox successes)) 1 "parent acknowledged")
     (seed-mid-session-dedup! parent child)
     (maybe-persist-mid-session! child 'exploration 'planning)
     (check-equal? (length (unbox attempts)) 1 "fork did not re-persist parent's item"))))

(test-case "control: sibling session keeps its own dedup state"
  (define attempts (box '()))
  (define successes (box '()))
  (define backend (make-recording-backend #:attempts attempts #:successes successes))
  (define sess-a (make-test-session #:dir "/tmp/q-dedup-ack-a"))
  (define sess-b (make-test-session #:dir "/tmp/q-dedup-ack-b"))
  (set-agent-session-task-conclusions! sess-a (list (make-conclusion "own-a")))
  (set-agent-session-task-conclusions! sess-b (list (make-conclusion "own-b")))
  (with-bridges
   backend
   (lambda ()
     (maybe-persist-mid-session! sess-a 'exploration 'planning)
     (maybe-persist-mid-session! sess-b 'exploration 'planning)
     (check-equal? (length (unbox successes)) 2 "sibling persisted its own conclusion"))))

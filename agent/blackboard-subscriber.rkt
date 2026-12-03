#lang racket/base

;; agent/blackboard-subscriber.rkt — Event bus subscriber for blackboard
;; STABILITY: evolving
;;
;; W4 (v0.99.7): Subscribe to event bus for zero-latency blackboard updates.
;; v0.99.13 W1 (G-2): Extracted log-replay and event-filtering logic to
;;   blackboard-follower.rkt.  This module retains the subscription lifecycle
;;   and re-exports follower symbols for backward compatibility.
;;
;; Design:
;;   - start-blackboard-subscriber!: subscribe, reset blackboard, return sub-id
;;   - stop-blackboard-subscriber!: clean unsubscribe
;;   - blackboard-relevant-event?: (moved to follower, re-exported)
;;   - rebuild-blackboard-from-log!: (moved to follower, re-exported)
;;   - event->reducer-hash: convert event? struct to reducer hash format
;;
;; Feature-gated via mas.blackboard.enabled (default false).
;; Exception isolation: subscriber errors don't crash the event bus.
;;
;; Part of MAS Schritt 4: Blackboard & Event Log (milestone #793).

(require racket/contract
         racket/match
         (only-in "../util/event/event.rkt" event? event-ev event-payload event-time)
         (only-in "../util/event/event-bus.rkt" subscribe! unsubscribe! event-bus?)
         "blackboard.rkt"
         "blackboard-reducer.rkt"
         "blackboard-follower.rkt")

;; ============================================================
;; Event Conversion
;; ============================================================

;; Convert an event? struct to the hash format the reducer expects.
;; The reducer expects: (hasheq 'event <symbol> 'data <hash> 'timestamp <number>)
(define (event->reducer-hash evt)
  (define ev-name (event-ev evt))
  (define sym-name
    (if (string? ev-name)
        (string->symbol ev-name)
        ev-name))
  (define payload (event-payload evt))
  (hasheq 'event
          sym-name
          'data
          (if (hash? payload)
              payload
              (hasheq))
          'timestamp
          (event-time evt)))

;; ============================================================
;; Subscription Lifecycle
;; ============================================================

;; RKT-F2 (#10073): explicit subscription ownership. The box holds the list
;; of active (sub-id . bus) registrations, or #f when none is active (the
;; singleton shape (sub-id . bus) remains a valid one-entry list, so the
;; single-runtime contract is unchanged). Every start registers; every stop
;; unsubscribes exactly what this module created — multiple subscriptions,
;; independent buses and teardown ordering cannot orphan a registration.
;;
;; R2 (#10097) characterization: `current-subscription` is a raw mutable box.
;; Every in-tree consumer is a test that unbox/es or set-box!es it; no
;; production module imports it. Encapsulation would break those consumers
;; and no explicit API decision exists, so the export stays untouched.
(define current-subscription (box #f))
(define subscription-ownership-lock (make-semaphore 1))
;; Internal owner index: (sub-id . bus) -> blackboard container created for
;; that registration. The exported box shape above is preserved as-is.
(define subscription-owners (make-hash))

;; Subscribe to the event bus for blackboard updates.
;; Resets the blackboard to empty before subscribing.
;; Returns the subscription ID.
(define (start-blackboard-subscriber! bus [bb (current-blackboard)])
  (when bb
    (reset-blackboard! bb))
  (define sub-id (subscribe! bus (make-blackboard-handler bb) #:filter blackboard-relevant-event?))
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entry (cons sub-id bus))
                         (hash-set! subscription-owners entry bb)
                         (set-box! current-subscription
                                   (cons entry (or (unbox current-subscription) '())))))
  sub-id)

;; Create the subscriber handler with exception isolation.
(define (make-blackboard-handler bb)
  (lambda (evt)
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning "blackboard-subscriber: error processing event: ~a"
                                              (exn-message e)))])
      (define reducer-hash (event->reducer-hash evt))
      (when bb
        (update-blackboard! (lambda (state) (apply-event state reducer-hash)) bb)))))

(define (detach-entries! entries)
  (for ([entry (in-list entries)])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (unsubscribe! (cdr entry) (car entry)))
    (hash-remove! subscription-owners entry)))

;; Unsubscribe from the event bus. With a bus argument, detaches only that
;; bus's registrations; without one, tears down EVERY owned registration.
(define (stop-blackboard-subscriber! [bus #f])
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entries (or (unbox current-subscription) '()))
                         (define targeted
                           (if bus
                               (filter (lambda (e) (eq? (cdr e) bus)) entries)
                               entries))
                         (detach-entries! targeted)
                         (define remaining
                           (if bus
                               (filter (lambda (e) (not (eq? (cdr e) bus))) entries)
                               '()))
                         (set-box! current-subscription (and (pair? remaining) remaining))
                         (void))))

;; R1 (#10097): exact-ownership teardown for a real session close. Detach only
;; registrations this module created for `bb`. On a shared bus the closing
;; session is not the only owner, so neither a global stop nor stop(bus) is
;; safe. A #f owner (blackboard disabled) is a no-op.
(define (stop-blackboard-subscription! bb)
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entries (or (unbox current-subscription) '()))
                         (define targeted
                           (if bb
                               (filter (lambda (e)
                                         (eq? (hash-ref subscription-owners e #f) bb))
                                       entries)
                               '()))
                         (define remaining
                           (filter (lambda (e) (not (memq e targeted))) entries))
                         (detach-entries! targeted)
                         (set-box! current-subscription (and (pair? remaining) remaining))
                         (void))))

;; ============================================================
;; Provides
;; ============================================================

(provide relevant-event-names
         current-subscription)

(provide (contract-out [blackboard-relevant-event? (-> any/c boolean?)]
                       [event->reducer-hash (-> event? hash?)]
                       [start-blackboard-subscriber!
                        (->* (event-bus?) (blackboard-container?) exact-nonnegative-integer?)]
                       [stop-blackboard-subscriber! (->* () (event-bus?) void?)]
                       [stop-blackboard-subscription! (-> (or/c blackboard-container? #f) void?)]
                       [rebuild-blackboard-from-log!
                        (->* (path-string?) (blackboard-container?) blackboard-state?)]))

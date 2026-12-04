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
;; RKT-F2-R1 (#10123): registration ownership belongs to the runtime that
;; creates the session, not to a global blackboard parameter. Entries record
;; both their blackboard and an optional session owner. The CLI registration
;; is claimed by the default session; secondary and forked sessions own their
;; own registrations. Closing one session must detach only its entry.
(define current-subscription (box #f))
(define subscription-ownership-lock (make-semaphore 1))
;; Internal owner index: (sub-id . bus) -> mutable subscription-info.
(struct subscription-info (bb owner) #:mutable #:transparent)
(define subscription-owners (make-hash))

(define (entry-info entry)
  (hash-ref subscription-owners entry #f))

;; Subscribe to the event bus for blackboard updates. #:owner names the
;; session whose lifetime owns this registration; #:reset? is #f when adding
;; a second registration for an already active blackboard.
;; Returns the subscription ID.
(define (start-blackboard-subscriber! bus
                                      [bb (current-blackboard)]
                                      #:owner [owner #f]
                                      #:reset? [reset? #t])
  (when (and bb reset?)
    (reset-blackboard! bb))
  (define sub-id (subscribe! bus (make-blackboard-handler bb) #:filter blackboard-relevant-event?))
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entry (cons sub-id bus))
                         (hash-set! subscription-owners entry (subscription-info bb owner))
                         (set-box! current-subscription
                                   (cons entry (or (unbox current-subscription) '())))))
  sub-id)

;; Claim the pre-existing CLI registration for one session. Returns #t when a
;; claim was made; #f when no unowned registration exists for this blackboard.
(define (claim-blackboard-subscription! bb owner)
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entries (or (unbox current-subscription) '()))
                         (define target
                           (for/first ([entry (in-list entries)]
                                       #:when (let ([info (entry-info entry)])
                                                (and info
                                                     (eq? (subscription-info-bb info) bb)
                                                     (not (subscription-info-owner info)))))
                             entry))
                         (when target
                           (set-subscription-info-owner! (entry-info target) owner))
                         (and target #t))))

(define (session-owns-blackboard-subscription? owner)
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (for/or ([entry (in-list (or (unbox current-subscription) '()))])
                           (define info (entry-info entry))
                           (and info (equal? (subscription-info-owner info) owner))))))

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
;; Legacy exact-blackboard teardown, retained for deployment tests and global
;; cleanup. Session close must use the owner-scoped function below instead.
(define (stop-blackboard-subscription! bb)
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entries (or (unbox current-subscription) '()))
                         (define targeted
                           (if bb
                               (filter (lambda (e)
                                         (let ([info (entry-info e)])
                                           (and info (eq? (subscription-info-bb info) bb))))
                                       entries)
                               '()))
                         (define remaining (filter (lambda (e) (not (memq e targeted))) entries))
                         (detach-entries! targeted)
                         (set-box! current-subscription (and (pair? remaining) remaining))
                         (void))))

;; RKT-F2-R1 (#10123): detach exactly the registration owned by one session.
;; Teardown never consults the ambient `current-blackboard`; an owner that has
;; no registration is an idempotent no-op.
(define (stop-blackboard-session-subscription! owner)
  (call-with-semaphore subscription-ownership-lock
                       (lambda ()
                         (define entries (or (unbox current-subscription) '()))
                         (define targeted
                           (filter (lambda (e)
                                     (let ([info (entry-info e)])
                                       (and info (equal? (subscription-info-owner info) owner))))
                                   entries))
                         (define remaining (filter (lambda (e) (not (memq e targeted))) entries))
                         (detach-entries! targeted)
                         (set-box! current-subscription (and (pair? remaining) remaining))
                         (void))))

;; ============================================================
;; Provides
;; ============================================================

(provide relevant-event-names
         current-subscription
         claim-blackboard-subscription!
         session-owns-blackboard-subscription?)

(provide (contract-out [blackboard-relevant-event? (-> any/c boolean?)]
                       [event->reducer-hash (-> event? hash?)]
                       [start-blackboard-subscriber!
                        (->i ([bus event-bus?])
                             ([bb blackboard-container?] #:owner [owner (or/c #f string? symbol?)]
                                                         #:reset? [reset? boolean?])
                             [result exact-nonnegative-integer?])]
                       [stop-blackboard-subscriber! (->* () (event-bus?) void?)]
                       [stop-blackboard-subscription! (-> (or/c blackboard-container? #f) void?)]
                       [stop-blackboard-session-subscription! (-> (or/c string? symbol?) void?)]
                       [rebuild-blackboard-from-log!
                        (->* (path-string?) (blackboard-container?) blackboard-state?)]))

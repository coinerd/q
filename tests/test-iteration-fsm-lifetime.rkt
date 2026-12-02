#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary unit
;; BOUNDARY: fsm

;; tests/test-iteration-fsm-lifetime.rkt — FLOW-F2 (#10068): FSM observation
;; lifetime. current-iteration-fsm-state must be invocation-scoped telemetry:
;; normal, exceptional, recursive and cancelled invocations must not leak
;; observation state past the invocation boundary. The parameter is
;; telemetry-only — no production code reads it for decisions.
;;
;; RED on 49ae004d5c: the loop SETs the ambient parameter without scoping, so
;; every exit path leaks the final/mid-flight observation to the calling
;; thread and to any later invocation.

(require rackunit
         racket/list
         "../agent/iteration/loop-config.rkt"
         "../agent/iteration/loop-state.rkt"
         "../runtime/iteration/fsm-types.rkt"
         (prefix-in ml: "../agent/iteration/main-loop.rkt")
         (only-in "../util/event/event-bus.rkt" make-event-bus)
         (only-in "../util/loop-result.rkt"
                  loop-result-termination-reason
                  loop-result-messages
                  make-loop-result)
         (only-in "../util/message/message.rkt" make-message)
         (only-in "../util/content/content-parts.rkt" make-text-part)
         (only-in "../runtime/iteration/directive.rkt" directive-stop)
         (only-in "../util/cancellation.rkt" make-cancellation-token cancel-token!))

;; ------------------------------------------------------------
;; Shared fake harness (same injected-operation pattern as
;; tests/test-agent-iteration-di.rkt)
;; ------------------------------------------------------------

(define (make-fake-loop
         #:run-provider-turn [run-provider-turn
                              (lambda (ctx prov bus reg ext-reg sid tid tok)
                                (make-loop-result (list (make-message "fake-response"
                                                                      #f
                                                                      'assistant
                                                                      'message
                                                                      (list (make-text-part "ok"))
                                                                      (current-seconds)
                                                                      (hasheq)))
                                                  'completed
                                                  (hasheq)))]
         #:interpret-step
         [interpret-step (lambda (step-res result new-msgs infra snapshot) (directive-stop result))]
         #:cancellation-token [token #f])
  (define bus (make-event-bus))
  (make-loop-config '()
                    #f
                    bus
                    #f
                    #f
                    "/tmp/test-fsm-lifetime-log"
                    "test-fsm-lifetime-session"
                    10
                    #:cancellation-token token
                    #:build-context-fn
                    (lambda (ctx ws ext-reg bus-arg sid iter #:session [session #f]) ctx)
                    #:run-provider-turn-fn run-provider-turn
                    #:interpret-step-fn interpret-step
                    #:ensure-working-set-fn (lambda (ws) ws)))

;; ------------------------------------------------------------
;; 1. Normal exit must not leak observation state
;; ------------------------------------------------------------

(test-case "normal completion restores ambient fsm observation"
  (define cfg (make-fake-loop))
  (define result (ml:run-iteration-loop/v2 cfg))
  (check-eq? (loop-result-termination-reason result) 'completed)
  ;; RED: ambient leaks the loop's final observation (state-complete).
  (check-eq? (state->symbol (ml:current-iteration-fsm-state))
             'idle
             "ambient observation must be invocation-scoped, not leaked"))

;; ------------------------------------------------------------
;; 2. Exceptional unwind must not leak mid-flight observation
;; ------------------------------------------------------------

(test-case "provider-turn exception restores ambient fsm observation"
  (define cfg
    (make-fake-loop #:run-provider-turn (lambda (ctx prov bus reg ext-reg sid tid tok)
                                          (error 'fake-provider "simulated provider failure"))))
  (check-exn exn:fail? (lambda () (ml:run-iteration-loop/v2 cfg)))
  ;; RED: ambient is left at provider-turn mid-flight after the unwind.
  (check-eq? (state->symbol (ml:current-iteration-fsm-state))
             'idle
             "exceptional unwind must not leak mid-flight observation"))

;; ------------------------------------------------------------
;; 3. Cancelled invocation must not leak stale observation
;; ------------------------------------------------------------

(test-case "cancelled invocation leaves no stale observation"
  (define token (make-cancellation-token))
  (cancel-token! token)
  (define cfg (make-fake-loop #:cancellation-token token))
  (define result (ml:run-iteration-loop/v2 cfg))
  (check-false (eq? (loop-result-termination-reason result) 'completed)
               "sanity: invocation must actually be cancelled")
  ;; RED: the cancellation exit path never reaches a terminal transition, so
  ;; the ambient parameter stays at provider-turn for a loop that is no
  ;; longer running.
  (check-eq? (state->symbol (ml:current-iteration-fsm-state))
             'idle
             "cancelled execution must not leak stale observation"))

;; ------------------------------------------------------------
;; 4. Nested invocation must not clobber the outer observation
;; ------------------------------------------------------------

(test-case "nested invocation observes its own scope, not the outer's leftover"
  (define inner-observed (box #f))
  (define outer-observed (box #f))
  (define (run-inner-loop)
    (define inner-cfg (make-fake-loop))
    (ml:run-iteration-loop/v2 inner-cfg))
  (define outer-turn
    (lambda (ctx prov bus reg ext-reg sid tid tok)
      ;; Outer provider turn runs a complete nested loop.
      (run-inner-loop)
      ;; Immediately after the nested invocation returns, the observation
      ;; must still describe the OUTER invocation (provider-turn), not the
      ;; nested loop's final state.
      (set-box! outer-observed (ml:current-iteration-fsm-state))
      (make-loop-result (list (make-message "outer-response"
                                            #f
                                            'assistant
                                            'message
                                            (list (make-text-part "outer"))
                                            (current-seconds)
                                            (hasheq)))
                        'completed
                        (hasheq))))
  (define outer-step (lambda (step-res result new-msgs infra snapshot) (directive-stop result)))
  (define cfg (make-fake-loop #:run-provider-turn outer-turn #:interpret-step outer-step))
  (define result (ml:run-iteration-loop/v2 cfg))
  (check-eq? (loop-result-termination-reason result) 'completed)
  ;; RED: the nested loop's final state leaks into the outer invocation.
  (check-eq? (state->symbol (unbox outer-observed))
             'provider-turn
             "outer invocation must keep its own observation across a nested loop"))

;; ------------------------------------------------------------
;; Controls: the parameter must still track transitions DURING an invocation
;; ------------------------------------------------------------

(test-case "control: observation tracks transitions during a live invocation"
  (define observed-during-turn (box #f))
  (define turn-probe
    (lambda (ctx prov bus reg ext-reg sid tid tok)
      (set-box! observed-during-turn (ml:current-iteration-fsm-state))
      (make-loop-result (list (make-message "probe"
                                            #f
                                            'assistant
                                            'message
                                            (list (make-text-part "probe"))
                                            (current-seconds)
                                            (hasheq)))
                        'completed
                        (hasheq))))
  (define cfg (make-fake-loop #:run-provider-turn turn-probe))
  (void (ml:run-iteration-loop/v2 cfg))
  (check-eq? (state->symbol (unbox observed-during-turn))
             'provider-turn
             "telemetry must still be observable inside the invocation"))

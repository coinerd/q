#lang racket/base

;; @speed fast  ;; @suite runtime
;; @boundary unit

;; BOUNDARY: integration

;; tests/test-tool-coordinator-duration.rkt — duration-ms accuracy tests
;; v0.29.17 W0: Verify tool-execution-end-event duration-ms is non-zero and
;; correlates with wall-clock time. The upper bound is RELATIVE to the elapsed
;; wall time of the call, so CI contention that slows an 80 ms sleep does not
;; masquerade as a fabricated or substantially inflated duration.

(require rackunit
         racket/list
         (only-in "../runtime/tool-coordinator.rkt" handle-tool-calls-pending)
         (only-in "../runtime/session/session-config.rkt" hash->session-config)
         (only-in "../tools/tool.rkt" make-tool make-tool-registry register-tool! make-success-result)
         (only-in "../tools/permission-gate.rkt" make-permissive-permission-config)
         (only-in "../util/message/protocol-types.rkt" make-message make-tool-call-part)
         (only-in "../util/ids.rkt" generate-id)
         (only-in "../util/event/event.rkt" event-event event-payload)
         "../util/event/event-bus.rkt")

;; ============================================================
;; Helpers
;; ============================================================

(define (make-sleep-tool ms)
  (make-tool
   "sleep"
   "Sleep for testing"
   (hasheq 'type "object" 'properties (hasheq 'ms (hasheq 'type "integer")) 'required '("ms"))
   (lambda (args _ctx)
     (define delay-ms (hash-ref args 'ms 0))
     (sleep (/ delay-ms 1000.0))
     (make-success-result (format "slept ~a ms" delay-ms)))))

(define (make-assistant-msg-with-sleep ms)
  (make-message (generate-id)
                #f
                'assistant
                'text
                (list (make-tool-call-part (generate-id) "sleep" (hasheq 'ms ms)))
                1000
                (hasheq)))

;; Small clock-resolution allowance. It is not a general upper-bound widening:
;; a reported duration must still fit inside the measured call window plus this
;; margin, so zero, fabricated or substantially inflated values remain rejected.
(define clock-margin-ms 25)
(define minimum-sleep-ms 40)

(define (duration-within-call-window? reported-ms elapsed-ms)
  (and (>= reported-ms minimum-sleep-ms) (<= reported-ms (+ elapsed-ms clock-margin-ms))))

;; ============================================================
;; duration-ms tests
;; ============================================================

(test-case "duration-ms is non-zero after tool execution"
  (define bus (make-event-bus))
  (define reg (make-tool-registry))
  (register-tool! reg (make-sleep-tool 50))
  (define collected-durations (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-event evt) "tool.execution.completed")
                  (define payload (event-payload evt))
                  (set-box! collected-durations
                            (cons (hash-ref payload 'durationMs 0) (unbox collected-durations))))))
  (define new-msgs (list (make-assistant-msg-with-sleep 50)))
  (handle-tool-calls-pending new-msgs
                             '()
                             #f
                             reg
                             bus
                             "test-session"
                             (format "/tmp/test-~a-dur.log" (random 1000000))
                             #f
                             (hash->session-config (hash))
                             #:permission-config (make-permissive-permission-config))
  (define durations (unbox collected-durations))
  (check-equal? (length durations) 1)
  (check-true (> (car durations) 0)))

(test-case "duration-ms correlates with the measured call window"
  (define bus (make-event-bus))
  (define reg (make-tool-registry))
  (register-tool! reg (make-sleep-tool 80))
  (define collected-durations (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-event evt) "tool.execution.completed")
                  (define payload (event-payload evt))
                  (set-box! collected-durations
                            (cons (hash-ref payload 'durationMs 0) (unbox collected-durations))))))
  (define new-msgs (list (make-assistant-msg-with-sleep 80)))
  (define start-ms (current-inexact-milliseconds))
  (handle-tool-calls-pending new-msgs
                             '()
                             #f
                             reg
                             bus
                             "test-session"
                             (format "/tmp/test-~a-dur.log" (random 1000000))
                             #f
                             (hash->session-config (hash))
                             #:permission-config (make-permissive-permission-config))
  (define elapsed-ms (- (current-inexact-milliseconds) start-ms))
  (define durations (unbox collected-durations))
  (check-equal? (length durations) 1)
  (define dur (car durations))
  (check-true (duration-within-call-window? dur elapsed-ms)
              (format "duration ~a ms outside measured ~a ms call window" dur elapsed-ms)))

(test-case "duration window helper rejects fabricated and inflated values"
  (check-false (duration-within-call-window? 0 200))
  (check-false (duration-within-call-window? 39 200))
  (check-false (duration-within-call-window? 1000 200))
  (check-false (duration-within-call-window? 226 200))
  (check-true (duration-within-call-window? 80 200))
  (check-true (duration-within-call-window? 225 200)))

(test-case "correlated completion carries stable call identity and result presence"
  (define bus (make-event-bus))
  (define reg (make-tool-registry))
  (register-tool! reg (make-sleep-tool 1))
  (define records (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-event evt) "tool.execution.correlated-completed")
                  (set-box! records (cons (event-payload evt) (unbox records))))))
  (define message (make-assistant-msg-with-sleep 1))
  (handle-tool-calls-pending (list message)
                             '()
                             #f
                             reg
                             bus
                             "test-session"
                             (format "/tmp/test-~a-correlated.log" (random 1000000))
                             #f
                             (hash->session-config (hash))
                             #:permission-config (make-permissive-permission-config))
  (check-equal? (length (unbox records)) 1)
  (define payload (car (unbox records)))
  (check-true (string? (hash-ref payload 'tool-call-id #f)))
  (check-not-equal? (hash-ref payload 'tool-call-id) "")
  (check-equal? (hash-ref payload 'tool-name) "sleep")
  (check-true (hash-ref payload 'result-present? #f))
  (check-equal? (hash-ref payload 'result-summary) 'completed))

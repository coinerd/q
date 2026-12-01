#lang racket/base

;; @speed fast  ;; @suite runtime

;; BOUNDARY: contract

;; tests/test-tool-dispatch-watchdog.rkt — D1 remediation (issue #9351)
;;
;; Incident 01M05MCKP: tool dispatch lost between iteration.decision and
;; tool.execution.started with no deadline — the turn stayed open for 92
;; minutes while the TUI remained responsive. Trace evidence: 35×
;; tool.call.started vs 34× tool.execution.started.
;;
;; The watchdog runs coordinator phases 1+2 on a worker thread with a
;; bounded pre-start deadline. If execution never starts (publish! is
;; synchronous fan-out, so a blocked subscriber stalls the first
;; tool.execution.updated emit exactly like the incident), the coordinator
;; emits tool.dispatch.timeout and synthesizes error tool-results for every
;; @boundary integration
;; pending call so the turn recovers instead of hanging forever.

(require racket/file
         racket/list
         racket/string
         rackunit
         rackunit/text-ui
         (only-in "../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../util/event/event.rkt" event-event event-payload)
         (only-in "../tools/tool.rkt" make-tool make-tool-registry register-tool! make-success-result)
         (only-in "../runtime/session/session-config.rkt" hash->session-config)
         (only-in "../extensions/api.rkt"
                  extension-registry?
                  make-extension-registry
                  register-extension!
                  extension)
         (only-in "../extensions/hooks.rkt" hook-block)
         (only-in "../util/message/protocol-types.rkt"
                  make-message
                  make-tool-call-part
                  message-content
                  tool-result-part?
                  tool-result-part-is-error?
                  tool-result-part-content)
         (only-in "../util/ids.rkt" generate-id)
         (only-in "../tools/permission-gate.rkt"
                  make-default-permission-config
                  make-permissive-permission-config)
         (only-in "../runtime/tool-coordinator.rkt"
                  handle-tool-calls-pending/outcome
                  tool-batch-outcome?
                  tool-batch-outcome-current-result-messages
                  tool-batch-outcome-effective-current-calls
                  current-tool-dispatch-timeout-ms))

;; ── helpers (mirrors tests/test-arch-01-regression.rkt) ──

(define (make-echo-tool)
  (make-tool "echo"
             "Echo tool for testing"
             (hasheq 'type "object" 'properties (hasheq) 'required '())
             (lambda (args _ctx) (make-success-result "ok"))))

(define (make-assistant-msg-with-call [tool-name "echo"])
  (make-message (generate-id)
                #f
                'assistant
                'text
                (list (make-tool-call-part (generate-id) tool-name (hasheq)))
                1000
                (hasheq)))

(define (first-error-text msg)
  (define part
    (findf (lambda (p) (and (tool-result-part? p) (tool-result-part-is-error? p)))
           (message-content msg)))
  (and part (tool-result-part-content part)))

;; ── D1: pre-start dispatch deadline ──

(define watchdog-suite
  (test-suite "tool dispatch watchdog (D1, issue #9351)"

    (test-case "coordinator recovers when execution never starts"
      ;; Simulate the incident: a bus subscriber blocks the first
      ;; tool.execution.updated publish (synchronous fan-out), so the batch
      ;; never starts executing. With a 100ms dispatch deadline the
      ;; coordinator must return synthetic error results and emit
      ;; tool.dispatch.timeout instead of blocking forever.
      (define bus (make-event-bus))
      (define release-sem (make-semaphore))
      (define captured '())
      (subscribe! bus
                  (lambda (evt)
                    (cond
                      ;; Block the worker far beyond the deadline. The semaphore is
                      ;; posted at the end of the test so no thread lingers.
                      [(equal? (event-event evt) "tool.execution.updated") (sync release-sem)]
                      [else (set! captured (cons (format "~a" (event-event evt)) captured))])))
      (define reg (make-tool-registry))
      (register-tool! reg (make-echo-tool))
      (define log-path (make-temporary-file "q-watchdog-~a.log"))
      (define start-ms (current-inexact-milliseconds))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 100])
          (handle-tool-calls-pending/outcome (list (make-assistant-msg-with-call))
                                             '()
                                             #f
                                             reg
                                             bus
                                             "watchdog-test"
                                             log-path
                                             #f
                                             (hash->session-config (hash))
                                             #:permission-config
                                             (make-permissive-permission-config))))
      (define elapsed-ms (- (current-inexact-milliseconds) start-ms))
      (semaphore-post release-sem)
      ;; Must return an outcome quickly, not hang.
      (check-true (< elapsed-ms 5000) (format "watchdog recovery too slow: ~ams" elapsed-ms))
      (check-true (tool-batch-outcome? outcome))
      ;; The pending call is answered with a synthetic error tool-result so
      ;; the model can react and the turn continues (no orphaned tool_calls).
      (define result-msgs (tool-batch-outcome-current-result-messages outcome))
      (check-equal? (length result-msgs) 1)
      (define err-text (first-error-text (car result-msgs)))
      (check-true (and err-text (regexp-match? #rx"dispatch" (format "~a" err-text)))
                  (format "expected dispatch-timeout error text, got: ~a" err-text))
      ;; Diagnostic event must be observable on the bus.
      (check-not-false (member "tool.dispatch.timeout" captured)
                       (format "tool.dispatch.timeout not emitted; captured: ~a" captured))
      ;; Synthetic results must be persisted to the log as well.
      (check-true (regexp-match? #rx"dispatch" (file->string log-path)))
      (delete-file log-path))

    (test-case "normal execution is unaffected by the watchdog"
      ;; With a generous deadline and no blocked subscriber the batch runs
      ;; normally: real (non-error) results, no timeout event.
      (define bus (make-event-bus))
      (define captured '())
      (subscribe! bus (lambda (evt) (set! captured (cons (event-event evt) captured))))
      (define reg (make-tool-registry))
      (register-tool! reg (make-echo-tool))
      (define log-path (make-temporary-file "q-watchdog-ok-~a.log"))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 5000])
          (handle-tool-calls-pending/outcome (list (make-assistant-msg-with-call))
                                             '()
                                             #f
                                             reg
                                             bus
                                             "watchdog-ok"
                                             log-path
                                             #f
                                             (hash->session-config (hash))
                                             #:permission-config
                                             (make-permissive-permission-config))))
      (check-true (tool-batch-outcome? outcome))
      (define result-msgs (tool-batch-outcome-current-result-messages outcome))
      (check-equal? (length result-msgs) 1)
      (check-false (first-error-text (car result-msgs)) "echo result must not be an error")
      (check-false (member "tool.dispatch.timeout" captured))
      (delete-file log-path))

    (test-case "dispatch deadline of 0 disables the watchdog"
      ;; Legacy behavior: no deadline, no synthetic results.
      (define bus (make-event-bus))
      (define reg (make-tool-registry))
      (register-tool! reg (make-echo-tool))
      (define log-path (make-temporary-file "q-watchdog-off-~a.log"))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 0])
          (handle-tool-calls-pending/outcome (list (make-assistant-msg-with-call))
                                             '()
                                             #f
                                             reg
                                             bus
                                             "watchdog-off"
                                             log-path
                                             #f
                                             (hash->session-config (hash))
                                             #:permission-config
                                             (make-permissive-permission-config))))
      (check-true (tool-batch-outcome? outcome))
      (check-false (first-error-text (car (tool-batch-outcome-current-result-messages outcome))))
      (delete-file log-path))

    ;; ── FLOW-F1 (#10062): timeout revokes dispatch authority ──

    (test-case "timeout revokes dispatch authority: zero late execution, no duplicate durable results"
      ;; After the watchdog answers every pending call with a synthetic
      ;; error, the unstalled worker must neither execute the batch nor
      ;; append a second durable result for the same tool_call_id.
      (define bus (make-event-bus))
      (define release-sem (make-semaphore))
      (define executions (box 0))
      (define counter-tool
        (make-tool "count"
                   "Counting tool for late-execution detection"
                   (hasheq 'type "object" 'properties (hasheq) 'required '())
                   (lambda (_args _ctx)
                     (set-box! executions (add1 (unbox executions)))
                     (make-success-result "ran"))))
      (subscribe! bus
                  (lambda (evt)
                    (when (equal? (event-event evt) "tool.execution.updated")
                      (sync release-sem))))
      (define reg (make-tool-registry))
      (register-tool! reg counter-tool)
      (define call-id (generate-id))
      (define log-path (make-temporary-file "q-revoke-~a.log"))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 100])
          (handle-tool-calls-pending/outcome
           (list (make-message (generate-id)
                               #f
                               'assistant
                               'text
                               (list (make-tool-call-part call-id "count" (hasheq)))
                               1000
                               (hasheq)))
           '()
           #f
           reg
           bus
           "revoke-test"
           log-path
           #f
           (hash->session-config (hash))
           #:permission-config (make-permissive-permission-config))))
      ;; The watchdog answered synthetically.
      (define synthetic-msgs (tool-batch-outcome-current-result-messages outcome))
      (check-equal? (length synthetic-msgs) 1)
      (define err-text (first-error-text (car synthetic-msgs)))
      (check-true (and err-text (regexp-match? #rx"dispatch" (format "~a" err-text))))
      ;; Release the stalled worker and give it time to retire.
      (semaphore-post release-sem)
      (sleep 0.3)
      ;; Zero late execution: the revoked batch must never run.
      (check-equal? (unbox executions) 0 "revoked dispatch executed the tool after the timeout")
      ;; No duplicate durable results: exactly one log entry carries the id.
      (define entries-with-call
        (filter (lambda (line) (string-contains? line call-id)) (file->lines log-path)))
      (check-equal? (length entries-with-call)
                    1
                    "duplicate durable tool-result for the same tool_call_id")
      (delete-file log-path))

    (test-case "start wins the race: scheduler owns started tools (control)"
      ;; The claim happens before execution; once it wins, the deadline
      ;; must NOT synthesize results — the scheduler owns the batch until
      ;; completion, however long the tool blocks.
      (define bus (make-event-bus))
      (define captured '())
      (subscribe! bus (lambda (evt) (set! captured (cons (event-event evt) captured))))
      (define release-sem (make-semaphore))
      (define executions (box 0))
      (define blocked-tool
        (make-tool "slow"
                   "Blocking tool for start-wins control"
                   (hasheq 'type "object" 'properties (hasheq) 'required '())
                   (lambda (_args _ctx)
                     (set-box! executions (add1 (unbox executions)))
                     (sync release-sem)
                     (make-success-result "ran"))))
      ;; Post the semaphore while the coordinator call is in flight. The
      ;; 250ms deadline leaves >10× headroom over the fast claim on a
      ;; loaded runner; the poster fires at 0.5s — well past the deadline
      ;; but far inside the unbounded scheduler-owned wait.
      (thread (lambda ()
                (sleep 0.5)
                (semaphore-post release-sem)))
      (define reg (make-tool-registry))
      (register-tool! reg blocked-tool)
      (define log-path (make-temporary-file "q-startwins-~a.log"))
      (define start-ms (current-inexact-milliseconds))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 250])
          (handle-tool-calls-pending/outcome (list (make-assistant-msg-with-call "slow"))
                                             '()
                                             #f
                                             reg
                                             bus
                                             "start-wins"
                                             log-path
                                             #f
                                             (hash->session-config (hash))
                                             #:permission-config
                                             (make-permissive-permission-config))))
      (define elapsed-ms (- (current-inexact-milliseconds) start-ms))
      ;; The tool ran to completion, not the watchdog deadline.
      (check-true (>= elapsed-ms 450) (format "returned before tool finished: ~ams" elapsed-ms))
      (check-equal? (unbox executions) 1 "started tool must execute exactly once")
      (check-false (first-error-text (car (tool-batch-outcome-current-result-messages outcome))))
      (check-false (member "tool.dispatch.timeout" captured))
      (delete-file log-path))

    (test-case "permission-blocked batch never trips the watchdog (control)"
      ;; A hook-blocked batch never dispatches execution; even a tiny
      ;; deadline must yield the blocked results, no timeout, zero runs.
      (define bus (make-event-bus))
      (define captured '())
      (subscribe! bus (lambda (evt) (set! captured (cons (event-event evt) captured))))
      (define executions (box 0))
      (define counted-tool
        (make-tool "count"
                   "Counting tool for blocked-batch control"
                   (hasheq 'type "object" 'properties (hasheq) 'required '())
                   (lambda (_args _ctx)
                     (set-box! executions (add1 (unbox executions)))
                     (make-success-result "ran"))))
      (define reg (make-tool-registry))
      (register-tool! reg counted-tool)
      (define ext-reg (make-extension-registry))
      (register-extension!
       ext-reg
       (extension "block-ext"
                  "0.1"
                  "1.0"
                  (hasheq 'tool-call (lambda (_payload) (hook-block "blocked for testing")))))
      (define log-path (make-temporary-file "q-blocked-~a.log"))
      (define outcome
        (parameterize ([current-tool-dispatch-timeout-ms 50])
          (handle-tool-calls-pending/outcome (list (make-assistant-msg-with-call "count"))
                                             '()
                                             ext-reg
                                             reg
                                             bus
                                             "blocked-control"
                                             log-path
                                             #f
                                             (hash->session-config (hash))
                                             #:permission-config
                                             (make-permissive-permission-config))))
      (check-true (tool-batch-outcome? outcome))
      (check-equal? (length (tool-batch-outcome-current-result-messages outcome)) 1)
      (define blocked-text
        (first-error-text (car (tool-batch-outcome-current-result-messages outcome))))
      (check-true (and blocked-text (regexp-match? #rx"blocked" (format "~a" blocked-text))))
      (check-equal? (unbox executions) 0 "blocked batch must not execute")
      (check-false (member "tool.dispatch.timeout" captured))
      (check-equal? (length (file->lines log-path)) 1 "exactly one durable blocked result")
      (delete-file log-path))))

(module+ test
  (void (run-tests watchdog-suite)))

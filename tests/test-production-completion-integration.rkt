#lang racket

;; @covers runtime/tool-coordinator.rkt
;; @covers runtime/context-assembly/trusted-evidence.rkt
;; @covers tools/builtins/set-task-state.rkt
;; @speed fast
;; @suite default
;; @boundary integration

;; tests/test-production-completion-integration.rkt — W5 (#10370)
;;
;; Genuine production-orchestration controls: a real tool batch through
;; handle-tool-calls-pending/outcome dispatches the real set-task-state tool.
;; Evidence is produced inside the coordinator from runtime-owned, safety
;; validated checks and the shared goal-flow check runner. No test calls the
;; producer directly and no metadata is fabricated.

(require racket/file
         racket/path
         rackunit
         rackunit/text-ui
         "../runtime/context-assembly/trusted-evidence.rkt"
         "../runtime/goal/goal-state.rkt"
         "../runtime/session/session-config.rkt"
         "../runtime/tool-coordinator.rkt"
         "../tools/builtins/set-task-state.rkt"
         "../tools/permission-gate.rkt"
         "../tools/tool.rkt"
         "../util/content/content-parts.rkt"
         (only-in "../util/event/event.rkt" event-ev event-payload)
         (only-in "../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-telemetry-event?
                  valid-completion-gate-event?)
         "../util/event/event-bus.rkt"
         "../util/message/message.rkt"
         "helpers/w2-mini-git-repo.rkt")

(define (make-check)
  (make-goal-check #:command "grep -q fixed solution.txt" #:label "workload-check"))

(define (runtime-config #:checks [checks (list (make-check))])
  (and checks
       (hasheq 'enabled?
               #t
               'task-id
               "task-workload"
               'scope
               "coding::multi-caller"
               'checks
               checks
               'timeout
               10)))

(define (completion-message)
  (make-message "assistant-completion"
                #f
                'assistant
                'message
                (list (make-tool-call-part "tc-complete"
                                           "set-task-state"
                                           (hasheq 'state "idle" 'event "task-complete")))
                1000
                (hasheq)))

;; Drive the PRODUCTION coordinator. A real set-task-state handler and a real
;; subprocess check run inside this call; the returned result is the actual
;; tool result the model would see.
(define (run-completion! repo log-path #:runtime [rt (runtime-config)])
  (define reg (make-tool-registry))
  (register-tool! reg set-task-state)
  (define bus (make-event-bus))
  (define published (box '()))
  (subscribe! bus
              (lambda (e) (set-box! published (cons e (unbox published))))
              #:filter (lambda (e) (equal? (event-ev e) "tool.set-task-state.completed")))
  (define outcome
    (parameterize ([current-directory repo]
                   [current-environment-variables (hermetic-git-env)]
                   [current-completion-verification-runtime rt])
      (handle-tool-calls-pending/outcome (list (completion-message))
                                         '()
                                         #f
                                         reg
                                         bus
                                         "session-integration"
                                         log-path
                                         #f
                                         (hash->session-config (hasheq 'project-dir repo))
                                         #:permission-config (make-permissive-permission-config))))
  (define results (tool-batch-outcome-current-result-messages outcome))
  (check-equal? (length results) 1 "exactly one tool result")
  (define part (first (message-content (first results))))
  (define details-text
    (with-output-to-string (lambda ()
                             (write (list (tool-result-part-content part)
                                          (message-meta (first results))
                                          (map event-payload (unbox published)))))))
  (values (tool-result-part-is-error? part) details-text))

(define (write-solution! repo content)
  (display-to-file content (build-path repo "solution.txt") #:exists 'replace))

;; The correctness oracle is the declared workload check itself: it inspects
;; the real artifact produced by the correction, not a model claim.
(define suite
  (test-suite "production-completion-integration"

    (test-case "feature OFF admits completion without evidence"
      (define repo (make-mini-repo! "complete-off"))
      (mini-commit-file! repo "solution.txt" "initial" "init")
      (define log-path (make-temporary-file "q-complete-off-~a.log"))
      (define-values (error? details) (run-completion! repo log-path #:runtime #f))
      (check-false error? details)
      (check-false (regexp-match? #px"_completion-verification" details)))

    (test-case "gate ON with no applicable checks fails closed (premature claim)"
      (define repo (make-mini-repo! "complete-no-checks"))
      (mini-commit-file! repo "solution.txt" "initial" "init")
      (define log-path (make-temporary-file "q-complete-nochecks-~a.log"))
      (define-values (error? details)
        (run-completion! repo log-path #:runtime (runtime-config #:checks '())))
      (check-true error? details)
      (check-regexp-match #px"verification-unavailable" details))

    (test-case "gate ON refuses a failed workload check"
      (define repo (make-mini-repo! "complete-fail"))
      (mini-commit-file! repo "solution.txt" "initial" "init")
      (define log-path (make-temporary-file "q-complete-fail-~a.log"))
      (define-values (error? details) (run-completion! repo log-path))
      (check-true error? details)
      (check-regexp-match #px"verification-failed" details))

    (test-case "gate ON admits completion only after a real correction"
      (define repo (make-mini-repo! "complete-recovery"))
      (mini-commit-file! repo "solution.txt" "initial" "init")
      (define log-path (make-temporary-file "q-complete-recovery-~a.log"))
      (define-values (premature-error? premature-details) (run-completion! repo log-path))
      (check-true premature-error? premature-details)
      ;; Correction: change the real workspace artifact; the declared check now
      ;; passes on the current revision.
      (write-solution! repo "fixed")
      (define-values (error? details) (run-completion! repo log-path))
      (check-false error? details)
      (check-regexp-match #px"independently-verified" details))

    (test-case "coordinator emits bounded gate telemetry at the real decision boundary"
      (define (run-with-bus repo rt msg)
        (define reg (make-tool-registry))
        (register-tool! reg set-task-state)
        (define bus (make-event-bus))
        (define published (box '()))
        (subscribe! bus
                    (lambda (e) (set-box! published (cons e (unbox published))))
                    #:filter (lambda (e)
                               (completion-gate-telemetry-event? (event-ev e))))
        (parameterize ([current-directory repo]
                       [current-environment-variables (hermetic-git-env)]
                       [current-completion-verification-runtime rt])
          (handle-tool-calls-pending/outcome (list msg)
                                             '()
                                             #f
                                             reg
                                             bus
                                             "session-telemetry"
                                             (make-temporary-file "q-telemetry-~a.log")
                                             #f
                                             (hash->session-config (hasheq 'project-dir repo))
                                             #:permission-config (make-permissive-permission-config)))
        (reverse (unbox published)))
      (define repo (make-mini-repo! "complete-telemetry"))
      (mini-commit-file! repo "solution.txt" "fixed" "init")
      (define off-events (run-with-bus repo #f (completion-message)))
      (check-equal? off-events '())
      (define on-events (run-with-bus repo (runtime-config) (completion-message)))
      (for ([e (in-list on-events)])
        (check-true (valid-completion-gate-event? (event-payload e))))
      (define evidence
        (findf (lambda (e) (equal? (event-ev e) "tool.completion-gate.evidence")) on-events))
      (check-true (and evidence (eq? (hash-ref (event-payload evidence) 'result #f) 'pass)))
      (check-equal? (hash-ref (event-payload evidence) 'checks-count #f) 1)
      (define decision
        (findf (lambda (e) (equal? (event-ev e) "tool.completion-gate.decision")) on-events))
      (check-equal? (hash-ref (event-payload decision) 'task-complete-call? #f) #t)
      (check-equal? (hash-ref (event-payload decision) 'evidence-produced? #f) #t)
      (define no-call-msg
        (make-message "assistant-verify"
                      #f
                      'assistant
                      'message
                      (list (make-tool-call-part "tc-verify"
                                                 "set-task-state"
                                                 (hasheq 'state "verification"
                                                         'event "begin-verify")))
                      1000
                      (hasheq)))
      (define no-call-events (run-with-bus repo (runtime-config) no-call-msg))
      (define no-call-decision
        (findf (lambda (e) (equal? (event-ev e) "tool.completion-gate.decision"))
               no-call-events))
      (check-equal? (hash-ref (event-payload no-call-decision) 'task-complete-call? #f) #f)
      (check-equal? (hash-ref (event-payload no-call-decision) 'evidence-produced? #f) #f)
      (check-false (findf (lambda (e) (equal? (event-ev e) "tool.completion-gate.evidence"))
                          no-call-events)))

    (test-case "concurrent sessions do not share attempt state or bindings"
      (define repo (make-mini-repo! "complete-concurrent"))
      (mini-commit-file! repo "solution.txt" "fixed" "init")
      (define a-log (make-temporary-file "q-complete-a-~a.log"))
      (define b-log (make-temporary-file "q-complete-b-~a.log"))
      (define ch (make-channel))
      (for ([session (list "session-A" "session-B")])
        (thread
         (lambda ()
           (define reg (make-tool-registry))
           (register-tool! reg set-task-state)
           (define outcome
             (parameterize ([current-directory repo]
                            [current-environment-variables (hermetic-git-env)]
                            [current-completion-verification-runtime (runtime-config)])
               (handle-tool-calls-pending/outcome (list (completion-message))
                                                  '()
                                                  #f
                                                  reg
                                                  (make-event-bus)
                                                  session
                                                  (if (string=? session "session-A") a-log b-log)
                                                  #f
                                                  (hash->session-config (hasheq 'project-dir repo))
                                                  #:permission-config
                                                  (make-permissive-permission-config))))
           (define part
             (first (message-content (first (tool-batch-outcome-current-result-messages outcome)))))
           (channel-put ch (tool-result-part-is-error? part)))))
      (check-false (sync ch))
      (check-false (sync ch)))))

(module+ main
  (exit (run-tests suite 'verbose)))

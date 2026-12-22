#lang racket/base

;; runtime/context-assembly/trusted-evidence.rkt — v1.03.11 W2 (issue #10366)
;;
;; The ONLY producer of completion-verification evidence. It derives a result
;; exclusively from subprocess exit codes / timeouts captured by the shared
;; goal-flow check runner (runtime/goal/goal-checks.rkt :: execute-all-checks).
;; Model assertions, tool arguments, shell stdout and self-authored success
;; never set `result`. The produced record is handed to the gate through the
;; immutable exec-context session metadata built by runtime/tool-coordinator.rkt.
;;
;; STABILITY: internal; CONSUMERS: tool-coordinator.rkt, set-task-state.rkt.
;;
;; Precondition: `current-verification-config` is runtime-owned (tests and the
;; offline eval harness). It MUST NOT be populated from user-declared or
;; model-authored check strings in production. Check-safety validation lives
;; in goal-checks on the goal path; any future orchestrator must validate
;; externally supplied checks before installing them here.

(require racket/contract
         racket/list
         racket/string
         (only-in "../goal/goal-checks.rkt" execute-all-checks)
         (only-in "../goal/goal-state.rkt" goal-check? goal-check-command goal-check-label)
         (only-in "../goal/goal-state.rkt"
                  check-result?
                  check-result-exit-code
                  check-result-timed-out?)
         (only-in "../goal/workspace-revision.rkt" current-repo-base-sha current-working-tree-hash)
         (only-in "completion-verification.rkt"
                  current-completion-verification-enabled
                  verification-budget-exhausted?
                  current-completion-verification-max-attempts)
         (only-in "../../util/sha256.rkt" sha256-hex)
         (only-in "../../util/ids.rkt" generate-id)
         (only-in "../../util/time.rkt" now-epoch-ms)
         (only-in "../session/session-store-goal-task.rkt" append-completion-evidence!))

(provide current-verification-config
         current-trusted-completion-evidence
         current-completion-attempts
         current-completion-evidence-log-path
         current-verification-timeout
         verification-check-digest
         verification-expected-binding
         trusted-completion-metadata
         produce-completion-evidence!
         clear-completion-evidence!)

;; Runtime-owned configuration for the current completion decision. Only
;; runtime orchestration sets this parameter; it is never populated from tool
;; arguments or model output. `checks` is a list of goal-check? structs.
(define current-verification-config
  (make-parameter
   (hasheq 'task-id #f 'session-id #f 'turn-id #f 'scope #f 'checks '() 'directory #f)))

;; The single trusted evidence record (or #f when none has been produced).
(define current-trusted-completion-evidence (make-parameter #f))

;; Monotonic attempt counter for the current completion scope.
(define current-completion-attempts (make-parameter (box 0)))

;; Optional session JSONL path; when set, evidence is appended append-only.
(define current-completion-evidence-log-path (make-parameter #f))

;; Per-check timeout (seconds) forwarded to the goal-flow check runner.
(define current-verification-timeout (make-parameter 30))

;; Digest of the exact declared check commands. Order is part of identity.
(define (verification-check-digest checks)
  (sha256-hex (string->bytes/utf-8 (string-join (map (lambda (c)
                                                       (if (goal-check? c)
                                                           (goal-check-command c)
                                                           (format "~a" c)))
                                                     checks)
                                                "\n"))))

;; Binding the gate compares against: task/session/turn, scope and the digest
;; of the checks declared for this completion. Revision fields are added by
;; the gate itself from the shared identity at decision time.
(define (verification-expected-binding #:config [cfg (current-verification-config)])
  (hasheq 'task-id
          (hash-ref cfg 'task-id #f)
          'session-id
          (hash-ref cfg 'session-id #f)
          'turn-id
          (hash-ref cfg 'turn-id #f)
          'scope
          (hash-ref cfg 'scope #f)
          'check-digest
          (verification-check-digest (hash-ref cfg 'checks '()))))

;; The trusted channel consumed by set-task-state.rkt. Returns #f (so the
;; metadata hash is left untouched) unless a valid record exists; with the
;; gate OFF the producer never creates a record.
(define (trusted-completion-metadata)
  (and (current-completion-verification-enabled) (current-trusted-completion-evidence)))

(define (clear-completion-evidence!)
  (current-trusted-completion-evidence #f)
  (set-box! (current-completion-attempts) 0))

;; Derive a result symbol purely from check exit codes / timeouts.
(define (checks->result crs)
  (cond
    [(null? crs) 'unavailable]
    [(andmap
      (lambda (r)
        (and (check-result? r) (not (check-result-timed-out? r)) (zero? (check-result-exit-code r))))
      crs)
     'pass]
    [else 'fail]))

;; Produce and store trusted completion evidence. Returns the evidence hash
;; (or #f when the feature is off). `#:execute? #f` is a test seam that still
;; builds a well-formed record from supplied check results without running
;; subprocesses; production always uses the default #t.
(define (produce-completion-evidence! #:config [cfg (current-verification-config)]
                                      #:execute? [execute? #t]
                                      #:check-results [supplied-results #f])
  (cond
    [(not (current-completion-verification-enabled))
     (clear-completion-evidence!)
     #f]
    [else
     (define attempts-box (current-completion-attempts))
     (set-box! attempts-box (add1 (unbox attempts-box)))
     (define attempts (unbox attempts-box))
     (define checks (hash-ref cfg 'checks '()))
     (define directory (hash-ref cfg 'directory #f))
     (define crs
       (if supplied-results
           supplied-results
           (and execute?
                (pair? checks)
                (execute-all-checks checks
                                    #:timeout (current-verification-timeout)
                                    #:directory directory))))
     (define result
       (cond
         [(verification-budget-exhausted? attempts) 'unavailable]
         ;; No workspace revision identity => no trustworthy binding: fail
         ;; closed even if the declared checks exited successfully.
         [(not (and (string? (current-repo-base-sha)) (string? (current-working-tree-hash))))
          'unavailable]
         [(or (not crs) (null? crs)) 'unavailable]
         [else (checks->result crs)]))
     (define ev
       (hash 'evidence-id
             (generate-id)
             'result
             result
             'check-digest
             (verification-check-digest checks)
             'scope
             (hash-ref cfg 'scope #f)
             'task-id
             (hash-ref cfg 'task-id #f)
             'session-id
             (hash-ref cfg 'session-id #f)
             'turn-id
             (hash-ref cfg 'turn-id #f)
             'base-sha
             (current-repo-base-sha)
             'tree-hash
             (current-working-tree-hash)
             'captured-at
             (now-epoch-ms)
             'attempts
             attempts))
     (current-trusted-completion-evidence ev)
     (define log-path (current-completion-evidence-log-path))
     (when (and log-path (path-string? log-path))
       (append-completion-evidence! log-path ev))
     ev]))

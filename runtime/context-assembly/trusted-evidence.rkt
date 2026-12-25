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
         (only-in "../goal/goal-checks.rkt" execute-all-checks validate-check-safety)
         (only-in "../goal/goal-state.rkt" goal-check? goal-check-command goal-check-label)
         (only-in "../goal/goal-state.rkt"
                  check-result?
                  check-result-exit-code
                  check-result-elapsed-ms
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
         current-completion-verification-runtime
         current-trusted-completion-evidence
         current-completion-attempts
         current-completion-evidence-log-path
         current-verification-timeout
         verification-check-digest
         verification-expected-binding
         trusted-completion-metadata
         call-with-completion-evidence-context
         produce-completion-evidence!
         clear-completion-evidence!)

;; Runtime-owned configuration for the current completion decision. Only
;; runtime orchestration sets this parameter; it is never populated from tool
;; arguments or model output. `checks` is a list of goal-check? structs.
(define current-verification-config
  (make-parameter
   (hasheq 'task-id #f 'session-id #f 'turn-id #f 'scope #f 'checks '() 'directory #f)))

;; Runtime-owned completion-verification configuration. This is the ONLY
;; production source of gate enablement, task identity and checks. It is set by
;; an orchestrator (goal runner / audited campaign driver), never from tool
;; arguments or model output. Default #f keeps the gate OFF byte-identically.
;; Required keys when enabled: 'enabled? #t, 'task-id string, 'checks non-empty
;; list of goal-check?. Optional: 'scope, 'directory, 'timeout, 'log-path.
(define current-completion-verification-runtime (make-parameter #f))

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

;; A runtime record is usable only when it is explicitly enabled and carries
;; a non-empty, safety-validated check list plus a task identity. An absent or
;; malformed record is indistinguishable from feature-off to the producer.
(define (runtime-completion-enabled? rt)
  (and (hash? rt) (eq? (hash-ref rt 'enabled? #f) #t)))

(define (runtime-completion-checks rt)
  (define checks
    (if (hash? rt)
        (hash-ref rt 'checks '())
        '()))
  (if (and (list? checks)
           (pair? checks)
           (andmap goal-check? checks)
           (null? (validate-check-safety checks)))
      checks
      '()))

;; A binding is complete only when every identity field is a real runtime
;; value. Incomplete bindings are refused *before* any check subprocess runs.
(define (completion-config-complete? cfg)
  (and (hash? cfg)
       (let ([turn-id (hash-ref cfg 'turn-id #f)])
         (and (string? (hash-ref cfg 'task-id #f))
              (string? (hash-ref cfg 'session-id #f))
              (or (string? turn-id) (exact-integer? turn-id))
              (not (eq? (hash-ref cfg 'scope #f) #f))
              (pair? (hash-ref cfg 'checks '()))
              (andmap goal-check? (hash-ref cfg 'checks '()))))))

;; Establish a fresh, thread-local evidence context for one completion batch.
;; Every concurrent batch gets its own attempts box and config; nothing is
;; written to a process-wide default. The gate is OFF unless the runtime
;; record explicitly enables it.
(define (call-with-completion-evidence-context rt
                                               #:session-id session-id
                                               #:turn-id turn-id
                                               #:directory directory
                                               #:log-path log-path
                                               thunk)
  (define enabled? (runtime-completion-enabled? rt))
  (define cfg
    (hasheq 'task-id
            (and enabled? (hash-ref rt 'task-id #f))
            'session-id
            session-id
            'turn-id
            turn-id
            'scope
            (or (and (hash? rt) (hash-ref rt 'scope #f)) 'task-complete)
            'checks
            (if enabled?
                (runtime-completion-checks rt)
                '())
            'directory
            directory))
  (define timeout
    (let ([v (and (hash? rt) (hash-ref rt 'timeout #f))])
      (if (and v (exact-positive-integer? v)) v 30)))
  (define evidence-log (or (and (hash? rt) (hash-ref rt 'log-path #f)) log-path #f))
  (parameterize ([current-completion-verification-enabled enabled?]
                 [current-completion-attempts (box 0)]
                 [current-verification-config cfg]
                 [current-verification-timeout timeout]
                 [current-completion-evidence-log-path evidence-log])
    (clear-completion-evidence!)
    (thunk)))

(define (make-completion-evidence #:checks checks
                                  #:cfg cfg
                                  #:attempts attempts
                                  #:result result
                                  #:base-sha base-sha
                                  #:tree-hash tree-hash
                                  #:preflight-reason [preflight-reason #f]
                                  #:verification-ms [verification-ms #f]
                                  #:checks-count [checks-count 0]
                                  #:timed-out-checks [timed-out-checks 0])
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
        base-sha
        'tree-hash
        tree-hash
        'captured-at
        (now-epoch-ms)
        'attempts
        attempts
        'preflight-reason
        preflight-reason
        'verification-ms
        verification-ms
        'checks-count
        checks-count
        'timed-out-checks
        timed-out-checks))

;; Produce and store trusted completion evidence. Returns the evidence hash
;; (or #f when the feature is off). All fail-closed preconditions — attempt
;; budget, complete binding, revision identity, check safety — are evaluated
;; BEFORE any check subprocess is launched. `#:execute? #f` is a test seam that
;; builds a record from supplied results; production always executes checks.
(define (produce-completion-evidence! #:config [cfg (current-verification-config)]
                                      #:execute? [execute? #t]
                                      #:check-results [supplied-results #f])
  (cond
    [(not (current-completion-verification-enabled))
     (clear-completion-evidence!)
     #f]
    [else
     (define attempts-box (current-completion-attempts))
     (define attempts (add1 (unbox attempts-box)))
     (set-box! attempts-box attempts)
     (define checks (hash-ref cfg 'checks '()))
     (define directory (hash-ref cfg 'directory #f))
     (define base-sha (current-repo-base-sha))
     (define tree-hash (current-working-tree-hash))
     ;; Fail-closed preflight: no subprocess runs for any of these cases.
     (define preflight-result
       (cond
         [(verification-budget-exhausted? attempts) 'budget-exhausted]
         [(not (completion-config-complete? cfg)) 'incomplete-binding]
         [(not (and (string? base-sha) (string? tree-hash))) 'revision-unavailable]
         [(not (null? (validate-check-safety checks))) 'unsafe-check]
         [else #f]))
     (define crs
       (if preflight-result
           #f
           (if supplied-results
               supplied-results
               (and execute?
                    (execute-all-checks checks
                                        #:timeout (current-verification-timeout)
                                        #:directory directory)))))
     (define result
       (cond
         [preflight-result 'unavailable]
         [(or (not crs) (null? crs)) 'unavailable]
         [else (checks->result crs)]))
     ;; v1.03.12 P1 (T2): duration is the sum of per-check elapsed ms already
     ;; captured by the shared goal-flow check runner; never shell usage.
     (define cr-list (if (list? crs) crs '()))
     (define verification-ms
       (for/sum ([r (in-list cr-list)]
                 #:when (and (check-result? r)
                             (exact-nonnegative-integer? (check-result-elapsed-ms r))))
         (check-result-elapsed-ms r)))
     (define checks-count (length cr-list))
     (define timed-out-checks
       (for/sum ([r (in-list cr-list)]
                 #:when (and (check-result? r) (check-result-timed-out? r)))
         1))
     (define ev
       (make-completion-evidence #:checks checks
                                 #:cfg cfg
                                 #:attempts attempts
                                 #:result result
                                 #:base-sha base-sha
                                 #:tree-hash tree-hash
                                 #:preflight-reason preflight-result
                                 #:verification-ms verification-ms
                                 #:checks-count checks-count
                                 #:timed-out-checks timed-out-checks))
     (current-trusted-completion-evidence ev)
     (define log-path (current-completion-evidence-log-path))
     (when (and log-path (path-string? log-path))
       (append-completion-evidence! log-path ev))
     ev]))

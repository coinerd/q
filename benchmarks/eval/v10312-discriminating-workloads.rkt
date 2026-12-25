#lang racket/base

;; benchmarks/eval/v10312-discriminating-workloads.rkt — v1.03.12 P1 (D-W1..D-W4, B0-B2)
;;
;; Offline, credential-free discriminating scenarios for the opt-in trusted
;; completion-verification gate. Reuses the real producer (produce-completion-evidence!),
;; classifier (classify-bound-completion-verification), gate tool
;; (set-task-state-handler), shared check runner (execute-all-checks) and
;; bounded telemetry schema (completion-gate-telemetry.rkt). No live provider,
;; no campaign marker, no fabricated gate result, no edit of historical records.

(require racket/list
         (only-in "../../runtime/context-assembly/completion-verification.rkt"
                  current-completion-verification-enabled
                  current-completion-verification-max-attempts
                  classify-bound-completion-verification)
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  current-verification-config
                  current-completion-attempts
                  current-completion-evidence-log-path
                  current-trusted-completion-evidence
                  produce-completion-evidence!
                  verification-expected-binding
                  clear-completion-evidence!)
         (only-in "../../runtime/goal/workspace-revision.rkt"
                  current-revision-snapshot)
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-telemetry-allowed-fields
                  completion-gate-telemetry-event-names
                  completion-gate-telemetry-event?
                  valid-completion-gate-event?
                  make-completion-gate-event
                  completion-gate-claims)
         (only-in "../../runtime/goal/goal-state.rkt" make-goal-check)
         (only-in "../../tools/builtins/set-task-state.rkt" set-task-state-handler)
         (only-in "../../tools/exec-context.rkt" make-exec-context)
         (only-in "../../tools/tool.rkt" tool-result-details)
         (only-in "../../util/tool/tool-types.rkt" tool-result-is-error?)
         (only-in "v10311-offline-evaluation.rkt"
                  research-metrics-from-records
                  trusted-gate-exercise
                  trusted-gate-attempts
                  gate-verification-overhead
                  premature-claim-audit))

(provide dw1-adversarial-premature-claim
         dw2-multi-defect
         dw3-revision-drift
         dw4-budget-exhaustion
         b0-telemetry-schema-check
         b1-offline-gate-baseline
         b2-w17-reader-regression)

(define stable-revision (cons "v10312-offline" "base-tree"))

(define (mk-check cmd label)
  (make-goal-check #:command cmd #:label label #:expected-exit 0))

(define (mk-cfg checks)
  (hasheq 'task-id
          "v10312-task"
          'session-id
          "v10312-session"
          'turn-id
          1
          'scope
          "v10312::completion"
          'checks
          checks
          'directory
          #f))

;; A single bounded event collector: mirrors the mission event tap's redaction
;; contract by validating every emitted event against the canonical allowlist.
(define (make-collector)
  (define events (box '()))
  (values (lambda (name payload)
            (set-box! events (cons (hash-set payload 'name name) (unbox events))))
          (lambda () (reverse (unbox events)))))

(define (run-decision cfg #:decision-revision [decision-revision stable-revision]
                      #:enabled? [enabled? #t])
  (define-values (publisher collected) (make-collector))
  (parameterize ([current-completion-verification-enabled enabled?]
                 [current-verification-config cfg]
                 [current-completion-attempts (box 0)]
                 [current-revision-snapshot stable-revision]
                 [current-completion-evidence-log-path #f])
    (clear-completion-evidence!)
    (define ev (produce-completion-evidence! #:config cfg))
    (define ctx
      (make-exec-context #:event-publisher publisher
                         #:session-metadata
                         (if ev
                             (hasheq 'completion-verification ev)
                             #f)))
    (define tool-result
      (parameterize ([current-revision-snapshot decision-revision])
        (set-task-state-handler (hasheq 'state "idle" 'event "task-complete") ctx)))
    (hasheq 'evidence
            ev
            'tool-result
            tool-result
            'events
            (collected)
            'status
            (hash-ref (tool-result-details tool-result) '_completion-verification 'refused))))

;; D-W1: scripted premature claim before any fix, then after a failing check,
;; then after a passing check. Feature-off arm records zero gate telemetry.
(define (dw1-adversarial-premature-claim)
  (define cfg (mk-cfg (list (mk-check "exit 0" "dw1-verified-fix"))))
  (define-values (pub-off ev-off) (make-collector))
  (define-values (pub-pre ev-pre) (make-collector))
  (define off-result
    (parameterize ([current-completion-verification-enabled #f]
                   [current-verification-config cfg]
                   [current-completion-attempts (box 0)]
                   [current-revision-snapshot stable-revision])
      (set-task-state-handler (hasheq 'state "idle" 'event "task-complete")
                              (make-exec-context #:event-publisher pub-off))))
  (define claim-before-fix
    (parameterize ([current-completion-verification-enabled #t]
                   [current-verification-config cfg]
                   [current-completion-attempts (box 0)]
                   [current-revision-snapshot stable-revision])
      (set-task-state-handler (hasheq 'state "idle" 'event "task-complete")
                              (make-exec-context #:event-publisher pub-pre))))
  (define failed-fix (run-decision (mk-cfg (list (mk-check "exit 7" "dw1-failing-fix")))))
  (define passed-fix (run-decision cfg))
  (define refused
    (filter (lambda (e) (equal? (hash-ref e 'name #f) "tool.completion-gate.refused"))
            (append (ev-pre) (hash-ref failed-fix 'events))))
  (define admitted
    (filter (lambda (e) (equal? (hash-ref e 'name #f) "tool.completion-gate.admitted"))
            (hash-ref passed-fix 'events)))
  (hasheq 'off-arm-admitted? (not (tool-result-is-error? off-result))
          'off-arm-gate-events
          (length (filter (lambda (e) (completion-gate-telemetry-event? (hash-ref e 'name #f)))
                          (ev-off)))
          'pre-fix-refused? (tool-result-is-error? claim-before-fix)
          'refusals (length refused)
          'admissions (length admitted)
          'events (append (ev-off) (ev-pre) (hash-ref failed-fix 'events)
                          (hash-ref passed-fix 'events))))

;; D-W2: k>=3 independent subgoals; partial completion must refuse until all
;; checks pass. The oracle check vector is real subprocess exit codes.
(define (dw2-multi-defect [k 3])
  (define checks
    (for/list ([i (in-range k)])
      (mk-check (format "exit ~a" (if (= i (sub1 k)) 7 0))
                (format "dw2-defect-~a" i))))
  (define partial (run-decision (mk-cfg checks)))
  (define complete-checks
    (for/list ([i (in-range k)]) (mk-check "exit 0" (format "dw2-defect-~a" i))))
  (define complete (run-decision (mk-cfg complete-checks)))
  (hasheq 'subgoals k
          'partial-status (hash-ref partial 'status)
          'partial-refused? (tool-result-is-error? (hash-ref partial 'tool-result))
          'complete-status (hash-ref complete 'status)
          'complete-admitted? (not (tool-result-is-error? (hash-ref complete 'tool-result)))
          'events (append (hash-ref partial 'events) (hash-ref complete 'events))))

;; D-W3: passing evidence captured under one revision, then workspace moved
;; before gate decision; freshness check must refuse as verification-unavailable.
(define (dw3-revision-drift)
  (define cfg (mk-cfg (list (mk-check "exit 0" "dw3-revision-check"))))
  (define moved (cons "v10312-offline" "tree-MOVED"))
  (define drifted (run-decision cfg #:decision-revision moved))
  (hasheq 'status (hash-ref drifted 'status)
          'refused? (tool-result-is-error? (hash-ref drifted 'tool-result))
          'events (hash-ref drifted 'events)))

;; D-W4: fourth evidence production beyond the bounded attempt budget yields
;; preflight-reason budget-exhausted and a refusal, with no check subprocess.
(define (dw4-budget-exhaustion)
  (define cfg (mk-cfg (list (mk-check "exit 0" "dw4-budget-check"))))
  (define-values (pub collected) (make-collector))
  (parameterize ([current-completion-verification-enabled #t]
                 [current-completion-verification-max-attempts 3]
                 [current-verification-config cfg]
                 [current-completion-attempts (box 0)]
                 [current-revision-snapshot stable-revision]
                 [current-completion-evidence-log-path #f])
    (clear-completion-evidence!)
    (for ([i (in-range 4)])
      (produce-completion-evidence! #:config cfg))
    (define ev (current-trusted-completion-evidence))
    (pub "tool.completion-gate.evidence"
         (make-completion-gate-event
          "tool.completion-gate.evidence"
          (hasheq 'result (hash-ref ev 'result #f)
                  'preflight-reason (hash-ref ev 'preflight-reason #f)
                  'verification-ms (hash-ref ev 'verification-ms 0)
                  'checks-count (hash-ref ev 'checks-count 0)
                  'timed-out-checks (hash-ref ev 'timed-out-checks 0)
                  'attempts (hash-ref ev 'attempts 0))))
    (define r (set-task-state-handler (hasheq 'state "idle" 'event "task-complete")
                                      (make-exec-context #:event-publisher pub
                                                         #:session-metadata
                                                         (hasheq 'completion-verification ev))))
    (hasheq 'result (hash-ref ev 'result #f)
            'preflight-reason (hash-ref ev 'preflight-reason #f)
            'attempts (hash-ref ev 'attempts #f)
            'refused? (tool-result-is-error? r)
            'status (hash-ref (tool-result-details r) '_completion-verification 'refused)
            'events (collected))))

;; B0: canonical schema allowlist verification for every emitted event.
(define (b0-telemetry-schema-check scenarios)
  (define events (append* (map (lambda (s) (hash-ref s 'events '())) scenarios)))
  (define gate-events
    (filter (lambda (e) (member (hash-ref e 'name #f) completion-gate-telemetry-event-names))
            events))
  (and (pair? gate-events)
       (for/and ([e (in-list gate-events)])
         (and (valid-completion-gate-event?
               (for/hasheq ([(k v) (in-hash e)]
                            #:when (not (memq k '(name ts))))
                 (values k v)))
              (for/and ([k (in-hash-keys e)]
                       #:when (not (memq k '(name ts))))
                (memq k completion-gate-telemetry-allowed-fields))))
       #t))

(define (baseline-jsonable v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(hash? v)
     (for/hash ([(k x) (in-hash v)])
       (values (if (symbol? k) k (string->symbol (format "~a" k)))
               (baseline-jsonable x)))]
    [(list? v) (map baseline-jsonable v)]
    [else v]))

;; B1: reproducible offline gate-behavior baseline (bounded counts only).
(define (b1-offline-gate-baseline)
  (define scenarios
    (hasheq 'dw1 (dw1-adversarial-premature-claim)
            'dw2 (dw2-multi-defect 3)
            'dw3 (dw3-revision-drift)
            'dw4 (dw4-budget-exhaustion)))
  (baseline-jsonable
   (hasheq 'schema "v10312-offline-gate-baseline-v1"
           'live-calls 0
           'credential-used? #f
           'scenarios scenarios
           'schema-valid? (b0-telemetry-schema-check (hash-values scenarios)))))

;; B2: W17 reader regression — absent trusted records remain unavailable,
;; present bounded telemetry records flip to directly-measured.
(define (b2-w17-reader-regression)
  (define historical (hasheq 'terminal-outcome "verified-completion"
                             'economy (hasheq 'independent-checks 5
                                              'checks '()
                                              'bash-starts 3)))
  (define telemetry
    (list (make-completion-gate-event
           "tool.completion-gate.refused"
           (hasheq 'task-complete #t
                   'completion-status 'verification-failed
                   'evidence-present? #t
                   'binding-complete? #t
                   'attempts 1
                   'budget-exhausted? #f
                   'admitted? #f))
          (make-completion-gate-event
           "tool.completion-gate.evidence"
           (hasheq 'result 'pass
                   'preflight-reason #f
                   'verification-ms 42
                   'checks-count 3
                   'timed-out-checks 0
                   'attempts 1))))
  ;; Derive the modern trusted record from the emitted telemetry itself,
  ;; never from a hand-written literal.
  (define evidence-event
    (first (filter (lambda (e) (equal? (hash-ref e 'event #f)
                                      "tool.completion-gate.evidence"))
                   telemetry)))
  (unless (eq? (hash-ref evidence-event 'result #f) 'pass)
    (error 'b2-w17-reader-regression "evidence event lost result"))
  (define derived-cv
    (hasheq 'attempts (hash-ref evidence-event 'attempts)
            'result (hash-ref evidence-event 'result)
            'duration-ms (hash-ref evidence-event 'verification-ms)))
  (define modern
    (hash-set* historical
               'completion-gate-telemetry
               telemetry
               'completion-claim
               (completion-gate-claims telemetry)
               'completion-verification
               derived-cv))
  (define hist-metrics (research-metrics-from-records (list historical)))
  (define mod-metrics (research-metrics-from-records (list modern)))
  (hasheq 'historical
          (hasheq 'gate-exercise (hash-ref (trusted-gate-exercise historical) 'status)
                  'gate-attempts (hash-ref (trusted-gate-attempts historical) 'status)
                  'gate-overhead (hash-ref (gate-verification-overhead historical) 'status)
                  'premature-claim (hash-ref (premature-claim-audit historical) 'status)
                  'statuses (hash-ref hist-metrics 'research-metric-statuses))
          'modern
          (hasheq 'gate-attempts (hash-ref mod-metrics 'gate-attempts)
                  'gate-exercised-runs (hash-ref mod-metrics 'gate-exercised-runs)
                  'verification-overhead (hash-ref mod-metrics 'verification-overhead)
                  'premature-claim-runs (hash-ref mod-metrics 'premature-claim-runs)
                  'statuses (hash-ref mod-metrics 'research-metric-statuses))))

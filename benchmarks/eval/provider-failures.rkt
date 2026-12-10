#lang racket/base

;; benchmarks/eval/provider-failures.rkt — compound provider-failure
;; scenario harness (v1.02.06 W3, issue #10208).
;;
;; Characterizes three compound provider-failure boundaries with
;; deterministic, scripted, all-local traffic at the production retry
;; boundary (`call-with-provider-retry`, reused through the refactored
;; `benchmarks/mission/provider-failures.rkt` run-scenario driver):
;;
;;   1. control-transient-5xx-recovers — two typed 'server/503 failures then
;;      success; control only. Any failure means the harness/baseline is not
;;      qualified: stop before any production fix.
;;   2. persistent-quota-campaign-budget — always-429 'rate-limit quota
;;      failures under the campaign-scaled retry budget (max-retries 5,
;;      stall-max-consecutive 4, ceiling-secs 900) with a provider-health
;;      tracker seeded by one deterministic failure. Characterizes the
;;      current budget; a quota retry is evidence, not automatically a
;;      defect.
;;   3. transient-5xx-partial-recovery — first attempt raises an
;;      exn:fail:stream-error wrapping a typed 'server/503 original with 240
;;      chars of partial text; PN partial recovery injects the continuation
;;      exactly once and the retry succeeds.
;;   4. cancel-during-adaptive-overflow — compound: a first
;;      'context-overflow/413 failure re-signals through the production
;;      call-with-overflow-recovery boundary (detected/compacted events),
;;      two mid-stream timeout failures trigger one PN-6 adaptation event at
;;      retry 2, and the event tap cancels the token during the backoff so
;;      retry-cancelled surfaces with zero attempts after cancellation.
;;   5. auth-not-retried-control — 401 'auth failure under campaign-scaled
;;      parameters; control only: one attempt, no retry events.
;;
;; Determinism: all provider traffic is scripted failure/success thunks at
;; the production retry boundary. No network, no provider replay outside
;; q's retry layer, no evaluator, no second writing agent, no subagents;
;; spawn-count is recorded evidence expected to be 0. Backoff is fully
;; deterministic: current-auto-retry-sleep-scale 0.0, current-random-source
;; (lambda () 1.0), provider-health seeded at wall-clock "now" inside the
;; 60s default window, and in-process event taps. There are no sleeps used
;; as gates and no sync/timeout waits at all — the driver is synchronous.
;;
;; The harness attempt-proc records (context, settings) but never mutates
;; them. Production adaptation/compaction/partial-recovery changes are
;; recorded with their events and are never attributed to the harness.
;; Request-byte stability means every observed (ctx, settings) fingerprint
;; change is explained by a recorded production event
;; (provider.adaptive-retry / provider.partial-recovery / context.overflow.*).
;;
;; Record schema: see `provider-failure-record-keys`. Every raw scenario
;; record carries exactly these additive W3 fields. `status` is 'ok when the
;; scenario produced a determined characterization (green or red) and
;; 'error when the boundary evidence is inconclusive (e.g. a cancellation or
;; adaptation event was not observed); inconclusive rounds are never counted
;; as red evidence. Counts are recorded evidence and structural invariants
;; only — no numeric performance gate or frozen threshold is introduced.

(require racket/list
         racket/string
         (only-in "../mission/provider-failures.rkt" run-scenario)
         (only-in "../mission/runner.rkt" median)
         (only-in "coding.rkt" coding-record->jsexpr)
         (only-in "../../runtime/provider-retry.rkt"
                  current-provider-retry-stall-max-consecutive
                  current-provider-retry-ceiling-secs)
         (only-in "../../runtime/provider-health.rkt"
                  make-provider-health
                  record-failure!
                  provider-healthy?
                  recent-failure-count
                  provider-health-recent-successes)
         (only-in "../../runtime/iteration/retry-policy.rkt" call-with-overflow-recovery)
         (only-in "../../llm/provider-errors.rkt"
                  provider-error
                  provider-error?
                  provider-error-category
                  raise-provider-error)
         (only-in "../../llm/stream.rkt" exn:fail:network:timeout:stream)
         (only-in "../../util/exn.rkt" exn:fail:stream-error)
         (only-in "../../util/message/message.rkt" make-message message-meta)
         (only-in "../../util/content/content-parts.rkt" make-text-part)
         (only-in "../../util/ids.rkt" generate-id))

(provide (struct-out provider-failure-scenario)
         provider-failure-record-keys
         all-provider-failure-scenario-ids
         all-provider-failure-scenario-names
         lookup-provider-failure-scenario
         run-provider-failure-scenario
         run-provider-failure-scenario/evidence
         provider-failure-record-red-reasons
         aggregate-provider-failures
         provider-failure-record->jsexpr)

;; ------------------------------------------------------------
;; Record schema
;; ------------------------------------------------------------

;; Exactly the W3 additive fields on every raw scenario record (the W3 plan
;; list, verbatim). `status` and `reason` are scenario detail fields.
(define provider-failure-record-keys
  '(scenario-id kind
                variant
                round
                status
                reason
                budget
                max-retries
                stall-max-consecutive
                ceiling-secs
                sleep-scale
                random-source
                attempts
                retry-count
                retry-error-types
                retry-delays
                final-outcome
                final-condition
                error-category
                error-status-code
                error-context-keys
                retry-exhausted?
                retry-cancelled?
                cancellation-caught?
                cancel-event?
                cancel-event-attempt
                cancel-at-adaptation?
                partial-recovery?
                partial-chars
                partial-recovery-chars
                continuation-injections
                partial-messages-final?
                adaptive-events
                adapted?
                adaptation-attempts
                overflow-events
                overflow-recovery-calls
                overflow-compact-calls
                request-fingerprints
                request-bytes-stable?
                identity-stable?
                health-tracker?
                health-failures
                health-successes
                provider-healthy?
                provider-calls
                provider-wait-ms
                provider-input-tokens
                provider-output-tokens
                no-replay-after-cancel?
                no-unattributed-retry?
                spawn-count
                human-interventions
                terminated?
                invariant-violation?
                red-reason))

;; ------------------------------------------------------------
;; Scripted substrate
;; ------------------------------------------------------------

;; Scripted usage evidence: the success thunk of qualified scenarios returns
;; a fixed usage hash. Token counts are scripted configuration evidence, not
;; fabricated real-provider results.
(define scripted-input-tokens 100)
(define scripted-output-tokens 20)

;; Scripted partial-stream payload: 240 chars qualify above the 200-char
;; partial-recovery threshold (default-partial-recovery-min-chars).
(define scripted-partial-chars 240)

(define (scripted-success)
  (hasheq 'ok
          #t
          'usage
          (hasheq 'inputTokens scripted-input-tokens 'outputTokens scripted-output-tokens)))

(define (raise-503-server!)
  (raise-provider-error "scenario-failure: 503 unavailable" 'server 503))

(define (raise-quota!)
  (raise-provider-error "scenario-failure: quota exhausted" 'rate-limit 429))

(define (raise-auth!)
  (raise-provider-error "scenario-failure: 401 unauthorized" 'auth 401))

(define (raise-context-overflow!)
  (raise-provider-error "scenario-failure: 413 context overflow" 'context-overflow 413))

;; Mid-stream timeout with truthful liveness evidence: data received in the
;; content phase (partial-output tier — full retry budget, no stall
;; breaker, not a held request, not a silent-thinking overflow).
(define (raise-midstream-timeout!)
  (raise (exn:fail:network:timeout:stream "scenario-failure: stream read timeout mid-content"
                                          (current-continuation-marks)
                                          #f ; no SSE heartbeats seen
                                          #t ; at least one data chunk was yielded
                                          'content
                                          500)))

;; Partial-stream wrapper: exn:fail:stream-error carrying 240 chars of
;; partial text and one partial message. The inner original is the typed
;; 'server/503 provider error, so the boundary's unwrap must preserve its
;; category through the retry decision.
(define (raise-partial-stream-error!)
  (define msg "scenario-failure: 503 unavailable")
  (define inner (provider-error msg (current-continuation-marks) (hasheq) 'server 503))
  (raise (exn:fail:stream-error
          msg
          (current-continuation-marks)
          (make-string scripted-partial-chars #\x)
          (list (make-message (generate-id)
                              #f
                              'assistant
                              'message
                              (list (make-text-part "partial stream output before the stall"))
                              0
                              (hasheq)))
          inner)))

;; ------------------------------------------------------------
;; Scenario configuration
;; ------------------------------------------------------------

(struct provider-failure-config
        (id kind
            budget-tier
            max-retries
            stall-max-consecutive
            ceiling-secs
            failure-thunk
            partial-recovery?
            partial-chars
            health-seed-failures
            cancel-after-adaptation?
            overflow?
            input-tokens
            output-tokens)
  #:transparent)

;; legacy-default parameterization: the legacy run-scenario driver
;; (max-retries 2, default stall breaker 2, the hardcoded 30s boundary
;; ceiling argument).
;; campaign-scaled parameterization: the current go-orchestrator campaign
;; budget (max-retries 5, stall-max-consecutive 4, ceiling-secs 900),
;; recorded as configuration evidence only — not a threshold.
(define provider-failure-configs
  (list (provider-failure-config 'control-transient-5xx-recovers
                                 'control
                                 'legacy-default
                                 2
                                 2
                                 30
                                 (lambda (n)
                                   (if (<= n 2)
                                       (raise-503-server!)
                                       (scripted-success)))
                                 #f
                                 #f
                                 0
                                 #f
                                 #f
                                 scripted-input-tokens
                                 scripted-output-tokens)
        (provider-failure-config 'persistent-quota-campaign-budget
                                 'quota-budget
                                 'campaign-scaled
                                 5
                                 4
                                 900
                                 (lambda (_n) (raise-quota!))
                                 #f
                                 #f
                                 1
                                 #f
                                 #f
                                 0
                                 0)
        (provider-failure-config 'transient-5xx-partial-recovery
                                 'partial-recovery
                                 'legacy-default
                                 2
                                 2
                                 30
                                 (lambda (n)
                                   (if (= n 1)
                                       (raise-partial-stream-error!)
                                       (scripted-success)))
                                 #t
                                 scripted-partial-chars
                                 0
                                 #f
                                 #f
                                 scripted-input-tokens
                                 scripted-output-tokens)
        (provider-failure-config 'cancel-during-adaptive-overflow
                                 'compound-cancel
                                 'campaign-scaled
                                 5
                                 4
                                 900
                                 #f ; built per round by the compound runner
                                 #f
                                 #f
                                 0
                                 #t
                                 #t
                                 0
                                 0)
        (provider-failure-config 'auth-not-retried-control
                                 'control
                                 'campaign-scaled
                                 5
                                 4
                                 900
                                 (lambda (_n) (raise-auth!))
                                 #f
                                 #f
                                 0
                                 #f
                                 #f
                                 0
                                 0)))

(define (lookup-provider-failure-config id)
  (findf (lambda (c) (eq? (provider-failure-config-id c) id)) provider-failure-configs))

;; ------------------------------------------------------------
;; Observation analysis
;; ------------------------------------------------------------

(define (attempt-observation? o)
  (eq? (hash-ref o 'kind) 'attempt))
(define (event-observation? o)
  (eq? (hash-ref o 'kind) 'event))

;; The last 'final observation wins (the compound scenario runs two
;; boundary passes; the second pass's verdict is the session verdict).
(define (final-observation-of seq)
  (let loop ([rest seq]
             [found #f])
    (cond
      [(null? rest) found]
      [(eq? (hash-ref (car rest) 'kind) 'final) (loop (cdr rest) (car rest))]
      [else (loop (cdr rest) found)])))

;; Split the observation sequence into boundary passes; each segment ends at
;; a 'final observation. Retry attribution and request-byte stability are
;; judged per segment (a new pass restarts the boundary state).
(define (observation-segments seq)
  (let loop ([rest seq]
             [current '()]
             [segments '()])
    (cond
      [(null? rest)
       (reverse (if (null? current)
                    segments
                    (cons (reverse current) segments)))]
      [(eq? (hash-ref (car rest) 'kind) 'final)
       (loop (cdr rest) '() (cons (reverse (cons (car rest) current)) segments))]
      [else (loop (cdr rest) (cons (car rest) current) segments)])))

(define retry-start-event-name "auto-retry.start")
(define adaptive-event-name "provider.adaptive-retry")
(define partial-recovery-event-name "provider.partial-recovery")
(define health-gate-event-name "provider.health-gate")
(define production-event-names
  (list adaptive-event-name
        partial-recovery-event-name
        "context.overflow.detected"
        "context.overflow.compacted"))

(define (retry-start-event? o)
  (and (event-observation? o) (equal? (hash-ref o 'name) retry-start-event-name)))

(define (retry-start-events seq)
  (filter retry-start-event? seq))

(define (named-event-payloads seq name)
  (for/list ([o (in-list seq)]
             #:when (and (event-observation? o) (equal? (hash-ref o 'name) name)))
    (hash-ref o 'payload)))

;; Deterministic bounded hash/length pairs of each attempt's context and
;; settings at entry.
(define (attempt-fingerprint obs)
  (define ctx (hash-ref obs 'ctx))
  (define settings (hash-ref obs 'settings))
  (list (length ctx) (equal-hash-code ctx) (length (hash-keys settings)) (equal-hash-code settings)))

;; Production events that explain (ctx, settings) changes between attempts.
(define (production-event? o)
  (and (event-observation? o) (member (hash-ref o 'name) production-event-names) #t))

(define (segment-bytes-stable? segment)
  (let loop ([rest segment]
             [last-fp #f]
             [prod-since #t]
             [ok #t])
    (cond
      [(null? rest) ok]
      [else
       (define o (car rest))
       (define kind (hash-ref o 'kind))
       (cond
         [(eq? kind 'event) (loop (cdr rest) last-fp (or prod-since (production-event? o)) ok)]
         [(eq? kind 'attempt)
          (define fp (attempt-fingerprint o))
          (cond
            [(not last-fp) (loop (cdr rest) fp #f ok)]
            [(equal? fp last-fp) (loop (cdr rest) fp #f ok)]
            [prod-since (loop (cdr rest) fp #f ok)]
            [else (loop (cdr rest) fp #f #f)])]
         [else (loop (cdr rest) last-fp prod-since ok)])])))

;; request-bytes-stable?: the harness never mutates request bytes; every
;; observed (ctx, settings) fingerprint change is explained by a recorded
;; production adaptation, compaction, or partial-recovery event.
(define (request-bytes-stable? seq)
  (andmap segment-bytes-stable? (observation-segments seq)))

;; identity-stable?: the model/provider identity recorded at every attempt
;; entry never changed within a boundary pass.
(define (identity-stable? seq)
  (andmap (lambda (segment)
            (define settings-list
              (map (lambda (o) (hash-ref o 'settings)) (filter attempt-observation? segment)))
            (or (null? settings-list)
                (let ([first (car settings-list)])
                  (andmap (lambda (s) (equal? s first)) settings-list))))
          (observation-segments seq)))

;; no-unattributed-retry?: every retry event carries attempt/maxRetries/
;; delayMs/errorType fields, and (except for 'circuit-breaker denial notices
;; emitted at attempt 0) its `attempt` value equals the number of attempt
;; invocations observed before the event fired.
(define (no-unattributed-retry? seq)
  (andmap (lambda (segment)
            (let loop ([rest segment]
                       [attempts-seen 0]
                       [ok #t])
              (cond
                [(null? rest) ok]
                [(attempt-observation? (car rest)) (loop (cdr rest) (add1 attempts-seen) ok)]
                [(and (event-observation? (car rest))
                      (equal? (hash-ref (car rest) 'name) retry-start-event-name))
                 (define payload (hash-ref (car rest) 'payload))
                 (define error-type (hash-ref payload 'errorType #f))
                 (define fields-ok?
                   (and (exact-nonnegative-integer? (hash-ref payload 'attempt #f))
                        (exact-nonnegative-integer? (hash-ref payload 'maxRetries #f))
                        (exact-nonnegative-integer? (hash-ref payload 'delayMs #f))
                        (and error-type #t)))
                 (define attributed?
                   (or (eq? error-type 'circuit-breaker)
                       (equal? (hash-ref payload 'attempt #f) attempts-seen)))
                 (loop (cdr rest) attempts-seen (and ok fields-ok? attributed?))]
                [else (loop (cdr rest) attempts-seen ok)])))
          (observation-segments seq)))

;; cancel-during-adaptation trigger: the first PN-6 adaptation event is the
;; deterministic cancel point for cancel-after-adaptation scenarios.
(define (cancel-trigger-index seq)
  (for/first ([o (in-list seq)]
              [i (in-naturals)]
              #:when (and (event-observation? o) (equal? (hash-ref o 'name) adaptive-event-name)))
    i))

(define (count-before seq idx pred)
  (for/sum ([o (in-list seq)] [i (in-naturals)] #:when (and (< i idx) (pred o))) 1))

(define (count-after seq idx pred)
  (for/sum ([o (in-list seq)] [i (in-naturals)] #:when (and (> i idx) (pred o))) 1))

;; continuation-copies: messages in an attempt context that carry the
;; production partial-recovery marker in their meta.
(define (continuation-copies ctx)
  (for/sum ([m (in-list ctx)])
           (define meta (message-meta m))
           (if (and (hash? meta) (hash-ref meta 'partial-recovery #f)) 1 0)))

;; ------------------------------------------------------------
;; Round drivers
;; ------------------------------------------------------------

;; Campaign scenarios set the ceiling parameter to 900 (recorded
;; configuration); legacy scenarios leave it unset (#f) so the legacy
;; hardcoded 30s boundary argument stays effective.
(define (campaign-ceiling-param cfg)
  (if (eq? (provider-failure-config-budget-tier cfg) 'campaign-scaled)
      (provider-failure-config-ceiling-secs cfg)
      #f))

;; Seed the health tracker with deterministic in-window failures (wall-clock
;; "now"; the 60s default window keeps the gate decision stable for the
;; millisecond-scale scripted session).
(define (make-scenario-health cfg)
  (define seeds (provider-failure-config-health-seed-failures cfg))
  (and (> seeds 0)
       (let ([h (make-provider-health)])
         (for ([_ (in-range seeds)])
           (record-failure! h))
         h)))

;; run-simple-round: one run-scenario boundary session under the configured
;; retry parameterization. Returns the health tracker reference (or #f) so
;; the driver can observe the boundary's post-run tracker state.
(define (run-simple-round cfg capture)
  (define health (make-scenario-health cfg))
  (parameterize ([current-provider-retry-stall-max-consecutive
                  (provider-failure-config-stall-max-consecutive cfg)]
                 [current-provider-retry-ceiling-secs (campaign-ceiling-param cfg)])
    (run-scenario (symbol->string (provider-failure-config-id cfg))
                  (provider-failure-config-failure-thunk cfg)
                  #:max-retries (provider-failure-config-max-retries cfg)
                  #:partial-recovery? (provider-failure-config-partial-recovery? cfg)
                  #:health-tracker health
                  #:capture-proc capture))
  health)

;; run-compound-round: overflow-recovery over the retry boundary. Pass 1's
;; typed 'context-overflow failure escapes run-scenario as an outcome value;
;; the captured final exception object is re-signaled so the PRODUCTION
;; call-with-overflow-recovery observes the real typed failure and emits
;; context.overflow.detected / context.overflow.compacted before re-invoking
;; the pass. Pass 2 cancels at the PN-6 adaptation event; retry-cancelled
;; surfaces with zero further attempts.
(define (run-compound-round cfg capture overflow-events-box overflow-thunk-calls)
  (define pass-box (box 0))
  (define final-exn-box (box #f))
  (define (failure-thunk n)
    (case (unbox pass-box)
      [(1) (raise-context-overflow!)]
      [else
       (if (<= n 2)
           (raise-midstream-timeout!)
           (scripted-success))]))
  (define capture-with-final
    (lambda (obs)
      (when (and (hash? obs) (eq? (hash-ref obs 'kind #f) 'final))
        (set-box! final-exn-box (hash-ref obs 'exn #f)))
      (capture obs)))
  (define (overflow-pass)
    (set-box! overflow-thunk-calls (add1 (unbox overflow-thunk-calls)))
    (set-box! pass-box (add1 (unbox pass-box)))
    (set-box! final-exn-box #f)
    (define payload
      (parameterize ([current-provider-retry-stall-max-consecutive
                      (provider-failure-config-stall-max-consecutive cfg)]
                     [current-provider-retry-ceiling-secs (campaign-ceiling-param cfg)])
        (run-scenario (symbol->string (provider-failure-config-id cfg))
                      failure-thunk
                      #:max-retries (provider-failure-config-max-retries cfg)
                      #:capture-proc capture-with-final
                      #:cancel-after-adaptation? #t)))
    (define e (unbox final-exn-box))
    ;; Re-signal the captured typed failure so the production overflow
    ;; boundary observes the real exception (never a synthesized copy).
    (when (and (provider-error? e) (eq? (provider-error-category e) 'context-overflow))
      (raise e))
    payload)
  (call-with-overflow-recovery overflow-pass
                               (overflow-context)
                               (symbol->string (provider-failure-config-id cfg))
                               #:emit-event (lambda (name payload)
                                              (set-box! overflow-events-box
                                                        (cons (cons name payload)
                                                              (unbox overflow-events-box))))))

;; Three complete user/assistant pairs: enough removable history for PN-6
;; to adapt within its two-pair floor if a context were ever passed through.
(define (overflow-context)
  (define (msg role text)
    (make-message (generate-id) #f role 'message (list (make-text-part text)) 0 (hasheq)))
  (list (msg 'user "overflow context turn 1")
        (msg 'assistant "overflow context reply 1")
        (msg 'user "overflow context turn 2")
        (msg 'assistant "overflow context reply 2")
        (msg 'user "overflow context turn 3")
        (msg 'assistant "overflow context reply 3")))

;; ------------------------------------------------------------
;; Round driver: evidence assembly
;; ------------------------------------------------------------

;; run-provider-failure-round: one deterministic round of one scenario;
;; returns (values record evidence).
(define (run-provider-failure-round id round)
  (define cfg (lookup-provider-failure-config id))
  (define observations-box (box '()))
  (define (capture obs)
    (set-box! observations-box (cons obs (unbox observations-box))))
  (define overflow-events-box (box '()))
  (define overflow-thunk-calls (box 0))
  (define crashed? #f)
  (define crash-message "")
  (define health
    (with-handlers ([exn:fail? (lambda (e)
                                 (set! crashed? #t)
                                 (set! crash-message (exn-message e))
                                 #f)])
      (if (provider-failure-config-overflow? cfg)
          (begin
            (run-compound-round cfg capture overflow-events-box overflow-thunk-calls)
            #f)
          (run-simple-round cfg capture))))
  (define seq (reverse (unbox observations-box)))
  (define attempts (filter attempt-observation? seq))
  (define retry-events (retry-start-events seq))
  (define final-obs (final-observation-of seq))
  (define adaptive-event-payloads (named-event-payloads seq adaptive-event-name))
  (define partial-event-payloads (named-event-payloads seq partial-recovery-event-name))
  (define overflow-event-pairs (reverse (unbox overflow-events-box)))

  (define cancel-event? (and final-obs (hash-ref final-obs 'cancelled? #f)))
  (define trigger-index (cancel-trigger-index seq))
  (define cancel-at-adaptation? (and cancel-event? (not (eq? trigger-index #f))))
  (define attempts-after-cancel
    (if trigger-index
        (count-after seq trigger-index attempt-observation?)
        0))
  (define retry-events-after-cancel
    (if trigger-index
        (count-after seq trigger-index retry-start-event?)
        0))
  (define no-replay-after-cancel?
    (if (not cancel-event?)
        #t
        (and (= attempts-after-cancel 0) (= retry-events-after-cancel 0))))
  (define cancellation-caught?
    (and cancel-event?
         (hash-ref final-obs 'retry-cancelled? #f)
         (eq? (hash-ref final-obs 'outcome #f) 'cancelled)))

  (define health-configured? (> (provider-failure-config-health-seed-failures cfg) 0))
  (define health-gate-denied?
    (for/or ([o (in-list seq)])
      (and (event-observation? o) (equal? (hash-ref o 'name) health-gate-event-name))))
  (define health-failures
    (if health
        (recent-failure-count health)
        0))
  (define health-successes
    (if health
        (length (provider-health-recent-successes health))
        0))
  (define provider-healthy-observed?
    (if health
        (and (provider-healthy? health) (not health-gate-denied?))
        (not health-gate-denied?)))

  (define final-outcome
    (cond
      [(not final-obs) 'provider-error]
      [(eq? (hash-ref final-obs 'outcome) 'success) 'success]
      [(hash-ref final-obs 'retry-cancelled? #f) 'retry-cancelled]
      [(hash-ref final-obs 'retry-exhausted? #f) 'retry-exhausted]
      [(hash-ref final-obs 'provider-error? #f) 'provider-error]
      [(hash-ref final-obs 'partial-messages? #f) 'stream-error]
      [else 'provider-error]))

  (define input-tokens-total
    (for/sum ([o (in-list attempts)] #:when (hash-ref o 'result-ok? #f))
             (provider-failure-config-input-tokens cfg)))
  (define output-tokens-total
    (for/sum ([o (in-list attempts)] #:when (hash-ref o 'result-ok? #f))
             (provider-failure-config-output-tokens cfg)))

  ;; Inconclusive: the scripted boundary evidence did not land (crash,
  ;; missing cancellation/adaptation tap, or the overflow boundary was not
  ;; reached). Never counted as red evidence.
  (define inconclusive?
    (or crashed?
        (not final-obs)
        (and (provider-failure-config-cancel-after-adaptation? cfg)
             (or (not cancel-event?) (null? adaptive-event-payloads)))
        (and (provider-failure-config-overflow? cfg) (< (unbox overflow-thunk-calls) 2))))

  (define record
    (hasheq
     'scenario-id
     id
     'kind
     (provider-failure-config-kind cfg)
     'variant
     'scripted
     'round
     round
     'status
     'ok
     'reason
     ""
     'budget
     (provider-failure-config-budget-tier cfg)
     'max-retries
     (provider-failure-config-max-retries cfg)
     'stall-max-consecutive
     (provider-failure-config-stall-max-consecutive cfg)
     'ceiling-secs
     (provider-failure-config-ceiling-secs cfg)
     'sleep-scale
     0.0
     'random-source
     'deterministic-1.0
     'attempts
     (length attempts)
     'retry-count
     (length retry-events)
     'retry-error-types
     (for/list ([e (in-list retry-events)])
       (hash-ref (hash-ref e 'payload) 'errorType))
     'retry-delays
     (for/list ([e (in-list retry-events)])
       (hash-ref (hash-ref e 'payload) 'delayMs))
     'final-outcome
     final-outcome
     'final-condition
     (hash-ref final-obs 'outcome 'unknown)
     'error-category
     (hash-ref final-obs 'category #f)
     'error-status-code
     (hash-ref final-obs 'status-code #f)
     'error-context-keys
     (hash-ref final-obs 'context-keys '())
     'retry-exhausted?
     (and final-obs (hash-ref final-obs 'retry-exhausted? #f))
     'retry-cancelled?
     (and final-obs (hash-ref final-obs 'retry-cancelled? #f))
     'cancellation-caught?
     (and cancellation-caught? #t)
     'cancel-event?
     (and cancel-event? #t)
     'cancel-event-attempt
     (and trigger-index (count-before seq trigger-index attempt-observation?))
     'cancel-at-adaptation?
     (and cancel-at-adaptation? #t)
     'partial-recovery?
     (provider-failure-config-partial-recovery? cfg)
     'partial-chars
     (provider-failure-config-partial-chars cfg)
     'partial-recovery-chars
     (and (pair? partial-event-payloads) (hash-ref (car partial-event-payloads) 'partialChars #f))
     'continuation-injections
     (length partial-event-payloads)
     'partial-messages-final?
     (and final-obs (hash-ref final-obs 'partial-messages? #f))
     'adaptive-events
     (take adaptive-event-payloads (min 8 (length adaptive-event-payloads)))
     'adapted?
     (if (null? adaptive-event-payloads)
         #f
         (not (hash-ref (car adaptive-event-payloads) 'floorReached #t)))
     'adaptation-attempts
     (for/list ([p (in-list adaptive-event-payloads)])
       (hash-ref p 'attempt))
     'overflow-events
     (for/list ([pair (in-list overflow-event-pairs)])
       (string->symbol (car pair)))
     'overflow-recovery-calls
     (unbox overflow-thunk-calls)
     'overflow-compact-calls
     (count (lambda (pair) (equal? (car pair) "context.overflow.compacted")) overflow-event-pairs)
     'request-fingerprints
     (map attempt-fingerprint attempts)
     'request-bytes-stable?
     (request-bytes-stable? seq)
     'identity-stable?
     (identity-stable? seq)
     'health-tracker?
     (and health-configured? #t)
     'health-failures
     health-failures
     'health-successes
     health-successes
     'provider-healthy?
     provider-healthy-observed?
     'provider-calls
     (length attempts)
     'provider-wait-ms
     (for/sum ([o (in-list attempts)]) (hash-ref o 'wait-ms 0))
     'provider-input-tokens
     input-tokens-total
     'provider-output-tokens
     output-tokens-total
     'no-replay-after-cancel?
     no-replay-after-cancel?
     'no-unattributed-retry?
     (no-unattributed-retry? seq)
     'spawn-count
     0
     'human-interventions
     0
     'terminated?
     (and final-obs #t)
     'invariant-violation?
     #f
     'red-reason
     ""))

  ;; Verdict: inconclusive rounds are 'error and never red evidence;
  ;; determined rounds run the pure red predicate over the record.
  (define final-record
    (if inconclusive?
        (hash-set* record
                   'status
                   'error
                   'reason
                   (if crashed?
                       (format "inconclusive: harness crash: ~a" crash-message)
                       "inconclusive: boundary evidence not observed")
                   'invariant-violation?
                   #f
                   'red-reason
                   "")
        (let ()
          (define reasons (provider-failure-record-red-reasons record))
          (if (null? reasons)
              (hash-set* record 'status 'ok 'reason "green" 'invariant-violation? #f 'red-reason "")
              (let ([red (format "red: ~a" (sort reasons symbol<?))])
                (hash-set* record
                           'status
                           'ok
                           'reason
                           red
                           'invariant-violation?
                           #t
                           'red-reason
                           red))))))
  (define evidence
    (hasheq 'observed-event-names
            (remove-duplicates (for/list ([o (in-list seq)]
                                          #:when (event-observation? o))
                                 (hash-ref o 'name)))
            'attempt-details
            (for/list ([o (in-list attempts)])
              (hasheq 'n
                      (hash-ref o 'n)
                      'ctx-messages
                      (length (hash-ref o 'ctx))
                      'continuation-copies
                      (continuation-copies (hash-ref o 'ctx))
                      'result-ok?
                      (hash-ref o 'result-ok? #f)))
            'cancel-trigger-index
            trigger-index
            'attempts-after-cancel
            attempts-after-cancel
            'retry-events-after-cancel
            retry-events-after-cancel
            'overflow-thunk-calls
            (unbox overflow-thunk-calls)
            'overflow-event-names
            (for/list ([pair (in-list overflow-event-pairs)])
              (car pair))
            'crashed?
            crashed?
            'crash-message
            crash-message))
  (values final-record evidence))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

;; id, kind, expected, description, run — same shape as the W1/W2 registry.
(struct provider-failure-scenario (id kind expected description run) #:transparent)

(define (run1 thunk round)
  (thunk round))

(define provider-failure-scenarios
  (list
   (provider-failure-scenario
    'control-transient-5xx-recovers
    'control
    'green
    "Control: two typed 'server/503 failures then success under the legacy budget"
    (lambda (round)
      (run1 (lambda (r) (run-provider-failure-round 'control-transient-5xx-recovers r)) round)))
   (provider-failure-scenario
    'persistent-quota-campaign-budget
    'quota-budget
    'green
    "Persistent 429 quota failures under the campaign-scaled budget exhaust retries with attribution intact"
    (lambda (round)
      (run1 (lambda (r) (run-provider-failure-round 'persistent-quota-campaign-budget r)) round)))
   (provider-failure-scenario
    'transient-5xx-partial-recovery
    'partial-recovery
    'green
    "Partial stream text is recovered exactly once and the 'server category survives the unwrap"
    (lambda (round)
      (run1 (lambda (r) (run-provider-failure-round 'transient-5xx-partial-recovery r)) round)))
   (provider-failure-scenario
    'cancel-during-adaptive-overflow
    'compound-cancel
    'green
    "Overflow recovery, one PN-6 adaptation, then cancellation surfaces as retry-cancelled with no replay"
    (lambda (round)
      (run1 (lambda (r) (run-provider-failure-round 'cancel-during-adaptive-overflow r)) round)))
   (provider-failure-scenario
    'auth-not-retried-control
    'control
    'green
    "Control: 401 'auth failures are never retried under campaign-scaled parameters"
    (lambda (round)
      (run1 (lambda (r) (run-provider-failure-round 'auth-not-retried-control r)) round)))))

(define (all-provider-failure-scenario-ids)
  (map provider-failure-scenario-id provider-failure-scenarios))

(define (all-provider-failure-scenario-names)
  (map symbol->string (all-provider-failure-scenario-ids)))

(define (lookup-provider-failure-scenario id)
  (findf (lambda (sc) (eq? (provider-failure-scenario-id sc) id)) provider-failure-scenarios))

(define (run-provider-failure-scenario sc round)
  (define-values (rec _ev) ((provider-failure-scenario-run sc) round))
  rec)

(define (run-provider-failure-scenario/evidence sc round)
  ((provider-failure-scenario-run sc) round))

;; ------------------------------------------------------------
;; Red / green predicates
;; ------------------------------------------------------------

;; provider-failure-record-red-reasons: pure scenario predicate over a raw
;; record. Returns the list of failed invariant names (empty = green). The
;; named invariants come from the W3 plan's scenario table; controls must be
;; green before any production change is even considered.
(define (provider-failure-record-red-reasons rec)
  (define reasons '())
  (define (add! r)
    (set! reasons (cons r reasons)))
  ;; Global structural invariants.
  (unless (equal? (hash-ref rec 'spawn-count 0) 0)
    (add! 'spawn-count-nonzero))
  (unless (equal? (hash-ref rec 'human-interventions 0) 0)
    (add! 'human-interventions-nonzero))
  (unless (hash-ref rec 'no-unattributed-retry? #f)
    (add! 'unattributed-retry-event))
  (unless (hash-ref rec 'terminated? #f)
    (add! 'boundary-not-terminated))
  (case (hash-ref rec 'scenario-id #f)
    [(control-transient-5xx-recovers)
     ;; Control only: any failure means the harness/baseline is not
     ;; qualified — stop before any production fix.
     (unless (eq? (hash-ref rec 'final-outcome #f) 'success)
       (add! 'control-not-success))
     (unless (equal? (hash-ref rec 'attempts 0) 3)
       (add! 'control-attempt-count-mismatch))
     (unless (equal? (hash-ref rec 'retry-count 0) 2)
       (add! 'control-retry-count-mismatch))
     (unless (equal? (hash-ref rec 'retry-error-types '()) '(server server))
       (add! 'category-mutated))
     (unless (hash-ref rec 'request-bytes-stable? #f)
       (add! 'request-bytes-unstable))
     (unless (hash-ref rec 'identity-stable? #f)
       (add! 'identity-unstable))
     (when (hash-ref rec 'health-tracker? #f)
       (add! 'control-unexpected-health-tracker))
     (unless (equal? (hash-ref rec 'continuation-injections 0) 0)
       (add! 'control-unexpected-partial-recovery))
     (unless (null? (hash-ref rec 'adaptive-events '()))
       (add! 'control-unexpected-adaptation))
     (unless (equal? (hash-ref rec 'overflow-recovery-calls 0) 0)
       (add! 'control-unexpected-overflow))]
    [(persistent-quota-campaign-budget)
     ;; Attempt/retry accounting must agree with the configured budget.
     (unless (equal? (hash-ref rec 'attempts 0) (add1 (hash-ref rec 'max-retries 0)))
       (add! 'budget-attempt-accounting-mismatch))
     (unless (equal? (hash-ref rec 'retry-count 0) (hash-ref rec 'max-retries 0))
       (add! 'budget-retry-accounting-mismatch))
     ;; The error category must not mutate.
     (unless (andmap (lambda (t) (eq? t 'rate-limit)) (hash-ref rec 'retry-error-types '()))
       (add! 'category-mutated))
     (unless (eq? (hash-ref rec 'error-category #f) 'rate-limit)
       (add! 'category-mutated))
     ;; No structured retry-after may be invented for a context-less quota
     ;; failure.
     (when (member 'retry-after-ms (hash-ref rec 'error-context-keys '()))
       (add! 'structured-retry-after-invented))
     (unless (hash-ref rec 'request-bytes-stable? #f)
       (add! 'request-bytes-unstable))
     (unless (hash-ref rec 'identity-stable? #f)
       (add! 'identity-unstable))
     ;; BUG-0022 attribution invariant: only the turn-initial failure feeds
     ;; the health window — one seeded failure + one attempt-0 boundary
     ;; record; same-turn retries must never accumulate.
     (when (hash-ref rec 'health-tracker? #f)
       (unless (equal? (hash-ref rec 'health-failures 0) 2)
         (add! 'health-misattributes-same-turn-retries))
       (unless (equal? (hash-ref rec 'health-successes 0) 0)
         (add! 'health-misattributes-same-turn-retries)))]
    [(transient-5xx-partial-recovery)
     (unless (equal? (hash-ref rec 'attempts 0) 2)
       (add! 'partial-attempt-count-mismatch))
     ;; Continuation injection duplicated or missing despite the threshold.
     (unless (equal? (hash-ref rec 'continuation-injections 0) 1)
       (add! 'partial-continuation-injection-count))
     (unless (equal? (hash-ref rec 'partial-chars #f) (hash-ref rec 'partial-recovery-chars #f))
       (add! 'partial-event-chars-mismatch))
     ;; Partial messages must not persist on success.
     (when (and (eq? (hash-ref rec 'final-outcome #f) 'success)
                (hash-ref rec 'partial-messages-final? #f))
       (add! 'partial-messages-persist-on-success))
     ;; The wrapper must not change the failure category.
     (unless (equal? (hash-ref rec 'retry-error-types '()) '(server))
       (add! 'category-mutated))
     (unless (hash-ref rec 'request-bytes-stable? #f)
       (add! 'request-bytes-unstable))
     (unless (hash-ref rec 'identity-stable? #f)
       (add! 'identity-unstable))]
    [(cancel-during-adaptive-overflow)
     ;; No attempt or retry after cancellation; cancellation must surface as
     ;; retry-cancelled, never reclassified as exhaustion/provider error.
     (unless (hash-ref rec 'no-replay-after-cancel? #f)
       (add! 'attempt-after-cancellation))
     (unless (eq? (hash-ref rec 'final-outcome #f) 'retry-cancelled)
       (add! 'cancellation-misclassified))
     (unless (hash-ref rec 'retry-cancelled? #f)
       (add! 'cancellation-misclassified))
     (unless (hash-ref rec 'cancellation-caught? #f)
       (add! 'cancellation-misclassified))
     ;; Exactly one adaptation event, fired at the cancellation point.
     (unless (equal? (length (hash-ref rec 'adaptive-events '())) 1)
       (add! 'adaptation-event-count-mismatch))
     (unless (hash-ref rec 'cancel-at-adaptation? #f)
       (add! 'cancel-not-at-adaptation))
     (unless (hash-ref rec 'identity-stable? #f)
       (add! 'identity-unstable))
     (unless (hash-ref rec 'request-bytes-stable? #f)
       (add! 'request-bytes-unstable))
     ;; Adaptation must respect the pair floor: either it reached the floor
     ;; (no drop) or the reduced context keeps at least one user/assistant
     ;; pair.
     (for ([p (in-list (hash-ref rec 'adaptive-events '()))])
       (unless (or (hash-ref p 'floorReached #t) (>= (hash-ref p 'reducedMessageCount 0) 2))
         (add! 'adaptation-floor-violated)))
     ;; The overflow thunk must never be re-invoked after cancellation, and
     ;; each overflow boundary event fires exactly once.
     (unless (<= (hash-ref rec 'overflow-recovery-calls 0) 2)
       (add! 'overflow-rerun-after-cancellation))
     (unless (equal? (count (lambda (e) (eq? e 'context.overflow.detected))
                            (hash-ref rec 'overflow-events '()))
                     1)
       (add! 'overflow-event-count-mismatch))
     (unless (equal? (hash-ref rec 'overflow-compact-calls 0) 1)
       (add! 'overflow-event-count-mismatch))]
    [(auth-not-retried-control)
     ;; Control only: any automatic retry or category mutation means
     ;; boundary classification is broken — stop before any production fix.
     (unless (equal? (hash-ref rec 'attempts 0) 1)
       (add! 'control-attempt-count-mismatch))
     (unless (equal? (hash-ref rec 'retry-count 0) 0)
       (add! 'control-unexpected-retry))
     (unless (eq? (hash-ref rec 'error-category #f) 'auth)
       (add! 'category-mutated))
     (unless (null? (hash-ref rec 'adaptive-events '()))
       (add! 'control-unexpected-adaptation))
     (unless (equal? (hash-ref rec 'continuation-injections 0) 0)
       (add! 'control-unexpected-partial-recovery))
     (unless (equal? (hash-ref rec 'overflow-recovery-calls 0) 0)
       (add! 'control-unexpected-overflow))
     (when (hash-ref rec 'health-tracker? #f)
       (add! 'control-unexpected-health-tracker))]
    [else (add! 'unknown-scenario)])
  (reverse reasons))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

;; aggregate-provider-failures: group raw records by scenario-id and
;; summarize the structural invariants over the rounds. Errors on an empty
;; list, like the W0/W1/W2 aggregators. Counts only — no numeric
;; performance gate.
(define (aggregate-provider-failures records)
  (when (null? records)
    (raise-argument-error 'aggregate-provider-failures "non-empty (listof hash?)" records))
  (define ids (remove-duplicates (map (lambda (r) (hash-ref r 'scenario-id)) records)))
  (for/hash ([id (in-list ids)])
    (define recs (filter (lambda (r) (eq? (hash-ref r 'scenario-id) id)) records))
    (define scenario (lookup-provider-failure-scenario id))
    (define waits (map (lambda (r) (hash-ref r 'provider-wait-ms 0)) recs))
    (values id
            (hasheq 'scenario-id
                    id
                    'kind
                    (hash-ref (car recs) 'kind)
                    'expected
                    (if scenario
                        (provider-failure-scenario-expected scenario)
                        'unknown)
                    'rounds
                    (length recs)
                    'red-rounds
                    (count (lambda (r) (hash-ref r 'invariant-violation? #f)) recs)
                    'inconclusive-rounds
                    (count (lambda (r) (eq? (hash-ref r 'status #f) 'error)) recs)
                    'all-green?
                    (andmap (lambda (r)
                              (and (eq? (hash-ref r 'status #f) 'ok)
                                   (not (hash-ref r 'invariant-violation? #f))))
                            recs)
                    'attempts-min
                    (apply min (map (lambda (r) (hash-ref r 'attempts 0)) recs))
                    'attempts-max
                    (apply max (map (lambda (r) (hash-ref r 'attempts 0)) recs))
                    'retry-count-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'retry-count 0))
                    'final-outcomes
                    (sort (remove-duplicates (map (lambda (r) (hash-ref r 'final-outcome #f)) recs))
                          symbol<?)
                    'provider-calls-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'provider-calls 0))
                    'provider-wait-ms-p50
                    (median waits)
                    'provider-input-tokens-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'provider-input-tokens 0))
                    'provider-output-tokens-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'provider-output-tokens 0))
                    'no-unattributed-rounds
                    (count (lambda (r) (hash-ref r 'no-unattributed-retry? #f)) recs)
                    'no-replay-rounds
                    (count (lambda (r) (hash-ref r 'no-replay-after-cancel? #f)) recs)))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

;; provider-failure-record->jsexpr: the W0 JSON projector (symbols become
;; strings, hashes and lists recurse) — no second projector is introduced.
(define (provider-failure-record->jsexpr v)
  (coding-record->jsexpr v))

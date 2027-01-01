#lang racket/base

;; benchmarks/eval/real-provider.rkt — controlled real-model evaluation
;; (v1.03.00 W1).
;;
;; This module EXTENDS the existing coding-eval harness; it does not define a
;; competing benchmark framework. Every controlled run goes through the same
;; mission runner (run-mission/checkout), the same frozen coding tasks and the
;; same independent project-directory checks as a scripted coding-eval round.
;; The only new moving part is the provider-factory seam in runner.rkt: the
;; default factory is byte-identical to the original scripted provider, while
;; a controlled run injects a factory whose provider impl wraps the real
;; provider adapter.
;;
;; Safety contract:
;;   - an explicit authorization flag is mandatory, checked before any
;;     provider impl is constructed or any network call is possible;
;;   - requested and effective provider/model/reasoning identity are recorded
;;     and compared; any mismatch or override is refused;
;;   - cumulative ceilings (input/output tokens, provider quota, spend,
;;     retries, wall time) are enforced before each provider call;
;;   - completion is decided ONLY by independent file checks, never by the
;;     evaluated agent's final-text success claim;
;;   - ceiling/exception outcomes are infra-failures, never capability
;;     failures;
;;   - evidence is redacted with the shared provider sanitizer and carries a
;;     reproducible, secret-free execution manifest;
;;   - evidence classes are disjoint and never aggregated together.
;;
;; No module-level side effect calls a provider. This file is qualified in
;; tests with scripted providers and deterministic negative controls only.

(require racket/base
         racket/list
         racket/port
         racket/set
         racket/string
         racket/generator
         (only-in "../../llm/provider.rkt"
                  provider?
                  provider-name
                  provider-capabilities
                  provider-send
                  provider-stream
                  make-provider)
         (only-in "../../llm/model.rkt"
                  model-response?
                  model-response-usage
                  model-response-model
                  model-response-stop-reason
                  stream-chunk?
                  stream-chunk-usage)
         "economy.rkt"
         (only-in "v10313-workloads.rkt" trusted-recovery-status)
         "evidence-diagnostics.rkt"
         "../../util/tool-outcomes.rkt"
         (only-in "../../tools/scheduler-execution.rkt" current-committed-tool-observer)
         (only-in "../mission/runner.rkt" current-mission-retry)
         (only-in "coding.rkt" behavioral-coding-task)
         (submod "coding.rkt" internal)
         "campaign-sites.rkt"
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-evidence-from-events)
         (only-in "../../tools/permission-gate.rkt"
                  permission-config?
                  permission-config-policy-mode
                  permission-config-auto-approved-tools
                  make-default-permission-config)
         (only-in "../../interfaces/sdk.rkt" runtime-rt-session)
         (only-in "../../runtime/agent-session.rkt" close-session!)
         (only-in "../../runtime/goal/workspace-revision.rkt"
                  current-revision-snapshot
                  workspace-content-snapshot)
         (only-in "../mission/provider.rkt" sanitize-provider-preview)
         (only-in "../mission/runner.rkt"
                  current-mission-boundary
                  run-mission/checkout
                  remove-mission-dirs
                  current-provider-factory
                  provider-accounting-records
                  provider-accounting-input-tokens
                  provider-accounting-output-tokens)
         (only-in "../mission/missions.rkt" mission-spec-script)
         (only-in "coding.rkt"
                  coding-task?
                  coding-task-id
                  coding-task-spec
                  coding-task-budget
                  task-check-results
                  current-coding-price-table)
         (only-in "campaign-timing.rkt"
                  start-local-phase
                  raise-campaign-timeout!
                  exn:fail:q-timeout?
                  current-campaign-execution-phase)
         (only-in "run.rkt" build-eval-meta))

;; v1.03.13 timing wave: timing_version 2 enables typed timeout diagnostics
;; on ceiling violations; historical manifests keep raise-controlled! semantics.
(define current-typed-timeout? (make-parameter #f))
;; Provider-attempt model budget for the wrapper. Under v2, wall-ms in the
;; controlled config is the separate per-arm execution deadline, while this
;; bound constrains actual cumulative provider-attempt duration (call wait-ms).
(define current-campaign-provider-model-limit-ms (make-parameter #f))

(provide (struct-out controlled-identity)
         (struct-out controlled-ceilings)
         (struct-out controlled-config)
         (struct-out exn:fail:controlled-run)
         make-controlled-identity
         make-controlled-ceilings
         make-controlled-config
         make-controlled-permission-config
         evidence-classes
         ceiling-field-names
         identity-record
         ceilings-record
         config-record
         check-identity!
         check-ceilings!
         enforce-ceiling!
         current-typed-timeout?
         current-campaign-provider-model-limit-ms
         authorize-controlled-run!
         verify-provider-identity!
         compute-cost-usd
         make-controlled-provider-factory
         make-live-provider-producer
         run-controlled-coding-task
         classify-terminal-outcome
         classify-controlled-exn
         capability-failure?
         assert-evidence-class-separation!
         aggregate-controlled-records
         redact-evidence
         build-execution-manifest
         current-monetary-accounting?)

;; ------------------------------------------------------------
;; Structured refusal
;; ------------------------------------------------------------

(struct exn:fail:controlled-run exn:fail (code detail) #:transparent)

(define (raise-controlled! code message detail)
  (raise (exn:fail:controlled-run (format "controlled-run ~a: ~a" code message)
                                  (current-continuation-marks)
                                  code
                                  detail)))

;; ------------------------------------------------------------
;; Configuration values
;; ------------------------------------------------------------

;; Evidence classes are disjoint: a record belongs to exactly one, and an
;; aggregate may never span more than one.
(define evidence-classes '(deterministic-fixture observational controlled-real-model))

(define ceiling-field-names '(input-tokens output-tokens provider-quota spend-usd retries wall-ms))

(struct controlled-identity
        (requested-provider requested-model
                            effective-provider
                            effective-model
                            requested-reasoning
                            effective-reasoning)
  #:transparent)

(struct controlled-ceilings (input-tokens output-tokens provider-quota spend-usd retries wall-ms)
  #:transparent)

(struct controlled-config
        (authorized? identity ceilings tool-set permission-config evidence-class flags)
  #:transparent)

(define (make-controlled-identity #:requested-provider [requested-provider #f]
                                  #:requested-model [requested-model #f]
                                  #:effective-provider [effective-provider #f]
                                  #:effective-model [effective-model #f]
                                  #:requested-reasoning [requested-reasoning #f]
                                  #:effective-reasoning [effective-reasoning #f])
  (controlled-identity requested-provider
                       requested-model
                       effective-provider
                       effective-model
                       requested-reasoning
                       effective-reasoning))

(define (make-controlled-ceilings #:input-tokens [input-tokens #f]
                                  #:output-tokens [output-tokens #f]
                                  #:provider-quota [provider-quota #f]
                                  #:spend-usd [spend-usd #f]
                                  #:retries [retries #f]
                                  #:wall-ms [wall-ms #f])
  (controlled-ceilings input-tokens output-tokens provider-quota spend-usd retries wall-ms))

(define (make-controlled-config #:authorized? [authorized? #f]
                                #:identity [identity #f]
                                #:ceilings [ceilings #f]
                                #:tool-set [tool-set '()]
                                #:permission-config [permission-config #f]
                                #:evidence-class [evidence-class 'controlled-real-model]
                                #:flags [flags '()])
  (controlled-config authorized? identity ceilings tool-set permission-config evidence-class flags))

(define (identity-record ident)
  (hasheq 'requested-provider
          (controlled-identity-requested-provider ident)
          'requested-model
          (controlled-identity-requested-model ident)
          'effective-provider
          (controlled-identity-effective-provider ident)
          'effective-model
          (controlled-identity-effective-model ident)
          'requested-reasoning-config
          (controlled-identity-requested-reasoning ident)
          'reasoning-config
          (controlled-identity-effective-reasoning ident)))

(define (ceilings-record ceilings)
  (hasheq 'input-tokens
          (controlled-ceilings-input-tokens ceilings)
          'output-tokens
          (controlled-ceilings-output-tokens ceilings)
          'provider-quota
          (controlled-ceilings-provider-quota ceilings)
          'spend-usd
          (controlled-ceilings-spend-usd ceilings)
          'retries
          (controlled-ceilings-retries ceilings)
          'wall-ms
          (controlled-ceilings-wall-ms ceilings)))

(define (permission-descriptor cfg)
  (define pc (controlled-config-permission-config cfg))
  (and pc
       (permission-config? pc)
       (hasheq 'policy-mode
               (permission-config-policy-mode pc)
               'auto-approved-tools
               (set->list (permission-config-auto-approved-tools pc)))))

(define (config-record cfg)
  (hasheq 'authorized?
          (controlled-config-authorized? cfg)
          'identity
          (identity-record (controlled-config-identity cfg))
          'ceilings
          (ceilings-record (controlled-config-ceilings cfg))
          'tool-set
          (controlled-config-tool-set cfg)
          'permission-config
          (permission-descriptor cfg)
          'evidence-class
          (controlled-config-evidence-class cfg)
          'flags
          (controlled-config-flags cfg)))

;; ------------------------------------------------------------
;; Authorization and identity refusal
;; ------------------------------------------------------------

(define (check-identity! ident)
  (unless (controlled-identity? ident)
    (raise-controlled! 'identity-incomplete "identity config missing" #f))
  (define pairs
    (list (cons 'provider
                (cons (controlled-identity-requested-provider ident)
                      (controlled-identity-effective-provider ident)))
          (cons 'model
                (cons (controlled-identity-requested-model ident)
                      (controlled-identity-effective-model ident)))
          (cons 'reasoning-config
                (cons (controlled-identity-requested-reasoning ident)
                      (controlled-identity-effective-reasoning ident)))))
  (for ([p (in-list pairs)])
    (define field (car p))
    (define requested (car (cdr p)))
    (define effective (cdr (cdr p)))
    (unless (and requested effective)
      (raise-controlled! 'identity-incomplete
                         (format "~a identity must be requested and effective" field)
                         field))
    (unless (equal? requested effective)
      (raise-controlled! (string->symbol (format "identity-~a-mismatch" field))
                         (format "requested ~a identity differs from effective identity" field)
                         field)))
  (unless (and (string? (controlled-identity-effective-provider ident))
               (string? (controlled-identity-effective-model ident)))
    (raise-controlled! 'identity-incomplete "provider and model identity must be strings" #f))
  ident)

;; Ceilings must be explicit: a missing ceiling is a refusal, not an implicit
;; unbounded allowance. #f therefore does not satisfy this check unless spend
;; accounting has been explicitly disabled for a subscription-only campaign.
(define (valid-ceiling? v)
  (and (real? v) (not (negative? v))))

(define (check-ceilings! ceilings)
  (unless (controlled-ceilings? ceilings)
    (raise-controlled! 'ceilings-missing "ceiling config missing" #f))
  (for ([name (in-list ceiling-field-names)])
    (define v (hash-ref (ceilings-record ceilings) name #f))
    (unless (or (and (eq? name 'spend-usd) (not (current-monetary-accounting?))) (valid-ceiling? v))
      (raise-controlled! 'invalid-ceiling
                         (format "~a ceiling must be an explicit nonnegative real" name)
                         name)))
  ceilings)

;; Public single-ceiling guard: used by the wrapper and by negative-control
;; tests. Raises a structured refusal rather than silently clamping.
(define (enforce-ceiling! kind value ceiling)
  (when (and ceiling (> value ceiling))
    (if (and (current-typed-timeout?)
             (memq kind '(per-run-model-time-ms cumulative-model-time-ms total-elapsed-ms)))
        (raise-campaign-timeout! (case kind
                                   [(per-run-model-time-ms) "per-run-model"]
                                   [(cumulative-model-time-ms) "cumulative-model"]
                                   [else "campaign-elapsed"])
                                 (current-campaign-execution-phase)
                                 (if (integer? value) value 0)
                                 (if (integer? ceiling) ceiling 0))
        (raise-controlled! (string->symbol (format "ceiling-~a-exceeded" kind))
                           (format "~a ceiling exceeded: ~a > ~a" kind value ceiling)
                           (hasheq 'kind kind 'value value 'ceiling ceiling))))
  value)

;; The explicit authorization gate. Called before any provider impl is built.
(define (authorize-controlled-run! cfg)
  (unless (controlled-config? cfg)
    (raise-controlled! 'bad-config "controlled config missing" #f))
  (unless (controlled-config-authorized? cfg)
    (raise-controlled! 'authorization-required
                       "controlled run requires --authorize-controlled-run"
                       #f))
  (unless (memq (controlled-config-evidence-class cfg) evidence-classes)
    (raise-controlled! 'bad-evidence-class
                       (format "unknown evidence class: ~a" (controlled-config-evidence-class cfg))
                       (controlled-config-evidence-class cfg)))
  (check-identity! (controlled-config-identity cfg))
  (check-ceilings! (controlled-config-ceilings cfg))
  (when (and (current-monetary-accounting?)
             (controlled-ceilings-spend-usd (controlled-config-ceilings cfg))
             (not (current-coding-price-table)))
    (raise-controlled! 'spend-ceiling-unpriced
                       "spend ceiling requires current-coding-price-table"
                       'spend-usd))
  cfg)

;; Runtime identity override detection: the impl must report exactly the
;; effective provider name that was authorized.
(define (verify-provider-identity! impl cfg)
  (define expected (controlled-identity-effective-provider (controlled-config-identity cfg)))
  (define actual (and (provider? impl) (provider-name impl)))
  (unless (and (string? actual) (string=? actual expected))
    (raise-controlled! 'identity-override-detected
                       (format "provider impl reports ~a, authorized ~a" actual expected)
                       (hasheq 'actual actual 'expected expected)))
  impl)

;; ------------------------------------------------------------
;; Cost from the shared coding price-table pattern
;; ------------------------------------------------------------

(module+ test-support
  (provide current-pricing-observer
           build-controlled-record))

(define (compute-cost-usd model input-tokens output-tokens)
  ((current-pricing-observer))
  (define table (current-coding-price-table))
  (define price (and table (hash-ref table model #f)))
  (and price
       (exact->inexact (/ (+ (* input-tokens (car price)) (* output-tokens (cdr price))) 1000000))))

;; ------------------------------------------------------------
;; Provider wrapper: cumulative accounting + ceiling enforcement
;; ------------------------------------------------------------

(struct usage-state (in-box out-box calls-box retries-box records-box start-box failure-box monetary?)
  #:transparent)

(define (make-usage-state monetary?)
  (usage-state (box 0)
               (box 0)
               (box 0)
               (box 0)
               (box '())
               (box (current-inexact-milliseconds))
               (box #f)
               monetary?))

;; The factory, provider and snapshot may outlive their parameterizations.
;; A caller can disable pricing, but cannot re-enable it for a subscription.
(define (price-usage? st)
  (and (usage-state-monetary? st) (current-monetary-accounting?)))

(define (usage-number usage keys)
  (let loop ([ks keys])
    (cond
      [(null? ks) 0]
      [else
       (define v (hash-ref usage (car ks) #f))
       (if (and (real? v) (not (negative? v)))
           v
           (loop (cdr ks)))])))

(define (accumulate-usage! st usage)
  (when (hash? usage)
    (define in (usage-number usage '(prompt_tokens inputTokens input_tokens)))
    (define out (usage-number usage '(completion_tokens outputTokens output_tokens)))
    (set-box! (usage-state-in-box st) (+ (unbox (usage-state-in-box st)) in))
    (set-box! (usage-state-out-box st) (+ (unbox (usage-state-out-box st)) out))))

(define (bounded-preview v)
  (sanitize-provider-preview (with-output-to-string (lambda () (write v)))))

(define (response-summary resp)
  (sanitize-provider-preview
   (format "model=~a stop=~a" (model-response-model resp) (model-response-stop-reason resp))))

(define (record-call! st t0 t1 request-preview response-preview)
  (define n (add1 (unbox (usage-state-calls-box st))))
  (set-box! (usage-state-calls-box st) n)
  (set-box! (usage-state-records-box st)
            (cons (hasheq 'index
                          n
                          't-start
                          t0
                          't-end
                          t1
                          'wait-ms
                          (max 0 (- t1 t0))
                          'request-preview
                          request-preview
                          'response-preview
                          response-preview)
                  (unbox (usage-state-records-box st)))))

;; Enforce every cumulative ceiling BEFORE delegating to the underlying
;; provider. A violation is an infrastructure failure, never a capability
;; result, and is recorded as such in the shared failure box.
(define (check-budget! st cfg)
  (define c (controlled-config-ceilings cfg))
  (define ident (controlled-config-identity cfg))
  (define model (controlled-identity-effective-model ident))
  (define in (unbox (usage-state-in-box st)))
  (define out (unbox (usage-state-out-box st)))
  (define calls (unbox (usage-state-calls-box st)))
  (define retries (unbox (usage-state-retries-box st)))
  (define elapsed (- (current-inexact-milliseconds) (unbox (usage-state-start-box st))))
  ;; Actual cumulative provider-attempt duration, never wall time spent in
  ;; local tools, sandbox setup, verification or evidence collection.
  (define attempt-ms
    (for/sum ([rec (in-list (unbox (usage-state-records-box st)))] #:when (hash? rec))
             (define w (hash-ref rec 'wait-ms 0))
             (if (and (real? w) (not (negative? w))) w 0)))
  (define spend (and (price-usage? st) (or (compute-cost-usd model in out) 0)))
  (enforce-ceiling! 'input-tokens in (controlled-ceilings-input-tokens c))
  (enforce-ceiling! 'output-tokens out (controlled-ceilings-output-tokens c))
  (enforce-ceiling! 'provider-quota calls (controlled-ceilings-provider-quota c))
  (when spend
    (enforce-ceiling! 'spend-usd spend (controlled-ceilings-spend-usd c)))
  (enforce-ceiling! 'retries retries (controlled-ceilings-retries c))
  (if (current-typed-timeout?)
      (let ([model-limit (current-campaign-provider-model-limit-ms)]
            [exec-limit (controlled-ceilings-wall-ms c)])
        (when (and model-limit (>= attempt-ms model-limit))
          (raise-campaign-timeout! "per-run-model"
                                   (current-campaign-execution-phase)
                                   (inexact->exact (floor attempt-ms))
                                   model-limit))
        (when (and exec-limit (>= elapsed exec-limit))
          (raise-campaign-timeout! "per-arm-execution"
                                   (current-campaign-execution-phase)
                                   (inexact->exact (floor elapsed))
                                   exec-limit)))
      (enforce-ceiling! 'wall-ms elapsed (controlled-ceilings-wall-ms c))))

(define (remember-controlled! e)
  (when (and (current-record-failure) (or (exn:fail:controlled-run? e) (exn:fail:q-timeout? e)))
    (box-cas! (current-record-failure) #f e)))

;; A ceiling breach must be visible even when the production loop swallows
;; the provider exception and returns a normal-looking result.
(define (preflight! st cfg)
  (define (stop! e)
    (remember-controlled! e)
    (set-box! (usage-state-failure-box st) e)
    (raise e))
  (with-handlers ([exn:fail:controlled-run? stop!]
                  [exn:fail:q-timeout? stop!])
    (check-budget! st cfg)))

(define (mark-infra! st e)
  (set-box! (usage-state-failure-box st) (or e #t))
  (raise-controlled! 'infra-failure
                     (if (exn? e)
                         (exn-message e)
                         "provider infrastructure failure")
                     'provider-exception))

(define (guard-provider-call st thunk)
  (with-handlers ([exn:fail:controlled-run? (lambda (e)
                                              (remember-controlled! e)
                                              (set-box! (usage-state-failure-box st) e)
                                              (raise e))]
                  [exn:fail? (lambda (e)
                               ;; Remember the governing clock before retry accounting
                               ;; can report a derivative ceiling breach.
                               (remember-controlled! e)
                               (set-box! (usage-state-retries-box st)
                                         (add1 (unbox (usage-state-retries-box st))))
                               (mark-infra! st e))])
    (thunk)))

(define (verify-response-model! resp cfg)
  (define expected (controlled-identity-effective-model (controlled-config-identity cfg)))
  (define actual (and (model-response? resp) (model-response-model resp)))
  (when (and (string? actual) (not (string=? actual expected)))
    (raise-controlled! 'identity-model-mismatch
                       (format "response model ~a differs from authorized ~a" actual expected)
                       (hasheq 'actual actual 'expected expected))))

(define (wrap-provider impl cfg st)
  (define bounded-r? (equal? (controlled-config-flags cfg) '(bounded-r)))
  (make-provider
   (lambda () (provider-name impl))
   (lambda () (provider-capabilities impl))
   (lambda (req)
     (preflight! st cfg)
     (when bounded-r?
       (raise-controlled! 'infra-failure "streaming required" #f))
     (define preview (bounded-preview req))
     (define t0 (current-inexact-milliseconds))
     (define resp (guard-provider-call st (lambda () (provider-send impl req))))
     (define t1 (current-inexact-milliseconds))
     (verify-response-model! resp cfg)
     (accumulate-usage! st (model-response-usage resp))
     (record-call! st t0 t1 preview (response-summary resp))
     resp)
   (lambda (req)
     (preflight! st cfg)
     (define preview
       (if bounded-r?
           "omitted"
           (bounded-preview req)))
     (define t0 (current-inexact-milliseconds))
     ;; R validates and settles the entire stream before handing any
     ;; chunks to the reducer. Never expose a peer error or infer a retry.
     (define gen
       (if bounded-r?
           (with-handlers ([exn:fail? (lambda (_) (mark-infra! st #f))])
             (when (unbox (usage-state-failure-box st))
               (error 'fixture "stopped"))
             (provider-stream impl req))
           (guard-provider-call st (lambda () (provider-stream impl req)))))
     (generator ()
                (let loop ()
                  (define chunk (gen))
                  (cond
                    [(not chunk)
                     (record-call! st t0 (current-inexact-milliseconds) preview "stream-chunks")
                     (yield #f)]
                    [else
                     (when (stream-chunk? chunk)
                       (accumulate-usage! st (stream-chunk-usage chunk)))
                     (yield chunk)
                     (loop)]))))))

;; Controlled permission config: only the declared tool set is auto-approved;
;; everything else falls through to the strict deny-by-default callback.
(define (make-controlled-permission-config cfg)
  (or (controlled-config-permission-config cfg)
      (make-default-permission-config #:auto-approved (list->set (controlled-config-tool-set cfg))
                                      #:needs-approval (set)
                                      #:policy-mode 'strict)))

(define (acc-value accounts key default)
  (if (and accounts (hash? accounts))
      ((hash-ref accounts key (lambda () default)))
      default))

;; Build the provider-factory seam value for run-mission/checkout. The
;; make-impl producer receives (spec project sessions); in tests it is a
;; scripted provider impl, in a live campaign it comes from
;; make-live-provider-producer. No impl is constructed here.
(define (make-controlled-provider-factory cfg make-impl #:dirs-box [dirs-box (box #f)])
  (authorize-controlled-run! cfg)
  (define factory-monetary? (current-monetary-accounting?))
  (lambda (spec project sessions)
    (define monetary? (and factory-monetary? (current-monetary-accounting?)))
    (set-box! dirs-box (cons project sessions))
    (define impl (make-impl spec project sessions))
    (unless (provider? impl)
      (raise-controlled! 'bad-provider-impl "provider producer returned a non-provider" #f))
    (verify-provider-identity! impl cfg)
    (define st (make-usage-state monetary?))
    (define model (controlled-identity-effective-model (controlled-config-identity cfg)))
    (define accounts
      (hasheq 'call-records
              (lambda () (reverse (unbox (usage-state-records-box st))))
              'input-tokens
              (lambda () (unbox (usage-state-in-box st)))
              'output-tokens
              (lambda () (unbox (usage-state-out-box st)))
              'retries
              (lambda () (unbox (usage-state-retries-box st)))
              'spend-usd
              (lambda ()
                (and (price-usage? st)
                     (compute-cost-usd model
                                       (unbox (usage-state-in-box st))
                                       (unbox (usage-state-out-box st)))))
              'wall-ms
              (lambda () (- (current-inexact-milliseconds) (unbox (usage-state-start-box st))))
              'failure
              (lambda () (unbox (usage-state-failure-box st)))))
    (values (wrap-provider impl cfg st) accounts (make-controlled-permission-config cfg))))

;; Live producer seam: reuses the existing adapter factory and auth store.
;; This function is never invoked by the qualification tests.
(define (make-live-provider-producer cfg
                                     #:provider-config [provider-config #f]
                                     #:project-dir [project-dir #f]
                                     #:base-url [base-url #f]
                                     #:max-tokens [max-tokens #f]
                                     #:credential-name [credential-name #f])
  (authorize-controlled-run! cfg)
  ;; The v1.03.00 authorization is closed. Even an old CLI or a caller
  ;; holding its config cannot turn a fixture reservation into network I/O.
  (lambda (_spec _project _sessions)
    (raise-controlled! 'authorization-required "live campaign closed" #f)))

;; ------------------------------------------------------------
;; Redaction and reproducible manifest
;; ------------------------------------------------------------

(define (redact-evidence v)
  (cond
    [(string? v) (sanitize-provider-preview v)]
    [(symbol? v) (sanitize-provider-preview (symbol->string v))]
    [(hash? v)
     (make-immutable-hash (for/list ([(k val) (in-hash v)])
                            (cons k (redact-evidence val))))]
    [(list? v) (map redact-evidence v)]
    [(pair? v) (cons (redact-evidence (car v)) (redact-evidence (cdr v)))]
    [else v]))

(define (redact-string s)
  (and (string? s) (sanitize-provider-preview s)))

(define (build-execution-manifest cfg #:repo-dir [dir (current-directory)])
  (authorize-controlled-run! cfg)
  (define meta (build-eval-meta dir))
  ;; commit and racket-version come from trusted tooling, not user input, so
  ;; they are recorded verbatim; user-controlled fields are redacted.
  (hasheq 'manifest-version
          1
          'kind
          "q-controlled-real-model-evaluation"
          'commit
          (hash-ref meta 'commit)
          'racket-version
          (hash-ref meta 'racket-version)
          'flags
          (map redact-string (controlled-config-flags cfg))
          'evidence-class
          (controlled-config-evidence-class cfg)
          'identity
          (redact-evidence (identity-record (controlled-config-identity cfg)))
          'ceilings
          (ceilings-record (controlled-config-ceilings cfg))
          'tool-set
          (map redact-string (controlled-config-tool-set cfg))
          'reasoning-config
          (redact-evidence (controlled-identity-effective-reasoning (controlled-config-identity cfg)))
          'price-table-configured?
          (if (current-coding-price-table) #t #f)))

;; ------------------------------------------------------------
;; Outcome classification and evidence-class separation
;; ------------------------------------------------------------

(define refusal-codes
  '(authorization-required authorization-refused
                           bad-config
                           bad-evidence-class
                           identity-incomplete
                           identity-provider-mismatch
                           identity-model-mismatch
                           identity-reasoning-config-mismatch
                           identity-mismatch
                           identity-override-detected
                           spend-ceiling-unpriced
                           evidence-class-mixing))

(define (classify-controlled-exn e)
  (cond
    [(not (exn:fail:controlled-run? e)) 'capability-failure]
    [(memq (exn:fail:controlled-run-code e) refusal-codes) 'authorization-refused]
    [else 'infra-failure]))

(define (classify-terminal-outcome rec)
  (cond
    [(hash-ref rec 'authorization-refused? #f) 'authorization-refused]
    [(or (hash-ref rec 'infra-failure? #f) (eq? (hash-ref rec 'terminal-outcome #f) 'infra-failure))
     'infra-failure]
    [(hash-ref rec 'verified-completion? #f) 'verified-completion]
    [(eq? (hash-ref rec 'status #f) 'ok) 'unverified-claim]
    [else 'capability-failure]))

(define (capability-failure? rec)
  (eq? (classify-terminal-outcome rec) 'capability-failure))

(define (assert-evidence-class-separation! records)
  (define classes (remove-duplicates (map (lambda (r) (hash-ref r 'evidence-class #f)) records)))
  (when (> (length classes) 1)
    (raise-controlled! 'evidence-class-mixing
                       (format "cannot aggregate across evidence classes: ~a" classes)
                       classes))
  (if (null? classes)
      #f
      (car classes)))

(define (count-outcome records outcome)
  (count (lambda (r) (eq? (classify-terminal-outcome r) outcome)) records))

(define (aggregate-controlled-records records)
  (when (null? records)
    (error 'aggregate-controlled-records "no records recorded"))
  (define class (assert-evidence-class-separation! records))
  (hasheq 'evidence-class
          class
          'rounds
          (length records)
          'verified-completions
          (count-outcome records 'verified-completion)
          'unverified-claims
          (count-outcome records 'unverified-claim)
          'capability-failures
          (count-outcome records 'capability-failure)
          'infra-failures
          (count-outcome records 'infra-failure)
          'authorization-refusals
          (count-outcome records 'authorization-refused)
          'total-input-tokens
          (for/sum ([r (in-list records)]) (hash-ref r 'provider-input-tokens 0))
          'total-output-tokens
          (for/sum ([r (in-list records)]) (hash-ref r 'provider-output-tokens 0))
          'total-cost-usd
          (and (current-monetary-accounting?)
               (for/sum ([r (in-list records)]) (or (hash-ref r 'cost-usd) 0)))
          'all-verified?
          (andmap (lambda (r) (eq? (classify-terminal-outcome r) 'verified-completion)) records)))

;; ------------------------------------------------------------
;; Controlled round execution (reuses the frozen coding harness)
;; ------------------------------------------------------------

;; Event-derived counters mirror coding.rkt's honest accounting. No scripted
;; assumption is made about the agent's success claim.
(define (started-tool-events events)
  (filter (lambda (e) (equal? (hash-ref e 'name #f) "tool.execution.started")) events))

(define (count-approval-events events)
  (count (lambda (e) (string-contains? (string-downcase (hash-ref e 'name "")) "approval")) events))

(define (count-useful-progress events)
  (count (lambda (e) (equal? (hash-ref e 'name #f) "tool.execution.correlated-completed")) events))

(define (count-verification-attempts events)
  (count (lambda (e) (equal? (hash-ref e 'tool-name #f) "bash")) (started-tool-events events)))

(define (count-repeated-tool-calls events)
  (define seen (make-hash))
  (for/sum ([e (in-list (started-tool-events events))])
           (define id (hash-ref e 'tool-call-id #f))
           (cond
             [(not id) 0]
             [(hash-has-key? seen id) 1]
             [else
              (hash-set! seen id #t)
              0])))

(define (script-mutation-count spec project)
  (for/sum ([turn (in-list ((mission-spec-script spec) project))])
           (for/sum ([item (in-list turn)] #:when (and (pair? item) (eq? (car item) 'tools)))
                    (count (lambda (tc) (member (car tc) (list "write" "edit"))) (cadr item)))))

(define (count-abandoned-work spec project events)
  (define observed
    (count (lambda (e) (member (hash-ref e 'tool-name #f) (list "write" "edit")))
           (started-tool-events events)))
  (max 0 (- observed (script-mutation-count spec project))))

(define (redact-transcript accounts)
  (for/list ([r (in-list (provider-accounting-records accounts))]
             [i (in-naturals)])
    (hasheq 'index
            (hash-ref r 'index i)
            'wait-ms
            (hash-ref r 'wait-ms 0)
            'request-preview
            (redact-string (hash-ref r 'request-preview #f))
            'response-preview
            (redact-string (hash-ref r 'response-preview #f)))))

(define (blank-mission-metrics task round)
  (hash-set* (hasheq 'status
                     'mismatch
                     'wall-ms
                     0
                     'init-ms
                     0
                     'resume-ms
                     0
                     'provider-calls
                     0
                     'provider-wait-ms
                     0
                     'tool-coverage-ms
                     0
                     'tool-count
                     0
                     'provider-input-tokens
                     0
                     'provider-output-tokens
                     0
                     'q-local-overhead-ms
                     0
                     'dispatch-latency-mean-ms
                     #f
                     'dispatch-latency-p50-ms
                     #f
                     'dispatch-latency-max-ms
                     #f
                     'turn-gap-mean-ms
                     #f
                     'turn-gap-p50-ms
                     #f
                     'turn-gap-max-ms
                     #f
                     'turn-gaps-ms
                     '()
                     'cpu-ms
                     0
                     'gc-ms
                     0
                     'mem-hwm-kb
                     0
                     'final-text
                     #f)
             'workload
             (coding-task-id task)
             'round
             round))

(define (base-metrics task round metrics)
  (hash-set* (blank-mission-metrics task round)
             'status
             (hash-ref metrics 'status 'mismatch)
             'wall-ms
             (hash-ref metrics 'wall-ms 0)
             'init-ms
             (hash-ref metrics 'init-ms 0)
             'resume-ms
             (hash-ref metrics 'resume-ms 0)
             'provider-calls
             (hash-ref metrics 'provider-calls 0)
             'provider-wait-ms
             (hash-ref metrics 'provider-wait-ms 0)
             'tool-coverage-ms
             (hash-ref metrics 'tool-coverage-ms 0)
             'tool-count
             (hash-ref metrics 'tool-count 0)
             'provider-input-tokens
             (hash-ref metrics 'provider-input-tokens 0)
             'provider-output-tokens
             (hash-ref metrics 'provider-output-tokens 0)
             'q-local-overhead-ms
             (hash-ref metrics 'q-local-overhead-ms 0)
             'dispatch-latency-mean-ms
             (hash-ref metrics 'dispatch-latency-mean-ms #f)
             'dispatch-latency-p50-ms
             (hash-ref metrics 'dispatch-latency-p50-ms #f)
             'dispatch-latency-max-ms
             (hash-ref metrics 'dispatch-latency-max-ms #f)
             'turn-gap-mean-ms
             (hash-ref metrics 'turn-gap-mean-ms #f)
             'turn-gap-p50-ms
             (hash-ref metrics 'turn-gap-p50-ms #f)
             'turn-gap-max-ms
             (hash-ref metrics 'turn-gap-max-ms #f)
             'turn-gaps-ms
             (hash-ref metrics 'turn-gaps-ms '())
             'cpu-ms
             (hash-ref metrics 'cpu-ms 0)
             'gc-ms
             (hash-ref metrics 'gc-ms 0)
             'mem-hwm-kb
             (hash-ref metrics 'mem-hwm-kb 0)
             'final-text
             (hash-ref metrics 'final-text #f)))

(define (build-controlled-record task round cfg metrics project events accounts checks infra-exn)
  (define ident (controlled-config-identity cfg))
  (define model (controlled-identity-effective-model ident))
  (define recorded-failure (acc-value accounts 'failure #f))
  (define effective-infra-exn (or infra-exn (and (exn? recorded-failure) recorded-failure)))
  (remember-controlled! effective-infra-exn)
  (define infra? (or (and infra-exn #t) (and recorded-failure #t)))
  (define status-ok? (eq? (hash-ref metrics 'status #f) 'ok))
  ;; v1.03.11: behavioral-oracle verdicts carry `result` rather than `ok?`.
  ;; Both forms are independent checks; a missing field is never a pass.
  (define (check-ok? r)
    (and (hash? r) (or (hash-ref r 'ok? #f) (eq? (hash-ref r 'result #f) 'pass))))
  (define checks-ok? (and (pair? checks) (andmap check-ok? checks)))
  ;; For a controlled real-model run the scripted final-text status is not
  ;; authoritative. Verified completion depends ONLY on independent
  ;; project-directory checks, never on the agent's final-text success claim.
  (define verified? (and (not infra?) checks-ok?))
  (define recovery-status
    (if infra?
        "unavailable"
        (trusted-recovery-status (coding-task-id task) checks)))
  (define wall (hash-ref metrics 'wall-ms 0))
  (define in (provider-accounting-input-tokens accounts))
  (define out (provider-accounting-output-tokens accounts))
  (define cost (and (current-monetary-accounting?) (compute-cost-usd model in out)))
  (define spec (coding-task-spec task))
  (define outcome
    (cond
      [infra? 'infra-failure]
      [(not verified?) (if status-ok? 'unverified-claim 'capability-failure)]
      [else 'verified-completion]))
  (hash-set* (base-metrics task round metrics)
             ;; frozen coding additive schema
             'task-id
             (coding-task-id task)
             'variant
             'controlled-real-model
             'model-id
             model
             'reasoning-config
             (controlled-identity-effective-reasoning ident)
             'tool-set
             (controlled-config-tool-set cfg)
             'budget
             (coding-task-budget task)
             'verified-completion?
             verified?
             'recovery-success?
             (equal? recovery-status "success")
             'recovery-status
             recovery-status
             'human-interventions
             (count-approval-events events)
             'useful-progress
             (count-useful-progress events)
             'abandoned-work
             (count-abandoned-work spec project events)
             'repeated-ineffective-tool-calls
             (count-repeated-tool-calls events)
             'verification-attempts
             (count-verification-attempts events)
             'time-per-completed-task-ms
             (and verified? wall)
             'tokens-per-completed-task
             (and verified? (+ in out))
             'cost-per-completed-task
             (and verified? cost)
             'provider-transcript
             (redact-transcript accounts)
             ;; controlled-run evidence additions
             'evidence-class
             (controlled-config-evidence-class cfg)
             'identity
             (identity-record ident)
             'ceilings
             (ceilings-record (controlled-config-ceilings cfg))
             'flags
             (controlled-config-flags cfg)
             'cost-usd
             cost
             'provider-quota-used
             (length (provider-accounting-records accounts))
             'retries
             (acc-value accounts 'retries 0)
             'infra-failure?
             (and infra? #t)
             'infra-failure-code
             (and (exn:fail:controlled-run? effective-infra-exn)
                  (exn:fail:controlled-run-code effective-infra-exn))
             'terminal-outcome
             outcome
             'manifest
             (build-execution-manifest cfg)))

;; run-controlled-coding-task: one controlled round of one frozen coding task.
;; The provider is supplied through the runner seam; scripted producers qualify
;; the harness without any network use. The record is classified by outcome
;; and evidence class, never by the agent's self-report.
(define (run-controlled-coding-task task round cfg make-impl #:repo-dir [dir (current-directory)])
  (unless (coding-task? task)
    (raise-controlled! 'bad-task "expected a frozen coding-task" #f))
  (authorize-controlled-run! cfg)
  (set! task (behavioral-coding-task (coding-task-id task)))
  (define dirs-box (box #f))
  (define project-box (box #f))
  (define-values (observe report) (make-economy dir))
  (define retries '())
  (define (factory spec project sessions)
    (set-box! project-box project)
    (set!-values (observe report) (make-economy project))
    ((make-controlled-provider-factory cfg make-impl #:dirs-box dirs-box) spec project sessions))
  (define caught (box #f))
  ;; v1.03.11 W16: passive, redacted operation-stage log. Never stores
  ;; arguments, payloads, messages, paths, or tool names.
  (define tool-outcomes (box '()))
  (define outcome-lock (make-semaphore 1))
  (define (note-outcome class _name)
    (call-with-semaphore outcome-lock
                         (lambda () (set-box! tool-outcomes (cons class (unbox tool-outcomes))))))
  (define mission-boundary (current-mission-boundary))
  (define end-setup (start-local-phase 'mission-setup))
  (define (observe-boundary event session root)
    (when (eq? event 'opened)
      (end-setup)
      (set! end-setup void))
    (mission-boundary event session root))
  (define-values (metrics project sessions runtimes)
    (with-handlers ([exn:fail:controlled-run? (lambda (e)
                                                (remember-controlled! e)
                                                (set-box! caught e)
                                                (define d (unbox dirs-box))
                                                (when d
                                                  (remove-mission-dirs (car d) (cdr d)))
                                                (values #f #f #f '()))])
      (parameterize ([current-mission-boundary observe-boundary]
                     [current-tool-phase-observer start-local-phase]
                     [current-provider-factory factory]
                     ;; Bind completion evidence to the actual isolated mission
                     ;; workspace discovered by the factory, not the checkout.
                     [current-revision-snapshot
                      (lambda () (workspace-content-snapshot (or (unbox project-box) dir)))]
                     [current-committed-tool-observer (lambda (name args) (observe name args))]
                     [current-tool-outcome-observer note-outcome]
                     [current-mission-retry (lambda (r)
                                              (when (< (length retries) 17)
                                                (set! retries (cons r retries))))])
        (run-mission/checkout (coding-task-spec task) round #:keep-dirs? #t))))
  (end-setup)
  ;; Even if verification or record construction fails, do not strand the
  ;; disposable mission. A second cleanup fault must not mask that failure.
  (define cleaned? #f)
  (define (cleanup!)
    (unless cleaned?
      (set! cleaned? #t)
      ;; Cleanup mirrors run-mission's non-keep path now that checks are applied.
      (for ([r (in-list runtimes)])
        (with-handlers ([exn:fail? (lambda (_) (void))])
          (close-session! (runtime-rt-session (hash-ref (unbox r) 'rt)))))
      (when (path? project)
        (remove-mission-dirs project sessions))))
  (define (assemble)
    (define infra-exn (unbox caught))
    (define events (append* (map (lambda (r) ((hash-ref (unbox r) 'entries))) runtimes)))
    (define accounts
      (if (pair? runtimes)
          (hash-ref (unbox (car runtimes)) 'provider)
          #f))
    (define retries* (reverse retries))
    (define outcomes (reverse (unbox tool-outcomes)))
    (define outcome-summary (tool-outcome-summary outcomes))
    (define ops (hash-ref (report '() retries*) 'operations))
    (define scheduler-starts (length (started-tool-events events)))
    (define checks
      (cond
        [(not (path? project)) '()]
        [else
         (define results
           (at-campaign-site 'verification (lambda () (task-check-results task project))))
         (if (eq? (coding-task-id task) 'feature)
             (let* ([first-op (and (pair? ops) (car ops))]
                    [ok? (and first-op
                              (equal? (hash-ref first-op 'tool) "read")
                              (equal? (hash-ref first-op 'target) "app")
                              (not (hash-ref first-op 'failed)))])
               (cons (hasheq 'label 'read-first 'ok? ok? 'result (if ok? 'pass 'fail)) results))
             results)]))
    (define record
      (build-controlled-record task
                               round
                               cfg
                               (or metrics (blank-mission-metrics task round))
                               project
                               events
                               (or accounts (hasheq))
                               checks
                               infra-exn))
    (cleanup!)
    ;; Rebuild the record with the caller's repo dir in the manifest.
    (define economy (report checks retries*))
    (define gate-evidence (completion-gate-evidence-from-events events))
    (hash-set* record
               'completion-gate-telemetry
               (hash-ref gate-evidence 'completion-gate-telemetry)
               'completion-verification
               (hash-ref gate-evidence 'completion-verification)
               'completion-claim
               (hash-ref gate-evidence 'completion-claim)
               'manifest
               (build-execution-manifest cfg #:repo-dir dir)
               'economy
               (hash-set* economy
                          'correlated-completions
                          (hash-ref record 'useful-progress)
                          'bash-starts
                          (hash-ref record 'verification-attempts)
                          'excess-mutation-starts
                          (hash-ref record 'abandoned-work)
                          'reused-call-ids
                          (hash-ref record 'repeated-ineffective-tool-calls)
                          ;; Bounded redacted operation-stage evidence.
                          'tool-outcome-classes
                          (map symbol->string (take outcomes (min (length outcomes) 1024)))
                          'tool-outcomes
                          outcome-summary
                          'scheduler-starts
                          scheduler-starts
                          'gate-exercised?
                          (pair? checks)
                          'complete
                          (and (hash-ref economy 'complete)
                               (pair? checks)
                               (= (length ops) (length (started-tool-events events)))))))
  (with-handlers ([exn:fail? (lambda (primary)
                               (with-handlers ([exn:fail? void])
                                 (cleanup!))
                               (raise primary))])
    (define result (at-campaign-site 'evidence-assembly assemble))
    ;; A converted loop result may reconcile perfectly against earlier
    ;; completed streams. A typed deadline still forbids terminal success.
    (define primary (and (current-record-failure) (unbox (current-record-failure))))
    (when (exn:fail:q-timeout? primary)
      (raise primary))
    result))

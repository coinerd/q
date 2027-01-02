#lang racket/base
;; v2 offline qualification. The old CLI and credential path are retired.
;; There is deliberately no producer/config override on the dispatch path.
(require racket/cmdline
         racket/generator
         racket/list
         json
         "coding.rkt"
         "real-provider.rkt"
         "campaign-accounting.rkt"
         "campaign-timing.rkt"
         "campaign-sites.rkt"
         "evidence-diagnostics.rkt"
         "../mission/provider.rkt"
         "../mission/missions.rkt"
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  current-completion-verification-runtime)
         (only-in "../mission/runner.rkt" current-mission-config-extras current-mission-retry)
         "../../llm/provider.rkt"
         "../../llm/model.rkt")
(provide run-campaign
         call-with-offline-pair
         v10311-held-constant-extras
         load-campaign-config
         campaign-ceilings-check!
         jsonable)

;; Held constant in both OFF and ON arms of every paired campaign.
(define v10311-held-constant-extras
  (hasheq 'task-ledger-enabled?
          #f
          'context-selection-authority-enabled?
          #f
          'compaction-entity-preservation-enabled?
          #f
          'memory-staleness-filter-enabled?
          #f
          'contribution-acceptance-enabled?
          #f))

;; Historical characterization only. Never used to authorize or price v2.
(define (load-campaign-config
         [path (build-path (current-directory) "benchmarks/eval/controlled-campaign-config.rktd")])
  (define (decode v)
    (cond
      [(or (boolean? v) (number? v) (string? v)) v]
      [(and (pair? v) (list? v))
       (case (car v)
         [(quote) (cadr v)]
         [(hasheq) (apply hasheq (map decode (cdr v)))]
         [(hash) (apply hash (map decode (cdr v)))]
         [(cons) (apply cons (map decode (cdr v)))]
         [else (error 'fixture "unsupported historical config")])]
      [else (error 'fixture "invalid historical config")]))
  (parameterize ([read-accept-reader #f]
                 [read-accept-lang #f]
                 [read-accept-graph #f])
    (decode (call-with-input-file path read))))
(define (jsonable v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(path? v) (path->string v)]
    [(hash? v)
     (for/hasheq ([(k x) (in-hash v)])
       (values (if (symbol? k)
                   k
                   (string->symbol (format "~a" k)))
               (jsonable x)))]
    [(pair? v) (cons (jsonable (car v)) (jsonable (cdr v)))]
    [else v]))
;; Local constructor for the structured refusal raised by reconciliation. The
;; authority struct is provided by real-provider; the raiser itself is not.
(define (raise-controlled! code message detail)
  (raise (exn:fail:controlled-run (format "controlled-run ~a: ~a" code message)
                                  (current-continuation-marks)
                                  code
                                  detail)))

;; Manifest-derived request and per-send output bounds. Historical offline
;; callers keep the legacy defaults, while the live driver binds the reviewed
;; manifest ceilings through current-campaign-limits.
(define (request-limit)
  (or (limit-value (current-campaign-limits) 'per-run-requests) 12))
(define (send-output-cap)
  (limit-value (current-campaign-limits) 'per-send-output-tokens 1024))
(define (frame-limit)
  (or (limit-value (current-campaign-limits) 'per-send-output-tokens) 64))

(define (campaign-ceilings-check! totals campaign _cfg)
  (for ([field ceiling-field-names]
        #:unless (and (eq? field 'spend-usd) (not (current-monetary-accounting?))))
    (enforce-ceiling! field (hash-ref totals field 0) (hash-ref campaign field))))

(define model "glm-5.3-flash")
(define (make-cfg evidence-class)
  (make-controlled-config #:authorized? #t
                          #:evidence-class evidence-class
                          #:identity
                          (make-controlled-identity #:requested-provider model
                                                    #:effective-provider model
                                                    #:requested-model model
                                                    #:effective-model model
                                                    #:requested-reasoning "default-no-override"
                                                    #:effective-reasoning "default-no-override")
                          #:ceilings (make-controlled-ceilings #:input-tokens 110000
                                                               #:output-tokens 4000
                                                               #:provider-quota 12
                                                               #:spend-usd 1.26
                                                               #:retries 1
                                                               #:wall-ms 600000)
                          #:tool-set '("read" "edit" "write" "bash")))
(define cfg (make-cfg 'deterministic-fixture))

;; Either a fixed script or an owned strict adapter, never a fallback.
(define (producer dispatch purpose on-request register! endpoint #:settings [settings #f])
  (lambda (spec project _sessions)
    (define (inject req)
      (if (and endpoint settings)
          (struct-copy model-request
                       req
                       [settings
                        (for/fold ([s (or (model-request-settings req) (hasheq))])
                                  ([(k v) (in-hash settings)])
                          (hash-set s k v))])
          req))
    (define script
      (if endpoint
          '()
          ((mission-spec-script spec) project)))
    (register! (if endpoint
                   (request-limit)
                   (length script)))
    (for ([turn script])
      (for ([item turn]
            #:when (eq? (car item) 'usage))
        (define u (cadr item))
        (unless (and (<= 0 (hash-ref u 'inputTokens) 1024) (<= 0 (hash-ref u 'outputTokens) 256))
          (error 'fixture "usage outside fixture bounds"))))
    (define impl
      (and (not endpoint) (scripted-provider-impl (make-scripted-provider script #:name model))))
    (define remaining
      (if endpoint
          (request-limit)
          (length script)))
    (define (send req thunk)
      (unless (positive? remaining)
        (error 'fixture "unscheduled request"))
      ;; Do not allow the outer loop to retry an ambiguous exchange, even
      ;; if setup failed before a ticket was committed.
      (define prior remaining)
      (set! remaining 0)
      (on-request req)
      (begin0 (if endpoint
                  (dispatch purpose
                            'remaining
                            (send-output-cap)
                            (inject req)
                            #:stream-endpoint endpoint)
                  (dispatch purpose 1024 256 thunk))
        (set! remaining (sub1 prior))))
    (make-provider
     (lambda () model)
     (lambda ()
       (if endpoint
           (hasheq 'streaming #t 'token-counting #f)
           (provider-capabilities impl)))
     (lambda (req)
       (when endpoint
         (set! remaining 0)
         (error 'fixture "streaming required"))
       (send req
             (lambda ()
               (define response (provider-send impl req))
               (unless (equal? model (model-response-model response))
                 (error 'fixture "wrong identity"))
               (values response (model-response-usage response)))))
     (lambda (req)
       (define chunks
         (send req
               (lambda ()
                 (define next (provider-stream impl req))
                 (let loop ([prior '()]
                            [done? #f]
                            [usage #f])
                   (define c (next))
                   (cond
                     [(not c)
                      (unless done?
                        (error 'fixture "partial stream"))
                      (values (reverse prior) usage)]
                     [(or done?
                          (>= (length prior) (+ 4 (frame-limit)))
                          (and (stream-chunk-usage c) (not (stream-chunk-done? c))))
                      (error 'fixture "ambiguous stream")]
                     [else (loop (cons c prior) (stream-chunk-done? c) (stream-chunk-usage c))])))))
       (generator ()
                  (for ([c chunks])
                    (yield c))
                  #f)))))

(require racket/string
         (only-in "../../llm/token-budget.rkt" estimate-text-tokens))
;; Estimate JSON components once each. No prompts, schemas or identifiers
;; retained; these diagnostics never participate in reservation arithmetic.
(define (assembly req)
  (define (size datum)
    (estimate-text-tokens (jsexpr->string datum)))
  (define totals
    (hasheq 'schemas
            (size (model-request-tools req))
            'checkpoint
            0
            'system
            0
            'user
            0
            'assistant
            0
            'tool
            0
            'other
            0))
  (for/fold ([h totals]) ([m (model-request-messages req)])
    (define text (hash-ref m 'content #f))
    (define group
      (case (hash-ref m 'role #f)
        [("system")
         (if (and (string? text) (string-contains? text "# Active task checkpoint"))
             'checkpoint
             'system)]
        [("user") 'user]
        [("assistant") 'assistant]
        [("tool") 'tool]
        [else 'other]))
    (hash-update h group (lambda (n) (+ n (size m))))))
(define (call-with-offline-pair root
                                purpose
                                run
                                #:loopback-port [port #f]
                                #:endpoint [target #f]
                                #:arms [arms '(B T)]
                                #:settings [settings #f]
                                #:evidence-class [evidence-class 'deterministic-fixture]
                                #:gate-runtimes [gate-runtimes (hasheq)]
                                #:config [campaign-cfg #f]
                                #:arm-start [arm-start void]
                                #:arm-finish [arm-finish void]
                                #:arm-parameterize [arm-parameterize #f])
  (when (and port (not (and (eq? purpose 'task) (exact-integer? port) (<= 1 port 65535))))
    (error 'fixture "invalid loopback schedule"))
  (when (and port target)
    (error 'fixture "ambiguous peer"))
  ;; Two distinct arms form a normal pair. A single arm is permitted only for
  ;; independently authorized recovery of one invalid run; recovery never
  ;; re-runs the retained comparison arms.
  (unless (and (list? arms)
               (memq (length arms) '(1 2))
               (andmap (lambda (arm) (memq arm '(B T))) arms)
               (or (= 1 (length arms)) (not (eq? (car arms) (cadr arms)))))
    (error 'fixture "invalid arm order"))
  (define endpoint (or target (and port (format "http://127.0.0.1:~a/api/coding/paas/v4" port))))
  (define cfg (or campaign-cfg (make-cfg evidence-class)))
  (define (measured-arm root arm proc #:expected-phase expected)
    (define meter (make-campaign-phase-meter))
    (parameterize ([current-campaign-phase-meter meter])
      (dynamic-wind void
                    (lambda () (call-with-campaign-arm root arm proc #:expected-phase expected))
                    (lambda () (arm-finish arm (campaign-phase-snapshot meter #:finish? #t))))))
  (define records
    (for/list ([arm arms]
               [index (in-naturals)])
      (arm-start arm)
      (measured-arm
       root
       arm
       #:expected-phase (if (zero? index)
                            "ready"
                            (string-append (symbol->string (car arms)) "-done"))
       (lambda (dispatch)
         ;; W14: record local admission rejections separately from physical
         ;; sends. A rejected request never becomes an attempt row, so it
         ;; must be traced here for strict reconciliation. The log is strictly
         ;; arm-local: an earlier arm's rejection must never contaminate the
         ;; second arm's assembly coverage or admission-outcome. Durable
         ;; pair-level failure classification reads campaign-admission-rejections
         ;; from the signed campaign state instead of an ambient box.
         (define admission-log (box '()))
         (parameterize ([current-completion-verification-runtime (hash-ref gate-runtimes arm #f)])
           ;; Experimental control: both arms receive identical non-treatment
           ;; settings. The ledger arm is only a sequence label; enabling the
           ;; durable task ledger there was an unintended second factor.
           (parameterize ([current-coding-price-table (and (current-monetary-accounting?)
                                                           (hash model (cons 10 40)))]
                          [current-request-child-scripts (hasheq)]
                          [current-mission-config-extras v10311-held-constant-extras]
                          [current-campaign-admission-log admission-log])
             (define expected 0)
             (define (register! n)
               (unless (and (zero? expected) (<= 1 n (request-limit)))
                 (error 'fixture "unscheduled worker or attempt"))
               (set! expected n))
             (define assemblies '())
             ;; The agent may convert dispatch exceptions to an infrastructure
             ;; record. Do not lose the original local failure to a later
             ;; reconciliation error or run the sibling after a failed settlement.
             ;; Admission rejections and genuine transport use the existing
             ;; authoritative row/rejection policies below.
             (define local-failure #f)
             (define (checked-dispatch purpose bound cap source #:stream-endpoint [peer #f])
               (with-handlers
                   ([exn:fail?
                     (lambda (e)
                       (when (and (not (current-monetary-accounting?))
                                  (not local-failure)
                                  (or (memq (campaign-failure-site e) '(settlement post-settlement))
                                      (and (equal? (transport-diagnostic-origin e) "campaign-local")
                                           (not (exn:fail:q-timeout? e)))))
                         (set! local-failure e))
                       (raise e))])
                 (dispatch purpose bound cap source #:stream-endpoint peer)))
             (define (make-producer observe)
               (producer checked-dispatch
                         purpose
                         (lambda (req)
                           (dynamic-wind void
                                         (lambda ()
                                           (set! assemblies (cons (assembly req) assemblies)))
                                         (start-local-phase 'assembly-evidence))
                           (observe req))
                         register!
                         endpoint
                         #:settings settings))
             (define (simulate-local-work phase)
               (define hook (current-campaign-local-delay-hook))
               (when (procedure? hook)
                 (hook phase)))
             (define (run-local)
               (at-campaign-site 'local-tools
                                 (lambda ()
                                   (parameterize ([current-campaign-execution-phase "local-tools"])
                                     (simulate-local-work "local-tools")
                                     (if arm-parameterize
                                         (arm-parameterize arm
                                                           (lambda () (run arm cfg make-producer)))
                                         (run arm cfg make-producer))))))
             (define raw
               (with-handlers ([exn:fail? (lambda (e) (raise (or local-failure e)))])
                 (run-local)))
             (when local-failure
               (raise local-failure))
             ;; A rejection is observed before any physical send. The ledger
             ;; therefore contains only physical requests; the log contains
             ;; locally rejected assemblies.
             (define rejections (reverse (unbox admission-log)))
             (define rows
               (at-campaign-site
                'reconciliation
                (lambda ()
                  (define state (campaign-state root))
                  (define name (symbol->string arm))
                  (define rows
                    (filter (lambda (r) (equal? name (hash-ref r 'arm))) (hash-ref state 'attempts)))
                  (when endpoint
                    (define totals (campaign-totals state name))
                    (define completed (hash-ref raw 'completed-streams 0))
                    (define ok?
                      (and (<= 1 completed expected)
                           (zero? (hash-ref totals 'unresolved))
                           (for/and ([key '(observed-input observed-output)])
                             (= (hash-ref totals key) (hash-ref raw key)))))
                    (unless ok?
                      (define base-detail
                        (hasheq 'expected
                                expected
                                'completed
                                completed
                                'unresolved
                                (hash-ref totals 'unresolved)
                                'physical-requests
                                (hash-ref totals 'physical-requests)
                                'settled-failures
                                (hash-ref totals 'settled-failures)
                                'unsettled
                                (hash-ref totals 'unsettled)
                                'observed-input
                                (hash-ref totals 'observed-input)
                                'observed-output
                                (hash-ref totals 'observed-output)
                                'reported-input
                                (hash-ref raw 'observed-input #f)
                                'reported-output
                                (hash-ref raw 'observed-output #f)))
                      ;; A timeout-interrupted attempt carries allowlisted typed
                      ;; diagnostics; surface them on reconciliation failure too.
                      (define detail
                        (for/fold ([d base-detail]) ([row (in-list rows)])
                          (for/fold ([acc d])
                                    ([k (in-list '(timeout-clock timeout-phase
                                                                 timeout-measured-ms
                                                                 timeout-ceiling-ms))])
                            (if (hash-has-key? row k)
                                (hash-set acc k (hash-ref row k))
                                acc))))
                      (raise-controlled! 'adapter-reconciliation
                                         "adapter reconciliation failed"
                                         detail))
                    ;; Rows are physical requests: completed streams plus settled
                    ;; failures. Locally rejected assemblies are not rows.
                    (set! expected (+ completed (hash-ref totals 'settled-failures 0)))
                    ;; Strict reconciliation: every assembled request is exactly
                    ;; one of a completed stream, a settled physical failure, or a
                    ;; local admission rejection. Nothing may disappear silently.
                    (unless (=
                             (length assemblies)
                             (+ completed (hash-ref totals 'settled-failures 0) (length rejections)))
                      (raise-controlled! 'assembly-coverage "assembly coverage" (hasheq))))
                  ;; Simulated runs have no completed-stream evidence and keep the
                  ;; scheduled-request coverage check.
                  (unless (or endpoint (= (length assemblies) expected))
                    (raise-controlled! 'assembly-coverage "assembly coverage" (hasheq)))
                  rows)))
             (at-campaign-site
              'evidence-validation
              (lambda ()
                (define record
                  (hash-set* raw
                             'assemblies
                             (reverse assemblies)
                             'local-rejections
                             rejections
                             'physical-sends
                             expected
                             'admission-outcome
                             (if (pair? rejections) "budget-exhaustion" "complete")))
                (define result (hash-set* record 'arm (symbol->string arm) 'requests rows))
                ;; v1.03.11 W16: every acceptance predicate has an individually
                ;; identifiable, bounded, redacted diagnostic. Legitimate model
                ;; mistakes and permission refusals are recorded observations;
                ;; protocol defects remain typed, fail-closed exceptions.
                (define economy (hash-ref result 'economy))
                (define outcome-classes
                  (map (lambda (v)
                         (if (symbol? v)
                             v
                             (string->symbol (format "~a" v))))
                       (hash-ref economy 'tool-outcome-classes '())))
                ;; The terminal transition measures the enriched immutable
                ;; record, including the size field, using the journal codec.
                (define diag
                  (parameterize ([current-campaign-execution-phase "verification"])
                    (simulate-local-work "verification")
                    (classify-evidence-diagnostic #:expected-rows expected
                                                  #:rows rows
                                                  #:economy economy
                                                  #:result-bytes 0
                                                  #:tool-outcomes outcome-classes)))
                (define result*
                  (hash-set* result
                             'evidence-diagnostic
                             (jsonable (or diag (hasheq 'code 'clean 'detail (hasheq))))
                             'operation-stages
                             (jsonable (tool-outcome-summary outcome-classes))
                             'evidence-bytes
                             0))
                (when (and diag (evidence-defect-code? (hash-ref diag 'code)))
                  (raise-controlled! (hash-ref diag 'code)
                                     "evidence acceptance predicate failed"
                                     (hash-set* (hash-ref diag 'detail)
                                                'diagnostic-class
                                                (symbol->string (hash-ref diag 'code))
                                                'phase
                                                "run")))
                result*))))))))
  (hasheq 'version
          2
          'evidence-class
          (symbol->string evidence-class)
          'records
          records
          'totals
          (campaign-totals (campaign-state root))))

(define (run-campaign #:root root
                      #:stage [stage 'smoke]
                      #:task [task 'bug-fix]
                      #:repo-dir [repo (current-directory)])
  (unless (and (memq stage '(smoke task)) (memq task (all-coding-task-names)))
    (error 'fixture "unsupported schedule"))
  (call-with-offline-pair root
                          stage
                          (lambda (_arm config make-producer)
                            (define rec
                              (run-controlled-coding-task (behavioral-coding-task task)
                                                          0
                                                          config
                                                          (make-producer void)
                                                          #:repo-dir repo))
                            (when (hash-ref rec 'infra-failure?)
                              (error 'fixture "infrastructure failure"))
                            (hasheq 'task
                                    (symbol->string task)
                                    'verified
                                    (hash-ref rec 'verified-completion?)
                                    'economy
                                    (hash-ref rec 'economy)))))

(module+ main
  (command-line
   #:program "q controlled campaign"
   #:args ()
   (displayln "Live campaign closed. Only deterministic offline qualification is available.")))

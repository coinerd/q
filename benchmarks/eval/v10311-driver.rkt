#lang racket/base

;; benchmarks/eval/v10311-driver.rkt — v1.03.11 D2 campaign driver.
;;
;; THIN driver: it owns only the v1.03.11 manifest/authorization/review gates,
;; the 18-run OFF/ON schedule, workspace isolation and the final report. All
;; transport, strict token/request accounting, controlled-run authorization,
;; evaluation workloads and behavioral oracles are reused unchanged from the
;; existing campaign infrastructure. No new platform or verifier is introduced.

(require json
         "campaign-sites.rkt"
         (only-in "campaign-timing.rkt" TIMEOUT-CLOCKS TIMEOUT-PHASES)
         racket/file
         racket/list
         racket/path
         racket/set
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  current-completion-verification-runtime)
         (only-in "../../runtime/worker-tool-advertisement.rkt"
                  current-policy-tool-projection-enabled
                  current-conclusively-unavailable-tools
                  current-provider-tool-surface-log)
         "v10313-workloads.rkt"
         "v10313-e3-attribution.rkt"
         (only-in "../../runtime/goal/workspace-revision.rkt" current-revision-snapshot)
         (only-in "../../runtime/auth/auth-store.rkt" lookup-credential credential-api-key)
         (only-in "../../util/json/checksum.rkt" sha256-file)
         (only-in "../../runtime/goal/goal-state.rkt" make-goal-check)
         "coding.rkt"
         "behavioral-oracle.rkt"
         "real-provider.rkt"
         (only-in "campaign-accounting.rkt"
                  initialize-campaign!
                  campaign-state
                  [campaign-totals ledger-totals]
                  campaign-admission-rejections
                  current-live-authorization
                  current-campaign-limits
                  current-campaign-monotonic-ms
                  attempt-model-time
                  transport-failure-stage
                  transport-diagnostic-class
                  transport-diagnostic-origin
                  exn:fail:q-timeout?
                  q-timeout-clock
                  q-timeout-phase
                  q-timeout-measured-ms
                  q-timeout-ceiling-ms
                  campaign-timeout-diagnostic)
         "controlled-campaign.rkt"
         "evidence-diagnostics.rkt"
         (only-in "v10311-offline-evaluation.rkt"
                  research-metric-keys
                  research-metrics-from-records
                  aggregate-research-metrics)
         "../mission/provider.rkt"
         (only-in "../mission/runner.rkt" current-mission-config-extras))

(provide run-v10311-campaign!
         validate-v10311-manifest!
         validate-v10313-manifest!
         v10311-manifest-limits
         current-v10311-clock
         current-v10311-head
         current-v10311-ancestry-check
         live-reconciliation-extras
         v10311-verify-settings
         make-v10311-cfg
         V10311-CONTINUATION-POLICY
         BUDGET-EXHAUSTION-CONTINUATION-POLICY
         remaining-quota?
         budget-exhaustion-continuable?
         failure-classification
         failure-stage
         classify-mixed-arm-failure)

;; Every live outbound body must carry the manifest-pinned thinking and
;; reasoning-effort fields. The pair harness injects these when `#:settings`
;; is supplied; a loopback rehearsal omits them because it binds no live
;; authorization, while still exercising the production streaming adapter.
(define (v10311-verify-settings backend)
  (hasheq 'thinking
          (hash-ref backend 'thinking)
          'reasoning-effort
          (hash-ref backend 'reasoning_effort)))

;; For a live wire pair, controlled-campaign reconciles each arm record against
;; the authoritative campaign ledger. The thin driver previously returned only
;; the condensed offline record, so the live path failed before the first send.
;; Derive the required fields from the same ledger the harness uses for its
;; cumulative checks; the live path binds them into every arm record.
(define (campaign-totals state [arm #f])
  ;; Exported quota helpers also read older sealed states without a policy
  ;; stamp, sometimes outside the dynamic extent of a campaign.
  (parameterize ([current-monetary-accounting? #f])
    (ledger-totals state arm)))

(define (live-reconciliation-extras root ledger-arm)
  (define totals (campaign-totals (campaign-state root) (symbol->string ledger-arm)))
  (hasheq 'physical-requests
          (hash-ref totals 'physical-requests)
          'completed-streams
          (hash-ref totals 'completed-streams)
          'observed-input
          (hash-ref totals 'observed-input)
          'observed-output
          (hash-ref totals 'observed-output)
          'encumbered-input
          (hash-ref totals 'encumbered-input)
          'encumbered-output
          (hash-ref totals 'encumbered-output)
          'settled-failures
          (hash-ref totals 'settled-failures)
          'unsettled
          (hash-ref totals 'unsettled)))

;; ------------------------------------------------------------
;; Immutable pins (owner-authorized via HANDOFF.md section 9)
;; ------------------------------------------------------------

(define MANIFEST-SCHEMA "q-v10311-campaign-manifest-v1")
(define V10313-MANIFEST-SCHEMA "q-v10313-campaign-manifest-v2")
(define AUTHORIZATION-SCHEMA "q-v10311-campaign-authorization-v1")
(define MODEL "glm-5.3-flash")
(define ENDPOINT "https://api.z.ai/api/coding/paas/v4")
;; Subscription-only D2: no price table is bound and no monetary calculation
;; is performed. Token, request and time ceilings are the real execution limits.
(define WORKLOADS '("interface-change" "test-fix" "partial-recovery"))
(define REQUIRED-FLAGS
  '(fresh_allocation separate_new_allocation
                     previous_terms_confirmed
                     overage_disabled
                     additional_charging_disabled
                     no_model_substitution
                     no_paid_fallback
                     subscription_quota_only
                     preserve_prior_consumption
                     conservative_accounting
                     no_supplementary_diagnostic_requests
                     no_replacement_runs))
(define CEILING-KEYS
  '(per_run_tokens per_run_requests
                   per_run_model_time_ms
                   total_tokens
                   physical_provider_requests
                   cumulative_model_time_ms
                   total_elapsed_ms))
(define RUN-COUNT 18)

(define current-v10311-clock (make-parameter (lambda () (current-inexact-milliseconds))))
(define current-v10311-head (make-parameter #f))
;; Lineage authority for rehearsals that run in shallow checkouts: production
;; uses git ancestry; callers that can supply an independently pinned ancestry
;; may parameterize this to avoid dependence on local object availability.
(define current-v10311-ancestry-check (make-parameter (lambda (sha head) (sha-ancestor? sha head))))

(define-runtime-path oracle-check-script "v10311-check.rkt")

;; Structured refusals carry a code and a JSON-safe detail map so the durable
;; failure report never needs to preserve a free-form message that might leak
;; an endpoint, credential or raw provider payload.
(define (raise-v10311-controlled! code message detail)
  (raise (exn:fail:controlled-run (format "controlled-run ~a: ~a" code message)
                                  (current-continuation-marks)
                                  code
                                  detail)))

(define (fail code message . detail)
  (raise-v10311-controlled! code
                            message
                            (if (pair? detail)
                                (car detail)
                                (hasheq))))

(define (read-json-file p)
  (call-with-input-file p read-json))

(define (sha-of p)
  (sha256-file p))

(define git-path (or (find-executable-path "git") "git"))

(define (head-sha)
  (or (current-v10311-head)
      (string-trim (with-output-to-string (lambda () (system* git-path "rev-parse" "HEAD"))))))

(define (sha-ancestor? sha head)
  (or (equal? sha head) (zero? (system*/exit-code git-path "merge-base" "--is-ancestor" sha head))))

;; ------------------------------------------------------------
;; Manifest and authorization validation
;; ------------------------------------------------------------

(define (require-hash! v who)
  (unless (hash? v)
    (fail 'schema (format "~a must be a JSON object" who)))
  v)

(define (validate-backend! backend)
  (require-hash! backend "backend")
  (for ([p (list (cons 'alias "zai-coding-plan")
                 (cons 'provider_name "openai-compatible")
                 (cons 'model MODEL)
                 (cons 'endpoint ENDPOINT)
                 (cons 'reasoning_effort "low"))])
    (unless (equal? (hash-ref backend (car p) #f) (cdr p))
      (fail 'backend-pin (format "backend ~a pin mismatch" (car p)))))
  (unless (equal? (hash-ref (hash-ref backend 'thinking #f) 'type #f) "enabled")
    (fail 'backend-pin "thinking.type must be enabled"))
  (unless (eq? (hash-ref backend 'fallback #f) #f)
    (fail 'backend-pin "fallback must be disabled")))

;; Workspace identifiers become both path components and exported pair ids.
(define (workspace-id? v)
  (and (string? v) (regexp-match? #px"^[A-Za-z0-9][A-Za-z0-9_-]{0,127}$" v)))

(define (validate-runs! runs)
  (unless (and (list? runs) (= (length runs) RUN-COUNT))
    (fail 'schedule (format "expected ~a runs" RUN-COUNT)))
  (for ([r runs]
        [i (in-naturals 1)])
    (require-hash! r "run")
    (unless (member (hash-ref r 'workload #f) WORKLOADS)
      (fail 'schedule "unknown workload" i))
    (unless (member (hash-ref r 'replicate #f) '(1 2 3))
      (fail 'schedule "replicate must be 1, 2 or 3" i))
    (unless (member (hash-ref r 'arm #f) '("OFF" "ON"))
      (fail 'schedule "arm must be OFF or ON" i))
    (unless (workspace-id? (hash-ref r 'workspace_key #f))
      (fail 'schedule "workspace_key must be a bounded identifier" i)))
  (unless (= (length (remove-duplicates (map (lambda (r) (hash-ref r 'workspace_key)) runs)))
             (quotient RUN-COUNT 2))
    (fail 'schedule "each pair must have a unique workspace_key"))
  (for ([w WORKLOADS])
    (for ([rep '(1 2 3)])
      (define group
        (filter (lambda (r) (and (equal? (hash-ref r 'workload) w) (= (hash-ref r 'replicate) rep)))
                runs))
      (unless (and (= (length group) 2)
                   (equal? (sort (map (lambda (r) (hash-ref r 'arm)) group) string<?) '("OFF" "ON")))
        (fail 'schedule "each workload/replicate must pair OFF and ON" (format "~a/~a" w rep))))))

(define (validate-timing-version! manifest)
  (define v (hash-ref manifest 'timing_version 1))
  (unless (memv v '(1 2))
    (fail 'schema "unsupported timing_version" v))
  (when (= v 2)
    (unless (exact-positive-integer?
             (hash-ref (hash-ref manifest 'ceilings (hasheq)) 'per_arm_execution_deadline_ms #f))
      (fail 'ceilings "timing_version 2 requires per_arm_execution_deadline_ms")))
  v)

(define (validate-ceilings! ceilings)
  (require-hash! ceilings "ceilings")
  (for ([k CEILING-KEYS])
    (define v (hash-ref ceilings k #f))
    (unless (and (real? v) (>= v 0))
      (fail 'ceilings (format "missing or invalid ceiling ~a" k)))))

(define (validate-accounting-flags! accounting)
  (require-hash! accounting "accounting")
  (for ([k '(quota_only monetary_calculation
                        paid_fallback
                        extra_usage_purchase
                        model_substitution
                        prior_consumption_separately
                        fresh_allocation_separately)])
    (define v (hash-ref accounting k 'missing))
    (cond
      [(eq? k 'monetary_calculation)
       (unless (eq? v #f)
         (fail 'accounting "monetary_calculation must be false"))]
      [(member k '(paid_fallback extra_usage_purchase model_substitution))
       (unless (eq? v #f)
         (fail 'accounting (format "~a must be false" k)))]
      [else
       (unless (eq? v #t)
         (fail 'accounting (format "~a must be true" k)))])))

(define (validate-v10311-manifest! manifest)
  (require-hash! manifest "manifest")
  (unless (equal? (hash-ref manifest 'schema #f) MANIFEST-SCHEMA)
    (fail 'schema "wrong manifest schema"))
  (unless (equal? (hash-ref (hash-ref manifest 'evidence_policy #f) 'allowed_live_class #f)
                  "controlled-real-model")
    (fail 'evidence-policy "manifest must declare controlled-real-model"))
  (validate-backend! (hash-ref manifest 'backend #f))
  (validate-runs! (hash-ref manifest 'runs #f))
  (validate-ceilings! (hash-ref manifest 'ceilings #f))
  (validate-accounting-flags! (hash-ref manifest 'accounting #f))
  manifest)

;; v1.03.13 manifest-driven generalization: additive schema v2 only. All
;; v1.03.11 pins, schedules and byte-exact expectations remain untouched.
(define (validate-v10313-runs! runs)
  (unless (and (list? runs) (positive? (length runs)) (even? (length runs)))
    (fail 'schedule "v2 runs must be a non-empty even-length list"))
  (for ([r runs]
        [i (in-naturals 1)])
    (require-hash! r "run")
    (unless (member (hash-ref r 'workload #f) (map symbol->string v10313-task-names))
      (fail 'schedule "unknown v2 workload" i))
    (unless (and (integer? (hash-ref r 'replicate #f)) (>= (hash-ref r 'replicate) 1))
      (fail 'schedule "invalid v2 replicate" i))
    (unless (member (hash-ref r 'arm #f) '("OFF" "ON"))
      (fail 'schedule "v2 arm must be OFF or ON" i))
    (unless (member (hash-ref r 'order #f) '("B" "T"))
      (fail 'schedule "v2 order must be B or T" i))
    (unless (workspace-id? (hash-ref r 'workspace_key #f))
      (fail 'schedule "v2 workspace_key must be a bounded identifier" i))
    (unless (exact-positive-integer? (hash-ref r 'seq #f))
      (fail 'schedule "v2 seq must be a positive integer" i)))
  (define seqs (map (lambda (r) (hash-ref r 'seq)) runs))
  (unless (= (length seqs) (length (remove-duplicates seqs)))
    (fail 'schedule "v2 sequence numbers must be unique"))
  (define keys (remove-duplicates (map (lambda (r) (hash-ref r 'workspace_key)) runs)))
  (unless (= (length keys) (quotient (length runs) 2))
    (fail 'schedule "each v2 pair must have a unique workspace_key"))
  (define workload-names (map symbol->string v10313-task-names))
  (define pair-groups '())
  (for ([k (in-list keys)])
    (define group (filter (lambda (r) (equal? (hash-ref r 'workspace_key) k)) runs))
    (unless (and (= (length group) 2)
                 (equal? (sort (map (lambda (r) (hash-ref r 'arm)) group) string<?) '("OFF" "ON")))
      (fail 'schedule "each v2 pair must have one OFF and one ON" k))
    (unless (equal? (sort (map (lambda (r) (hash-ref r 'order)) group) string<?) '("B" "T"))
      (fail 'schedule "each v2 pair must have unique B/T ledger order" k))
    (unless (and (= (length (remove-duplicates (map (lambda (r) (hash-ref r 'workload)) group))) 1)
                 (= (length (remove-duplicates (map (lambda (r) (hash-ref r 'replicate)) group))) 1))
      (fail 'schedule "each v2 pair must match exact workload and replicate" k))
    (set! pair-groups
          (cons (cons k (sort group < #:key (lambda (r) (hash-ref r 'seq)))) pair-groups)))
  (define pairs-in-order (reverse pair-groups))
  ;; Exact (workload, replicate) pairing: one pair per cell, contiguous
  ;; replicates 1..k for every declared workload, uniform k.
  (define cells
    (for/list ([p (in-list pairs-in-order)])
      (define r (cdr p))
      (cons (hash-ref (first r) 'workload) (hash-ref (first r) 'replicate))))
  (unless (= (length cells) (length (remove-duplicates cells)))
    (fail 'schedule "duplicate v2 workload/replicate cell"))
  (unless (equal? (sort (remove-duplicates (map car cells)) string<?) (sort workload-names string<?))
    (fail 'schedule "v2 schedule must cover every declared workload"))
  (define counts
    (remove-duplicates (for/list ([w (in-list workload-names)])
                         (length (filter (lambda (c) (equal? (car c) w)) cells)))))
  (unless (= (length counts) 1)
    (fail 'schedule "v2 workloads must have equal replicate counts"))
  (define k (first counts))
  (for ([w (in-list workload-names)])
    (unless (equal? (sort (for/list ([c (in-list cells)]
                                     #:when (equal? (car c) w))
                            (cdr c))
                          <)
                    (range 1 (add1 k)))
      (fail 'schedule "v2 replicates must be contiguous from 1" w)))
  ;; Counterbalance globally and within each workload.
  (define (first-arm p)
    (hash-ref (first (cdr p)) 'arm))
  (define (counterbalanced? ps)
    (= (length (filter (lambda (p) (equal? (first-arm p) "ON")) ps))
       (length (filter (lambda (p) (equal? (first-arm p) "OFF")) ps))))
  (unless (counterbalanced? pairs-in-order)
    (fail 'schedule "v2 schedule must be counterbalanced"))
  (for ([w (in-list workload-names)])
    (define wp (filter (lambda (p) (equal? (hash-ref (first (cdr p)) 'workload) w)) pairs-in-order))
    (unless (counterbalanced? wp)
      (fail 'schedule "v2 schedule must be counterbalanced within each workload" w)))
  runs)

(define (validate-v10313-manifest! manifest)
  (require-hash! manifest "manifest")
  (unless (equal? (hash-ref manifest 'schema #f) V10313-MANIFEST-SCHEMA)
    (fail 'schema "wrong v2 manifest schema"))
  (unless (equal? (hash-ref manifest 'treatment #f) V10313-TREATMENT)
    (fail 'treatment "v2 treatment must be e3-tool-projection"))
  (unless (equal? (hash-ref (hash-ref manifest 'evidence_policy #f) 'allowed_live_class #f)
                  "controlled-real-model")
    (fail 'evidence-policy "manifest must declare controlled-real-model"))
  (validate-backend! (hash-ref manifest 'backend #f))
  (validate-v10313-runs! (hash-ref manifest 'runs #f))
  (validate-ceilings! (hash-ref manifest 'ceilings #f))
  (validate-accounting-flags! (hash-ref manifest 'accounting #f))
  (validate-timing-version! manifest)
  manifest)

(define (v10313-gate-runtimes ledger-arms workspace-key workload)
  ;; Trusted completion verification is identical within each pair.
  (for/hash ([a (in-list ledger-arms)])
    (values a (gate-runtime workspace-key (string->symbol workload)))))

(define (v10313-arm-parameterize pair workload)
  (lambda (arm thunk)
    (define scheduled-entry
      (first (filter (lambda (r) (equal? (hash-ref r 'order) (symbol->string arm))) pair)))
    (define enabled? (equal? (hash-ref scheduled-entry 'arm) "ON"))
    (define unavailable
      (if enabled?
          (e3-projection-unavailable-names workload)
          (set)))
    (define arm-log (box '()))
    (parameterize ([current-policy-tool-projection-enabled enabled?]
                   [current-conclusively-unavailable-tools unavailable]
                   [current-provider-tool-surface-log arm-log])
      (thunk))))

;; Export only reloaded, enriched records. The request ledger remains the
;; sole accounting authority, not another copy in the condensed report.
(define (pair-evidence state arms)
  (define records
    (for/list ([arm arms])
      (for/fold ([rec (hash-ref state arm)]) ([k '(requests assemblies local-rejections)])
        (hash-remove rec k))))
  (define surfaces
    (for*/list ([rec records]
                [row (hash-ref rec 'provider-tool-surface)])
      (hash-set* row
                 'arm
                 (hash-ref rec 'arm)
                 'treatment-arm
                 (hash-ref rec 'treatment-arm)
                 'workload
                 (hash-ref rec 'task))))
  (hasheq 'treatment V10313-TREATMENT 'records records 'surface-log surfaces))

(define (validate-authorization! auth manifest manifest-sha review-path)
  (require-hash! auth "authorization")
  (unless (equal? (hash-ref auth 'schema #f) AUTHORIZATION-SCHEMA)
    (fail 'schema "wrong authorization schema"))
  (unless (equal? (hash-ref auth 'source #f) "owner")
    (fail 'authorization "authorization source must be owner"))
  (unless (equal? (hash-ref auth 'owner #f) "coinerd")
    (fail 'authorization "unexpected owner"))
  (unless (equal? (hash-ref auth 'manifest_sha256 #f) manifest-sha)
    (fail 'authorization "authorization is not bound to this manifest"))
  (for ([flag REQUIRED-FLAGS])
    (unless (eq? (hash-ref auth flag #f) #t)
      (fail 'authorization (format "authorization flag ~a is not granted" flag))))
  (define grant (hash-ref auth 'grant_unix #f))
  (define expiry (hash-ref auth 'expiry_unix #f))
  (unless (and (exact-integer? grant) (exact-integer? expiry) (= (- expiry grant) 86400))
    (fail 'authorization "authorization window must be exactly 24 hours"))
  (define now (inexact->exact (floor (/ ((current-v10311-clock)) 1000))))
  (unless (and (>= now grant) (< now expiry))
    (fail 'authorization-expired (format "now=~a window=~a..~a" now grant expiry)))
  (define impl-sha (hash-ref auth 'qualified_implementation_sha256 #f))
  (unless (and (string? impl-sha) ((current-v10311-ancestry-check) impl-sha (head-sha)))
    (fail 'lineage
          "qualified implementation SHA is not in HEAD lineage"
          (hasheq 'qualified-implementation-sha256 impl-sha)))
  (define net (hash-ref auth 'net_ceilings #f))
  (require-hash! net "net_ceilings")
  (for ([k CEILING-KEYS])
    (unless (and (real? (hash-ref net k -1))
                 (>= (hash-ref net k) (hash-ref (hash-ref manifest 'ceilings) k)))
      (fail 'authorization (format "net ceiling ~a is below manifest ceiling" k))))
  ;; Independent exact-head review must name this exact manifest and be byte-bound.
  (define review (hash-ref auth 'review #f))
  (require-hash! review "review")
  (unless (equal? (hash-ref review 'decision #f) "APPROVED")
    (fail 'review "independent review is not APPROVED"))
  (define review-text (file->string review-path))
  (unless (and (regexp-match? #px"Decision: APPROVED" review-text)
               (string-contains? review-text manifest-sha))
    (fail 'review "review text does not approve this exact manifest"))
  (unless (equal? (sha-of review-path) (hash-ref review 'review_sha256 #f))
    (fail 'review "review SHA-256 mismatch"))
  auth)

;; ------------------------------------------------------------
;; Runtime config derived from the immutable manifest
;; ------------------------------------------------------------

(define (workload-check task-name)
  (define exe (path->string (find-system-path 'exec-file)))
  (define script (path->string oracle-check-script))
  (make-goal-check #:command (format "~s ~s ~a" exe script (symbol->string task-name))
                   #:label (format "behavioral-oracle:~a" task-name)))

(define (gate-runtime task-id task-name)
  (hasheq 'enabled?
          #t
          'task-id
          task-id
          'scope
          (format "v10311::~a" task-id)
          'checks
          (list (workload-check task-name))
          'timeout
          60))

(define (v10311-manifest-limits ceilings
                                prior-states
                                started
                                started-ms
                                #:timing-version [timing-version 1])
  ;; `started` is the authorization wall clock. All deadline arithmetic and
  ;; campaign enforcement use one monotonic domain.
  (define used-tokens
    (for/sum ([s (in-list prior-states)])
             (define t (campaign-totals s))
             (+ (hash-ref t 'input-tokens) (hash-ref t 'output-tokens))))
  (define used-requests
    (for/sum ([s (in-list prior-states)]) (hash-ref (campaign-totals s) 'provider-quota)))
  (define used-model-ms
    (for/sum ([s (in-list prior-states)]) (attempt-model-time (hash-ref s 'attempts '()))))
  (hasheq 'per-run-tokens
          (hash-ref ceilings 'per_run_tokens)
          'per-run-requests
          (hash-ref ceilings 'per_run_requests)
          'total-tokens
          (hash-ref ceilings 'total_tokens)
          'total-requests
          (hash-ref ceilings 'physical_provider_requests)
          'cumulative-model-time-ms
          (hash-ref ceilings 'cumulative_model_time_ms)
          'total-elapsed-ms
          (hash-ref ceilings 'total_elapsed_ms)
          'elapsed-start-ms
          (inexact->exact (floor started-ms))
          'authorization-wall-start-ms
          started
          'prior-tokens
          used-tokens
          'prior-requests
          used-requests
          'prior-model-time-ms
          used-model-ms
          'input-tokens
          (hash-ref ceilings 'per_run_tokens)
          'output-tokens
          (hash-ref ceilings 'per_run_tokens)
          'provider-quota
          (hash-ref ceilings 'per_run_requests)
          'spend-usd
          #f
          'monetary-calculation?
          #f
          'retries
          0
          'arm-time-ms
          (if (= timing-version 2)
              (hash-ref ceilings 'per_arm_execution_deadline_ms)
              (hash-ref ceilings 'per_run_model_time_ms))
          'timing-version
          timing-version
          'per-run-model-time-ms
          (and (= timing-version 2) (hash-ref ceilings 'per_run_model_time_ms))
          'per-arm-execution-deadline-ms
          (and (= timing-version 2) (hash-ref ceilings 'per_arm_execution_deadline_ms))
          'campaign-time-ms
          (hash-ref ceilings 'total_elapsed_ms)
          ;; W15: the per-send output cap is an explicit reviewed ceiling.
          ;; It must NOT scale with per_run_tokens: the r8 revision raises the
          ;; per-run token ceiling to 150000 but freezes this cap at 3333.
          ;; Legacy manifests (r1-r7) did not carry the field; those runs used
          ;; the then-equivalent derived value of 100000/(2*15) = 3333.
          'per-send-output-tokens
          (or (hash-ref ceilings 'per_send_output_tokens #f) 3333)))

(define (make-v10311-cfg evidence-class
                         [ceilings #f]
                         #:tool-set [tool-set #f]
                         #:permission-config [permission-config #f]
                         #:timing-version [timing-version 1])
  ;; All ceilings used by the harness come from the reviewed manifest. The
  ;; defaults preserve historical r1-r7 fixture behavior when no manifest is
  ;; supplied (offline tests only).
  (define per-run (or (and ceilings (hash-ref ceilings 'per_run_tokens #f)) 100000))
  (define requests (or (and ceilings (hash-ref ceilings 'per_run_requests #f)) 15))
  ;; v1: wall-ms is the conflated per_run_model_time_ms (historical semantics).
  ;; v2: wall-ms is the separate per-arm execution deadline; the provider-attempt
  ;; model budget is enforced via current-campaign-provider-model-limit-ms.
  (define wall-ms
    (or (and ceilings
             (hash-ref ceilings
                       (if (= timing-version 2) 'per_arm_execution_deadline_ms 'per_run_model_time_ms)
                       #f))
        60000))
  (make-controlled-config
   #:authorized? #t
   #:evidence-class evidence-class
   #:identity (make-controlled-identity #:requested-provider MODEL
                                        #:effective-provider MODEL
                                        #:requested-model MODEL
                                        #:effective-model MODEL
                                        #:requested-reasoning "thinking=enabled;reasoning_effort=low"
                                        #:effective-reasoning "thinking=enabled;reasoning_effort=low")
   #:ceilings (make-controlled-ceilings #:input-tokens per-run
                                        #:output-tokens per-run
                                        #:provider-quota requests
                                        ;; Subscription-only D2: no price table and no
                                        ;; monetary calculation of any kind.
                                        #:spend-usd #f
                                        #:retries 0
                                        #:wall-ms wall-ms)
   ;; set-task-state is present in both arms so the only treatment is the
   ;; trusted completion-verification runtime, not tool availability.
   #:tool-set (or tool-set '("read" "edit" "write" "bash" "set-task-state"))
   #:permission-config permission-config))

;; ------------------------------------------------------------
;; Credentials and live authorization hash
;; ------------------------------------------------------------

(define (find-provider-config cfg)
  (define providers (hash-ref cfg 'providers #f))
  (unless (hash? providers)
    (fail 'config "q config has no providers"))
  (define matches
    (for/list ([(name p) (in-hash providers)]
               #:when (and (hash? p)
                           (equal? (hash-ref p 'base-url #f) ENDPOINT)
                           (equal? (hash-ref p 'default-model #f) MODEL)))
      p))
  (unless (= 1 (length matches))
    (fail 'config "expected exactly one matching provider config" (length matches)))
  (car matches))

(define (load-live-credential!)
  (define config-path (build-path (find-system-path 'home-dir) ".q" "config.json"))
  (define cfg (call-with-input-file config-path read-json))
  (define cred (lookup-credential MODEL (find-provider-config cfg) #:project-dir (current-directory)))
  (unless cred
    (fail 'credential "no subscription credential for the fixed backend"))
  ;; Kept only in the live authorization hash; never logged or written to a report.
  (credential-api-key cred))

(define (live-authorization manifest-sha api-key simulated?)
  (hasheq 'endpoint
          ENDPOINT
          'model
          MODEL
          'api-key
          api-key
          'thinking-field
          (hasheq 'type "enabled")
          'reasoning-effort-field
          "low"
          'manifest-sha256
          manifest-sha
          'simulation?
          (and simulated? #t)))

;; ------------------------------------------------------------
;; Workspace isolation and consumption
;; ------------------------------------------------------------

(define (absolute-root! root)
  (define p (path->complete-path root))
  (unless (absolute-path? p)
    (fail 'isolation "workspace root must be absolute"))
  (define repo (path->complete-path (current-directory)))
  (define repo-prefix (string->path (path->string repo)))
  (define in-repo?
    (let loop ([p p])
      (or (equal? p repo-prefix)
          (let ([parent (path-only p)]) (and parent (not (equal? parent p)) (loop parent))))))
  (when in-repo?
    (fail 'isolation "campaign root must be outside the checkout"))
  p)

(define (consume-once! path auth-sha manifest-sha now)
  (define marker
    (hasheq 'authorization_sha256
            auth-sha
            'manifest_sha256
            manifest-sha
            'consumed_utc
            (number->string now)
            'single_use
            #t))
  (call-with-output-file path (lambda (out) (write-json marker out)) #:exists 'error))

;; ------------------------------------------------------------
;; Main driver
;; ------------------------------------------------------------

;; Durable, secret-free failure evidence. Only allowlisted detail keys and a
;; classified refusal code are exported; free-form messages never reach disk.
;; Detail is not an envelope we can trust. Keep only bounded numeric
;; observations and enumerated clocks. In particular it need not be a hash,
;; immutable, or JSON-serializable. Never copy a claimed stage or payload.
(define (sanitize-controlled-detail detail)
  (for/hasheq ([(k v) (in-hash (if (hash? detail)
                                   detail
                                   (hasheq)))]
               #:when (case k
                        [(timeout-clock) (member v TIMEOUT-CLOCKS)]
                        [(timeout-phase) (member v TIMEOUT-PHASES)]
                        [(expected completed
                                   unresolved
                                   physical-requests
                                   settled-failures
                                   unsettled
                                   observed-input
                                   observed-output
                                   reported-input
                                   reported-output
                                   value
                                   ceiling
                                   local-rejections
                                   timeout-measured-ms
                                   timeout-ceiling-ms)
                         (or (not v) (and (exact-nonnegative-integer? v) (< v (expt 2 53))))]
                        [else #f]))
    (values k v)))

;; v1.03.11 W13: classify via structured exception types and allowlisted stage
;; tokens. Free-form messages are never exported to durable reports; in
;; particular a local message containing "incomplete" must never be mistaken
;; for a provider transport failure.
;; Mixed-failure attribution across paired arms. Durable rejection rows carry
;; the ledger arm that rejected them; a rejection in one arm is never evidence
;; about the other arm's failure. Only a same-arm generic fixture completion
;; error (or same-arm infra-failure? with zero settled physical failures) may
;; be attributed to local bounded admission exhaustion.
(define (classify-mixed-arm-failure pair-root
                                    ledger-arm
                                    failure-kind
                                    message
                                    #:settled-failures [settled-failures 0]
                                    #:infra-failure-code [infra-failure-code #f]
                                    #:independent-failure? [independent-failure? #f])
  (define rejections
    (with-handlers ([exn:fail? (lambda (_) '())])
      (campaign-admission-rejections (campaign-state pair-root))))
  (define arm
    (and ledger-arm
         (if (symbol? ledger-arm)
             (symbol->string ledger-arm)
             ledger-arm)))
  (define own
    (if arm
        (filter (lambda (r) (equal? arm (hash-ref r 'arm))) rejections)
        '()))
  (define arm-totals
    (with-handlers ([exn:fail? (lambda (_) (hasheq))])
      (if arm
          (campaign-totals (campaign-state pair-root) arm)
          (hasheq))))
  (define physical-settled (max settled-failures (hash-ref arm-totals 'settled-failures 0)))
  (define admission-caused?
    (and (pair? own)
         (zero? physical-settled)
         (not independent-failure?)
         (or (not infra-failure-code)
             (eq? infra-failure-code 'budget-exhaustion)
             (equal? infra-failure-code "budget-exhaustion"))
         (or (eq? failure-kind 'fixture) (eq? failure-kind 'infrastructure))
         (or (eq? failure-kind 'infrastructure)
             (regexp-match? #px"incomplete evidence|assembly coverage" (or message "")))))
  (hasheq 'classification
          (if admission-caused? 'budget-exhaustion failure-kind)
          'budget-exhaustion?
          admission-caused?
          'arm
          arm
          'pair-rejection-count
          (length rejections)
          'arm-rejection-count
          (length own)
          'settled-failures
          physical-settled))

(define (failure-stage e [ctx #f])
  (define m (exn-message e))
  (cond
    [(exn:fail:q-timeout? e) (transport-failure-stage e)]
    [(terminal-failure? e) "local-persistence"]
    [(exn:fail:controlled-run? e)
     (case (exn:fail:controlled-run-code e)
       [(authorization authorization-expired review credential lineage) "authorization"]
       [(isolation) "isolation"]
       [(accounting) "accounting"]
       [(identity) "identity"]
       [(budget-exhaustion) "budget-exhaustion"]
       [(infrastructure) "provider-network"]
       ;; A pair reconciliation failure can wrap a genuine settled transport
       ;; failure; classify from the authoritative ledger evidence rather than
       ;; the generic local reconciliation exception.
       [(adapter-reconciliation)
        (define detail (exn:fail:controlled-run-detail e))
        (define clock (and (hash? detail) (hash-ref detail 'timeout-clock #f)))
        (cond
          [clock
           (case clock
             [("per-run-model") "model-time-exhausted"]
             [("cumulative-model") "cumulative-model-time-exhausted"]
             [("campaign-elapsed") "campaign-elapsed-exhausted"]
             [else "execution-deadline-exhausted"])]
          [else
           (define cls (run-diagnostic-class e (or ctx (hasheq))))
           (if (member cls CONTINUABLE-CLASSES)
               (if (equal? cls "provider-network") "provider-network" "provider-response")
               "local-validation")])]
       [else "local-validation"])]
    [(regexp-match? #px"(?i:authorization|review|consume-once|single.use)" m) "authorization"]
    [else
     (define stage (transport-failure-stage e))
     (define cls (transport-diagnostic-class e))
     (cond
       [(string-prefix? stage "local-") stage]
       [(regexp-match? #px"(?i:isolation|simulated|rehearsal|endpoint)" m) "isolation"]
       [(regexp-match? #px"(?i:ceiling|budget|spend|usage|tokens|account|inactive or pending)" m)
        "accounting"]
       [(and (string=? cls "genuine-transport") (string-prefix? stage "network-")) "provider-network"]
       [(or (string=? cls "genuine-transport") (string=? cls "provider-timeout")) "provider-network"]
       [(or (string=? cls "provider-response")
            (string=? cls "provider-other")
            (string-prefix? stage "http-")
            (string-prefix? stage "provider-"))
        (if (string-prefix? stage "provider-network") "provider-network" "provider-response")]
       [else "unclassified"])]))

(define (failure-classification e ctx)
  (define controlled? (exn:fail:controlled-run? e))
  (define stage (failure-stage e ctx))
  (define key (and controlled? (exn:fail:controlled-run-code e)))
  (define code
    (cond
      [(not controlled?) stage]
      [(or (evidence-diagnostic-code? key)
           (memq key
                 '(terminal-invalid ceiling-provider-quota-exceeded
                                    ceiling-input-tokens-exceeded
                                    ceiling-output-tokens-exceeded
                                    ceiling-wall-ms-exceeded
                                    ceiling-retries-exceeded
                                    accounting
                                    identity
                                    infrastructure
                                    adapter-reconciliation
                                    assembly-coverage
                                    authorization
                                    authorization-expired
                                    backend-pin
                                    budget-exhaustion
                                    ceilings
                                    config
                                    credential
                                    evidence-policy
                                    isolation
                                    lineage
                                    review
                                    schedule
                                    schema
                                    treatment
                                    bad-config
                                    bad-evidence-class
                                    identity-incomplete
                                    invalid-ceiling
                                    ceilings-missing
                                    identity-override-detected
                                    authorization-required
                                    infra-failure
                                    identity-model-mismatch)))
       (symbol->string key)]
      [else "controlled-unknown"]))
  (define detail
    (sanitize-controlled-detail (if controlled?
                                    (exn:fail:controlled-run-detail e)
                                    (campaign-timeout-diagnostic e))))
  (hasheq 'code
          code
          'detail
          (hash-set* detail
                     'kind
                     (cond
                       [controlled? "controlled"]
                       [(exn:fail:q-timeout? e) "timeout"]
                       [(exn:fail:filesystem? e) "filesystem"]
                       [(exn:fail:contract? e) "contract"]
                       [else "exception"])
                     'failure-site
                     (symbol->string (campaign-failure-site e))
                     'stage
                     stage
                     'diagnostic-class
                     (run-diagnostic-class e ctx)
                     'diagnostic-origin
                     (transport-diagnostic-origin e)
                     'phase
                     (hash-ref ctx 'phase #f)
                     'stop-reason
                     (hash-ref ctx 'stop-reason #f)
                     'continuation
                     (hash-ref ctx 'continuation #f))))

;; W13: campaign.json is the authoritative ledger. Preserve settled rows even
;; when ledger.jsonl is absent or a later settlement is incomplete.
(define (safe-ledger-evidence ctx)
  (define root (hash-ref ctx 'ledger-root #f))
  (define p (and root (string->path root)))
  (define campaign-json (and p (build-path p "campaign.json")))
  (define ledger-jsonl (and p (build-path p "ledger.jsonl")))
  (if (and p
           (or (and campaign-json (file-exists? campaign-json))
               (and ledger-jsonl (file-exists? ledger-jsonl))))
      ;; Never promote unsealed or tampered JSON to redacted evidence.
      (with-handlers ([exn:fail? (lambda (_) (hasheq 'available? #t 'partial? #t 'rows '()))])
        (define state (campaign-state p))
        (hasheq 'available?
                #t
                'rows
                (jsonable (hash-ref state 'attempts '()))
                'totals
                (jsonable (campaign-totals state))))
      (hasheq 'available? #f 'rows '())))

(define (write-v10311-failure! #:out out-path
                               #:authorization-sha auth-sha
                               #:manifest-sha manifest-sha
                               #:consumption-record consumption-path
                               #:context ctx
                               #:exception e)
  (define consumption
    (if (and consumption-path (file-exists? consumption-path))
        (with-handlers ([exn:fail? (lambda (_) (hasheq))])
          (define marker (read-json-file consumption-path))
          (if (and (equal? (hash-ref marker 'authorization_sha256 #f) auth-sha)
                   (equal? (hash-ref marker 'manifest_sha256 #f) manifest-sha)
                   (eq? (hash-ref marker 'single_use #f) #t)
                   (string? (hash-ref marker 'consumed_utc #f))
                   (regexp-match? #px"^[0-9]{1,16}$" (hash-ref marker 'consumed_utc)))
              (hasheq 'authorization_sha256
                      auth-sha
                      'manifest_sha256
                      manifest-sha
                      'single_use
                      #t
                      'consumed_utc
                      (hash-ref marker 'consumed_utc))
              (hasheq)))
        (hasheq)))
  (define report
    (jsonable (hasheq 'schema
                      "q-v10311-failure-v1"
                      'status
                      "failed"
                      'manifest-sha256
                      manifest-sha
                      'authorization-sha256
                      auth-sha
                      'context
                      (jsonable (for/fold ([safe ctx])
                                          ([key '(ledger-root manifest-path
                                                              authorization-path
                                                              consumption-record)])
                                  (hash-remove safe key)))
                      'failure
                      (failure-classification e ctx)
                      'ledger
                      (safe-ledger-evidence ctx)
                      'consumption-record
                      consumption
                      'evidence-boundary
                      "redacted; no raw provider payload or credential")))
  (define target (or out-path (build-path (current-directory) "v10311-failure.json")))
  (define dir (or (path-only target) (current-directory)))
  (make-directory* dir)
  ;; v1.03.12 P1 (C5): serialize the redacted failure report once and copy
  ;; the exact bytes to the diagnostics snapshot; no divergent second encode.
  (define report-bytes (call-with-output-bytes (lambda (o) (write-json report o))))
  (define diag-target
    (build-path dir (string-append (path->string (file-name-from-path target)) ".diagnostics.json")))
  ;; Independent sinks: neither an unwritable destination nor a diagnostic
  ;; failure gets to replace the exception being reported.
  (for ([site '(failure-report diagnostics)]
        [dest (list target diag-target)])
    (with-handlers ([exn:fail? void])
      (at-campaign-site site
                        (lambda ()
                          (call-with-output-file dest
                                                 (lambda (o) (write-bytes report-bytes o))
                                                 #:exists 'truncate/replace)))))
  (void target))

;; Mutable diagnostic context used by the top-level failure handler. It is a
;; box so nested pair/run updates survive changes of continuation.
(define current-v10311-failure-context (make-parameter (box (hasheq))))

;; ------------------------------------------------------------
;; W13 pre-registered resilient execution policy
;; ------------------------------------------------------------
;; Isolated genuine transport failures are recorded as incomplete pairs and
;; the campaign continues to the next planned pair. There are never hidden
;; retries or replacement runs. Continuation is permitted only when every
;; safety condition is conclusive; otherwise the campaign stops fail-closed
;; with durable redacted evidence.
(define V10311-CONTINUATION-POLICY
  (hasheq 'mode
          "skip-isolated-transport-failure-continue-next-pair"
          'max-consecutive-transport-failures
          1
          'max-total-transport-failures
          2
          'no-retries
          #t
          'no-replacement-runs
          #t
          'require-conclusive-accounting
          #t
          'require-identity-clean
          #t
          'require-authorization-valid
          #t
          'require-isolation-intact
          #t
          'require-remaining-quota
          #t
          'stop-on-local-protocol-failure
          #t
          'stop-on-ambiguous-accounting
          #t
          'stop-on-systemic-infrastructure
          #t))

(define CONTINUABLE-STAGES '("provider-network" "provider-response" "provider-timeout"))

(define CONTINUABLE-CLASSES '("genuine-transport" "provider-timeout" "provider-response"))

;; Provider response alone is not proof of a transient failure. In
;; particular, no auth, quota, malformed request or unknown-status skip.
(define TRANSIENT-STAGES
  '("network-timeout" "network-peer-closed"
                      "network-io"
                      "provider-network"
                      "provider-timeout"
                      "http-server"
                      "provider-server"))

;; W15: a conclusively accounted per-run budget exhaustion is a distinct
;; experimental outcome. Independent scheduled pairs continue only while the
;; cumulative quota and every safety precondition remain conclusive; cumulative
;; exhaustion stops the campaign fail-closed. Never a retry or replacement.
(define BUDGET-EXHAUSTION-CONTINUATION-POLICY
  (hasheq 'mode
          "record-per-run-exhaustion-continue-independent-pairs"
          'require-conclusive-accounting
          #t
          'require-identity-clean
          #t
          'require-authorization-valid
          #t
          'require-isolation-intact
          #t
          'require-remaining-cumulative-quota
          #t
          'no-retries
          #t
          'no-replacement-runs
          #t))

(define (terminal-failure? e)
  (and (not (exn:fail:controlled-run? e))
       (not (exn:fail:q-timeout? e))
       (string-prefix? (symbol->string (campaign-failure-site e)) "terminal-")))

(define (run-diagnostic-class e ctx)
  (cond
    [(terminal-failure? e) "local-persistence"]
    [(and (exn:fail:controlled-run? e)
          (not (eq? (exn:fail:controlled-run-code e) 'adapter-reconciliation)))
     (case (exn:fail:controlled-run-code e)
       [(accounting) "local-accounting"]
       [(budget-exhaustion) "budget-exhaustion"]
       [(infrastructure) "genuine-transport"]
       [else "local-validation"])]
    [else (row-diagnostic-class e ctx)]))

(define (row-diagnostic-class e ctx)
  (define base
    (if (exn:fail:q-timeout? e)
        "local-timeout"
        (transport-diagnostic-class e)))
  (if (and (equal? base "unclassified") (exn:fail:controlled-run? e))
      (case (exn:fail:controlled-run-code e)
        [(infrastructure) "genuine-transport"]
        [(accounting) "local-accounting"]
        [(budget-exhaustion) "budget-exhaustion"]
        [else "local-validation"])
      (let ([rows (hash-ref ctx 'failed-rows '())])
        (or (for/first ([r (in-list rows)]
                        #:when (hash-ref r 'diagnostic-class #f))
              (hash-ref r 'diagnostic-class))
            base))))

(define (row-conclusively-settled? r)
  (or (hash-ref r 'actual #f)
      (and (hash-ref r 'identity-disposition #f)
           (hash-ref r 'failure-stage #f)
           (hash-ref r 'diagnostic-class #f))))

(define (conclusive-accounting? state)
  (define totals (campaign-totals state))
  (and (zero? (hash-ref totals 'unsettled))
       (for/and ([r (in-list (hash-ref state 'attempts '()))])
         (and (row-conclusively-settled? r) #t))
       #t))

(define (remaining-quota? states ceiling started-ms)
  (define totals (map campaign-totals states))
  (define used-tokens
    (for/sum ([t (in-list totals)])
             (+ (hash-ref t 'encumbered-input) (hash-ref t 'encumbered-output))))
  (define used-requests (for/sum ([t (in-list totals)]) (hash-ref t 'physical-requests)))
  (define used-model-ms
    (for/sum ([s (in-list states)]) (attempt-model-time (hash-ref s 'attempts '()))))
  (define elapsed (- (current-inexact-monotonic-milliseconds) started-ms))
  (and (< used-tokens (hash-ref ceiling 'total_tokens))
       (<= (+ used-requests 2) (hash-ref ceiling 'physical_provider_requests))
       (< used-model-ms (hash-ref ceiling 'cumulative_model_time_ms))
       (< elapsed (hash-ref ceiling 'total_elapsed_ms))))

;; Pure continuation decision for a conclusively accounted per-run exhaustion.
;; Every precondition is explicit so the offline rehearsal can assert exactly
;; what the live driver will do; cumulative quota is checked by the caller.
(define (budget-exhaustion-continuable? budget-exhaustion? conclusive? cumulative-quota?)
  (and budget-exhaustion?
       conclusive?
       cumulative-quota?
       (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'require-conclusive-accounting)
       (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'require-identity-clean)
       (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'require-authorization-valid)
       (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'require-isolation-intact)
       (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'require-remaining-cumulative-quota)))

(define (identity-clean? state model [simulated? #f])
  (and (for/and ([row (in-list (hash-ref state 'attempts '()))])
         (define s (hash-ref row 'serialized #f))
         (or (and (not s) #t)
             (and (equal? (hash-ref s 'model #f) model)
                  (or simulated?
                      (and (equal? (hash-ref s 'thinking #f) (hasheq 'type "enabled"))
                           (equal? (hash-ref s 'reasoning-effort #f) "low"))))))
       #t))

(define (write-checkpoint! pair-root data)
  (define target (build-path pair-root "pair-report.json"))
  (at-campaign-site 'pair-checkpoint
                    (lambda ()
                      (call-with-output-file target
                                             (lambda (o) (write-json (jsonable data) o))
                                             #:exists 'truncate/replace))))

(define (run-v10311-campaign/core #:manifest manifest-path
                                  #:authorization authorization-path
                                  #:review review-path
                                  #:workspace-root workspace-root
                                  #:consumption-record consumption-path
                                  #:out [out-path #f]
                                  #:simulated? [simulated? #f]
                                  #:rehearsal-endpoint [rehearsal-endpoint #f]
                                  #:repo-dir [repo-dir (current-directory)])
  (when (and rehearsal-endpoint (not simulated?))
    (fail 'isolation "rehearsal endpoint requires simulated mode"))
  (define-values (manifest-sha v2? manifest)
    (at-campaign-site 'preflight
                      (lambda ()
                        (define digest (sha-of manifest-path))
                        (define raw (read-json-file manifest-path))
                        (define v2? (equal? (hash-ref raw 'schema #f) V10313-MANIFEST-SCHEMA))
                        (values digest
                                v2?
                                (if v2?
                                    (validate-v10313-manifest! raw)
                                    (validate-v10311-manifest! raw))))))
  (define-values (auth-sha auth)
    (at-campaign-site 'authorization
                      (lambda ()
                        (values (sha-of authorization-path)
                                (validate-authorization! (read-json-file authorization-path)
                                                         manifest
                                                         manifest-sha
                                                         review-path)))))
  (define ceiling (hash-ref manifest 'ceilings))
  (define backend (hash-ref manifest 'backend))
  (define endpoint
    (cond
      [rehearsal-endpoint rehearsal-endpoint]
      [simulated? #f]
      [else (hash-ref backend 'endpoint)]))
  (define evidence-class (if simulated? 'deterministic-fixture 'controlled-real-model))
  (define api-key
    (if simulated?
        "loopback"
        (load-live-credential!)))
  (define root
    (at-campaign-site 'isolation
                      (lambda ()
                        (define path (absolute-root! workspace-root))
                        (make-directory* path)
                        (file-or-directory-permissions path #o700)
                        path)))

  ;; Non-consuming prerequisites are complete. Only now consume the marker.
  (define now (inexact->exact (floor (/ ((current-v10311-clock)) 1000))))
  (at-campaign-site 'authorization
                    (lambda () (consume-once! consumption-path auth-sha manifest-sha now)))

  (define runs (hash-ref manifest 'runs))
  (define run-count (length runs))
  (define pairs
    (group-by (lambda (r) (hash-ref r 'workspace_key))
              (sort runs < #:key (lambda (r) (hash-ref r 'seq)))))
  (define started ((current-v10311-clock)))
  (define started-ms ((current-campaign-monotonic-ms)))
  (define prior-states '())
  (define pair-reports '())
  (define skipped-reports '())
  (define transport-failure-count 0)
  (define consecutive-transport-failures 0)
  (define budget-exhaustion-count 0)
  (define research-metrics-box (box '()))

  ;; Progress and per-pair checkpoints live inside the existing pair roots so
  ;; campaign-root isolation inventory remains exactly the 9 pair workspaces.
  (define (persist-progress!)
    (at-campaign-site 'progress write-progress!))
  (define (write-progress!)
    (define progress-path
      (build-path root (hash-ref (first (first pairs)) 'workspace_key) "campaign-progress.json"))
    (call-with-output-file progress-path
                           (lambda (o)
                             (write-json (jsonable (hasheq 'complete-pairs
                                                           (length pair-reports)
                                                           'incomplete-pairs
                                                           (length skipped-reports)
                                                           'transport-failure-count
                                                           transport-failure-count
                                                           'budget-exhaustion-count
                                                           budget-exhaustion-count
                                                           'continuation-policy
                                                           V10311-CONTINUATION-POLICY
                                                           'pairs
                                                           (append (reverse pair-reports)
                                                                   (reverse skipped-reports))))
                                         o))
                           #:exists 'truncate/replace)
    (void))

  ;; A rehearsal must not enter the live wire path even with a valid-looking
  ;; authorization hash; only a live campaign binds one. The rehearsal uses a
  ;; loopback endpoint but still runs every message through the production
  ;; controlled provider, streaming adapter and ledger.
  (for ([pair (in-list pairs)]
        [pair-index (in-naturals 1)])
    ;; First desired arm is ledger B, second is ledger T. The runtime gate is
    ;; bound per ledger arm from the immutable schedule (counterbalanced).
    (define ledger-arms
      (if (= (length pair) 2)
          '(B T)
          '(B)))
    (define gate-runtimes
      (if v2?
          (v10313-gate-runtimes ledger-arms
                                (hash-ref (first pair) 'workspace_key)
                                (hash-ref (first pair) 'workload))
          (for/hash ([a (in-list ledger-arms)]
                     [r (in-list pair)])
            (values a
                    (and (equal? (hash-ref r 'arm) "ON")
                         (gate-runtime (hash-ref r 'workspace_key)
                                       (string->symbol (hash-ref r 'workload))))))))
    (define workload (hash-ref (first pair) 'workload))
    (define arm-parameterize (and v2? (v10313-arm-parameterize pair workload)))
    (define pair-root (build-path root (hash-ref (first pair) 'workspace_key)))

    (define pair-context
      (hasheq 'pair
              (hash-ref (first pair) 'workspace_key)
              'workload
              (hash-ref (first pair) 'workload)
              'ledger-arms
              ledger-arms
              'ledger-root
              (path->string pair-root)
              'prior-runs
              (length prior-states)
              'phase
              "pair-start"))
    (set-box! (current-v10311-failure-context) pair-context)
    (at-campaign-site 'sandbox-setup
                      (lambda ()
                        (make-directory* pair-root)
                        (file-or-directory-permissions pair-root #o700)
                        (initialize-campaign! pair-root)))
    (define pair-description
      (map (lambda (r a)
             (hasheq 'workload
                     (hash-ref r 'workload)
                     'replicate
                     (hash-ref r 'replicate)
                     'arm
                     (hash-ref r 'arm)
                     'ledger-arm
                     (symbol->string a)))
           pair
           ledger-arms))

    ;; Durable arm-attributed rejection rows from signed campaign state are the
    ;; authority; never a shared pair-level ambient box (which contaminated the
    ;; second arm in sealed r15 RECOVERY-R2), and never a pair-wide rejection
    ;; count that could mask an independent failure in the other arm.
    ;; Reconciliation already counts durable rejections. An additional
    ;; assembly mismatch is an independent defect, never isolated exhaustion.
    (define settlement-failure (box #f))
    (define record-failure (box #f))
    (define arm-timing (hasheq))
    (define (arm-finish arm snapshot)
      (set! arm-timing (hash-set arm-timing arm snapshot))
      (define ctx (current-v10311-failure-context))
      (set-box! ctx (hash-set (unbox ctx) 'arm-timing arm-timing)))
    (define (arm-start arm)
      (set-box! record-failure #f)
      (set-box! (current-v10311-failure-context)
                (hash-set* pair-context 'phase "run" 'ledger-arm (symbol->string arm))))
    (define outcome
      (with-handlers ([exn:fail? (lambda (e)
                                   (define primary
                                     (or (unbox settlement-failure) (unbox record-failure) e))
                                   (unless (eq? primary e)
                                     (define ctx (current-v10311-failure-context))
                                     (set-box! ctx
                                               (hash-set (unbox ctx)
                                                         'secondary-site
                                                         (symbol->string (campaign-failure-site e)))))
                                   (list 'failed primary))])
        (define pair-result
          (parameterize ([current-settlement-failure settlement-failure]
                         [current-record-failure record-failure]
                         [current-live-authorization
                          (and (not simulated?) (live-authorization manifest-sha api-key #f))]
                         [current-campaign-limits
                          (if (or (not simulated?) v2?)
                              (v10311-manifest-limits ceiling
                                                      prior-states
                                                      started
                                                      started-ms
                                                      #:timing-version
                                                      (hash-ref manifest 'timing_version 1))
                              (current-campaign-limits))]
                         [current-typed-timeout? (= (hash-ref manifest 'timing_version 1) 2)]
                         [current-campaign-provider-model-limit-ms
                          (and (= (hash-ref manifest 'timing_version 1) 2)
                               (hash-ref ceiling 'per_run_model_time_ms #f))]
                         [current-campaign-monotonic-ms (current-campaign-monotonic-ms)]
                         [current-monetary-accounting? #f])
            (call-with-offline-pair
             pair-root
             'task
             (lambda (ledger-arm run-cfg make-producer)
               (define task
                 (behavioral-coding-task (string->symbol (hash-ref (first pair) 'workload))))
               (define schedule-arm
                 (hash-ref (first (filter (lambda (e)
                                            (equal? (hash-ref e 'order)
                                                    (if (symbol? ledger-arm)
                                                        (symbol->string ledger-arm)
                                                        ledger-arm)))
                                          pair))
                           'arm))
               (parameterize ([current-coding-price-table #f]
                              [current-request-child-scripts (hasheq)]
                              ;; Sole OFF/ON treatment: completion-verification runtime. Every
                              ;; other producer setting is identical in both arms.
                              [current-mission-config-extras v10311-held-constant-extras])
                 (define rec
                   (run-controlled-coding-task task
                                               0
                                               run-cfg
                                               (make-producer void)
                                               #:repo-dir repo-dir))
                 (define condensed-base
                   (hasheq 'task
                           (symbol->string (coding-task-id task))
                           'treatment-arm
                           schedule-arm
                           'verified
                           (hash-ref rec 'verified-completion? #f)
                           'economy
                           (jsonable (hash-ref rec 'economy (hasheq)))
                           'recovery-status
                           (hash-ref rec 'recovery-status)
                           'terminal-outcome
                           (let ([o (hash-ref rec 'terminal-outcome #f)])
                             (if (symbol? o)
                                 (symbol->string o)
                                 o))
                           'recovery-success?
                           (and (hash-ref rec 'recovery-success? #f) #t)
                           'verification-attempts
                           (hash-ref rec 'verification-attempts 0)
                           'completion-verification
                           (hash-ref rec 'completion-verification #f)
                           'completion-gate-telemetry
                           (hash-ref rec 'completion-gate-telemetry '())
                           'completion-claim
                           (hash-ref rec 'completion-claim #f)
                           'infra-failure?
                           (and (hash-ref rec 'infra-failure? #f) #t)
                           'infra-failure-code
                           (hash-ref rec 'infra-failure-code #f)))
                 (define condensed
                   (if (not v2?)
                       condensed-base
                       (let* ([state (campaign-state pair-root)]
                              [arm-name (symbol->string ledger-arm)]
                              [totals (campaign-totals state arm-name)]
                              [actuals (filter values
                                               (map (lambda (r)
                                                      (and (equal? arm-name (hash-ref r 'arm))
                                                           (hash-ref r 'actual #f)))
                                                    (hash-ref state 'attempts '())))])
                         (hash-set* condensed-base
                                    'treatment
                                    V10313-TREATMENT
                                    'provider-tool-surface
                                    (reverse (unbox (current-provider-tool-surface-log)))
                                    'observed-input
                                    (hash-ref totals 'observed-input 0)
                                    'observed-output
                                    (hash-ref totals 'observed-output 0)
                                    'physical-requests
                                    (hash-ref totals 'physical-requests 0)
                                    'first-request-input
                                    (if (pair? actuals)
                                        (car (first actuals))
                                        0)
                                    'mean-input-per-request
                                    (if (pair? actuals)
                                        (round (/ (for/sum ([a (in-list actuals)]) (car a))
                                                  (length actuals)))
                                        0)))))
                 (if endpoint
                     (let ([extras (live-reconciliation-extras pair-root ledger-arm)])
                       (hash-set* condensed
                                  'completed-streams
                                  (hash-ref extras 'completed-streams)
                                  'observed-input
                                  (hash-ref extras 'observed-input)
                                  'observed-output
                                  (hash-ref extras 'observed-output)
                                  'physical-requests
                                  (hash-ref extras 'physical-requests)
                                  'settled-failures
                                  (hash-ref extras 'settled-failures)
                                  'unsettled
                                  (hash-ref extras 'unsettled)))
                     condensed)))
             #:endpoint endpoint
             #:arms ledger-arms
             #:settings (and (not simulated?) (v10311-verify-settings backend))
             #:evidence-class evidence-class
             #:config (make-v10311-cfg evidence-class
                                       ceiling
                                       #:timing-version (hash-ref manifest 'timing_version 1)
                                       #:tool-set (and v2? (v10313-tool-set workload))
                                       #:permission-config
                                       (and v2? (v10313-permission-config workload)))
             #:gate-runtimes gate-runtimes
             #:arm-start arm-start
             #:arm-finish arm-finish
             #:arm-parameterize arm-parameterize)))
        (set-box! record-failure #f)
        (when (unbox settlement-failure)
          (raise (unbox settlement-failure)))
        ;; Mixed-failure precedence: inspect both arms before attributing the
        ;; pair to bounded admission exhaustion. A locally rejected request
        ;; on one arm must never mask an independent infrastructure,
        ;; protocol, accounting or evidence failure in the other arm,
        ;; regardless of arm order.
        (define arm-classifications
          (for/list ([rec (in-list (hash-ref pair-result 'records))]
                     #:when (hash-ref rec 'infra-failure? #f))
            (classify-mixed-arm-failure pair-root
                                        (hash-ref rec 'arm #f)
                                        'infrastructure
                                        "infrastructure failure"
                                        #:infra-failure-code (hash-ref rec 'infra-failure-code #f))))
        (define independent
          (for/first ([c (in-list arm-classifications)]
                      #:unless (hash-ref c 'budget-exhaustion?))
            c))
        (define admission
          (for/first ([c (in-list arm-classifications)]
                      #:when (hash-ref c 'budget-exhaustion?))
            c))
        ;; Record-level exhaustion must take the same checkpoint and safety
        ;; path as an exception. Never promote an independent record failure
        ;; to a continuable transport exception.
        (define failure (or independent admission))
        (when failure
          (set-box!
           (current-v10311-failure-context)
           (hash-set (unbox (current-v10311-failure-context)) 'ledger-arm (hash-ref failure 'arm))))
        (cond
          [independent (list 'independent)]
          [admission
           (fail 'budget-exhaustion
                 "controlled run exhausted its admission bound"
                 (hasheq 'local-rejections (hash-ref admission 'arm-rejection-count)))]
          [else (list 'ok pair-result)])))

    (when (eq? (car outcome) 'independent)
      (set-box! (current-v10311-failure-context)
                (hash-set* (unbox (current-v10311-failure-context))
                           'stop-reason
                           "non-transport-or-identity-failure"
                           'continuation
                           "stop"))
      (fail 'infrastructure "controlled run reported an infrastructure failure"))

    (if (eq? (car outcome) 'ok)
        (let* ([pair-result (cadr outcome)]
               [state (campaign-state pair-root)]
               [totals (campaign-totals state)])
          (unless (or (zero? (hash-ref totals 'unresolved)) (conclusive-accounting? state))
            (fail 'accounting "unresolved or ambiguous accounting rows"))
          (when (and (not simulated?) (not (identity-clean? state MODEL)))
            (fail 'identity "outbound serialized identity mismatch"))
          (set! prior-states (cons state prior-states))
          (set! consecutive-transport-failures 0)
          (define report
            (hasheq 'status
                    "complete"
                    'workspace-key
                    (hash-ref (first pair) 'workspace_key)
                    'runs
                    pair-description
                    'arm-timing
                    arm-timing
                    'e3-evidence
                    (and v2? (pair-evidence state ledger-arms))
                    'evidence-class
                    (hash-ref pair-result 'evidence-class)
                    'totals
                    totals))
          (define pair-metrics (research-metrics-from-records (hash-ref pair-result 'records)))
          (set-box! research-metrics-box (cons pair-metrics (unbox research-metrics-box)))
          (set! pair-reports (cons (hash-set report 'research-metrics pair-metrics) pair-reports))
          (write-checkpoint! pair-root report)
          (persist-progress!))
        (let* ([e (cadr outcome)]
               [ctx (unbox (current-v10311-failure-context))]
               [failed-state (with-handlers ([exn:fail? (lambda (_) #f)])
                               (campaign-state pair-root))]
               ;; Arm-attributed diagnostic rows: an earlier arm's admission
               ;; rejection or failed attempt must never dictate the
               ;; failing arm's diagnostic class or failure stage.
               [failed-rows (if failed-state
                                (filter (lambda (r)
                                          (equal? (hash-ref ctx 'ledger-arm #f) (hash-ref r 'arm #f)))
                                        (hash-ref failed-state 'attempts '()))
                                '())]
               [ctx (hash-set ctx 'failed-rows failed-rows)]
               [stage (failure-stage e ctx)]
               [cls (run-diagnostic-class e ctx)]
               [origin (transport-diagnostic-origin e)]
               [conclusive? (and failed-state (conclusive-accounting? failed-state))]
               ;; A throw from T bypasses the normal both-record scan. Require
               ;; an isolated outcome across the entire pair, not just T.
               [arm-name (hash-ref ctx 'ledger-arm #f)]
               [sibling (and failed-state
                             (hash-ref failed-state (if (equal? arm-name "B") 'T 'B) #f))]
               [sibling-clean? (and (member arm-name '("B" "T"))
                                    (or sibling (equal? arm-name "B"))
                                    (not (and sibling (hash-ref sibling 'infra-failure? #t))))]
               [rejections (if failed-state
                               (campaign-admission-rejections failed-state)
                               '())]
               [physical-failures (if failed-state
                                      (filter (lambda (r) (not (hash-ref r 'actual #f)))
                                              (hash-ref failed-state 'attempts))
                                      '())]
               [cumulative-rejection? (for/or ([r rejections])
                                        (equal? (hash-ref r 'governing-bound #f) "cumulative"))]
               [budget-exhaustion? (and sibling-clean?
                                        (null? physical-failures)
                                        (exn:fail:controlled-run? e)
                                        (eq? (exn:fail:controlled-run-code e) 'budget-exhaustion)
                                        (equal? cls "budget-exhaustion")
                                        failed-state
                                        (pair? rejections)
                                        (for/and ([r rejections])
                                          (and (equal? arm-name (hash-ref r 'arm))
                                               (equal? (hash-ref r 'governing-bound #f) "per-run"))))]
               [isolated-transport?
                (and sibling-clean?
                     (null? rejections)
                     (= (length physical-failures) 1)
                     (member stage CONTINUABLE-STAGES)
                     (member cls CONTINUABLE-CLASSES)
                     conclusive?
                     (or (eq? (campaign-failure-site e) 'provider-attempt)
                         (and (eq? (campaign-failure-site e) 'reconciliation)
                              (exn:fail:controlled-run? e)
                              (eq? (exn:fail:controlled-run-code e) 'adapter-reconciliation)))
                     (for/or ([r (in-list failed-rows)])
                       (and (not (hash-ref r 'actual #f))
                            (member (hash-ref r 'failure-stage #f) TRANSIENT-STAGES)
                            (equal? (hash-ref r 'diagnostic-class #f) cls))))]
               [more-pairs? (< pair-index (length pairs))]
               [states-for-quota (if failed-state
                                     (cons failed-state prior-states)
                                     prior-states)]
               [cumulative-quota? (remaining-quota? states-for-quota ceiling started-ms)]
               [safety-preconditions?
                (and (not (unbox settlement-failure))
                     (not (hash-has-key? ctx 'secondary-site))
                     (for/and ([s (in-list prior-states)])
                       (conclusive-accounting? s))
                     (if failed-state
                         (identity-clean? failed-state MODEL simulated?)
                         #f)
                     cumulative-quota?
                     (with-handlers ([exn:fail? (lambda (_) #f)])
                       (validate-authorization! (read-json-file authorization-path)
                                                manifest
                                                manifest-sha
                                                review-path)
                       (equal? root (absolute-root! root))))]
               [budget-continuable?
                (budget-exhaustion-continuable? budget-exhaustion? conclusive? cumulative-quota?)]
               [continuable? (and more-pairs?
                                  safety-preconditions?
                                  (or (and isolated-transport?
                                           (<= (+ consecutive-transport-failures 1)
                                               (hash-ref V10311-CONTINUATION-POLICY
                                                         'max-consecutive-transport-failures))
                                           (<= (+ transport-failure-count 1)
                                               (hash-ref V10311-CONTINUATION-POLICY
                                                         'max-total-transport-failures)))
                                      budget-continuable?))]
               [stop-reason (cond
                              [continuable? #f]
                              [(not conclusive?) "ambiguous-accounting"]
                              [(or (and cumulative-rejection? (equal? cls "budget-exhaustion"))
                                   (and budget-exhaustion? (not cumulative-quota?)))
                               "cumulative-exhaustion"]
                              [(equal? cls "budget-exhaustion") "predictable-budget-exhaustion"]
                              [(not isolated-transport?)
                               (if (string-prefix? stage "local-")
                                   "local-protocol-failure"
                                   "non-transport-or-identity-failure")]
                              [(not more-pairs?) "no-remaining-pairs"]
                              [(> (+ consecutive-transport-failures 1)
                                  (hash-ref V10311-CONTINUATION-POLICY
                                            'max-consecutive-transport-failures))
                               "systemic-infrastructure"]
                              [else "safety-precondition-unconclusive"])])
          (when isolated-transport?
            (set! transport-failure-count (add1 transport-failure-count))
            (set! consecutive-transport-failures (add1 consecutive-transport-failures)))
          (when budget-exhaustion?
            (set! budget-exhaustion-count (add1 budget-exhaustion-count)))
          (set-box! (current-v10311-failure-context)
                    (hash-set* (unbox (current-v10311-failure-context))
                               'diagnostic-class
                               cls
                               'diagnostic-origin
                               origin
                               'stop-reason
                               stop-reason
                               'continuation
                               (if continuable? "continue" "stop")
                               'settlement-unavailable?
                               (and (unbox settlement-failure) #t)
                               'failed-rows
                               failed-rows))
          (define skipped
            ;; Preserve a durable sibling (including its final diagnostics)
            ;; without counting the interrupted pair as a comparison.
            (hasheq 'e3-evidence
                    (and v2?
                         failed-state
                         (pair-evidence failed-state
                                        (filter (lambda (a) (hash-has-key? failed-state a))
                                                ledger-arms)))
                    'arm-timing
                    arm-timing
                    'secondary-site
                    (hash-ref ctx 'secondary-site #f)
                    'status
                    "incomplete"
                    'workspace-key
                    (hash-ref (first pair) 'workspace_key)
                    'runs
                    pair-description
                    'failure-site
                    (symbol->string (campaign-failure-site e))
                    'failure-stage
                    stage
                    'diagnostic-class
                    cls
                    'diagnostic-origin
                    origin
                    'accounting-conclusive?
                    conclusive?
                    'outcome
                    (if budget-exhaustion? "per-run-budget-exhaustion" "incomplete")
                    'stop-reason
                    stop-reason
                    'failure-phase
                    (and failed-state (hash-ref failed-state 'phase #f))
                    ;; Durable redacted admission-rejection rows carry the exact
                    ;; serialized size, remaining bound, arm and offset-ms.
                    'admission-rejections
                    (and failed-state (campaign-admission-rejections failed-state))
                    'totals
                    (and failed-state (campaign-totals failed-state))))
          (set! skipped-reports (cons skipped skipped-reports))
          (with-handlers ([exn:fail?
                           (lambda (secondary)
                             (set-box! (current-v10311-failure-context)
                                       (hash-set* (unbox (current-v10311-failure-context))
                                                  'reporting-failure-site
                                                  (symbol->string (campaign-failure-site secondary))
                                                  'continuation
                                                  "stop"
                                                  'stop-reason
                                                  "checkpoint-unavailable"))
                             (raise e))])
            (write-checkpoint! pair-root skipped)
            (persist-progress!))
          (unless continuable?
            (raise e))
          (when failed-state
            (set! prior-states (cons failed-state prior-states))))))

  (define elapsed (- (current-inexact-monotonic-milliseconds) started-ms))
  (define complete-pairs (length pair-reports))
  (define incomplete-pairs (length skipped-reports))
  (define accounting-integrity
    (for/and ([s (in-list prior-states)])
      (conclusive-accounting? s)))
  (define report
    (hasheq
     'status
     (if (zero? incomplete-pairs) "completed" "partial")
     'evidence-class
     (symbol->string evidence-class)
     'controlled-real-model-result
     (if (zero? incomplete-pairs) "complete" "insufficient")
     'manifest-sha256
     manifest-sha
     'authorization-sha256
     auth-sha
     'run-count
     run-count
     'runs
     (append (reverse pair-reports) (reverse skipped-reports))
     'summary
     (hasheq
      'complete-pairs
      complete-pairs
      'incomplete-pairs
      incomplete-pairs
      'total-pairs
      (length pairs)
      'completed-runs
      (* 2 complete-pairs)
      'skipped-runs
      (* 2 incomplete-pairs)
      'transport-failure-count
      transport-failure-count
      'budget-exhaustion-count
      budget-exhaustion-count
      'research-metrics
      (aggregate-research-metrics (unbox research-metrics-box) complete-pairs incomplete-pairs)
      'attrition
      (exact->inexact (/ incomplete-pairs (length pairs)))
      'uncertainty
      (if (zero? incomplete-pairs)
          "complete-pair comparison; no statistical significance claimed"
          "incomplete pairs and skipped runs are reported separately; no imputation or replacement")
      'reporting-bias-control
      "observed measured usage only; reservations and encumbrance never counted as usage")
     'research-metrics
     (aggregate-research-metrics (unbox research-metrics-box) complete-pairs incomplete-pairs)
     'continuation-policy
     V10311-CONTINUATION-POLICY
     'budget-exhaustion-continuation-policy
     BUDGET-EXHAUSTION-CONTINUATION-POLICY
     'ceilings
     ceiling
     'elapsed-ms
     elapsed
     'accounting-integrity
     accounting-integrity
     'combine-with-original
     #f
     'limitations
     (if simulated?
         "offline deterministic rehearsal; no provider consumption"
         "paired single-model campaign; no statistical significance claimed")))
  (define report*
    (if v2?
        (hash-set* report
                   'schema
                   V10313-MANIFEST-SCHEMA
                   'treatment
                   V10313-TREATMENT
                   'pair-count
                   (length pairs)
                   'timing-version
                   (hash-ref manifest 'timing_version 1)
                   'e3-attribution
                   (v10313-e3-attribution (append (reverse pair-reports) (reverse skipped-reports))
                                          (append* (for/list ([p (in-list (reverse pair-reports))])
                                                     (hash-ref (hash-ref p 'e3-evidence)
                                                               'surface-log)))
                                          #:evidence-class evidence-class)
                   'evaluation-rules
                   pre-registered-evaluation-rules)
        report))
  (when out-path
    (at-campaign-site 'report
                      (lambda ()
                        (call-with-output-file out-path
                                               (lambda (out) (write-json report* out))
                                               #:exists 'truncate/replace))))
  report*)

;; Public entry point: every refusal produces durable redacted evidence before
;; the exception propagates. The campaign record is never silently lost.
;; v1.03.11 W16: research metrics are derived only from durable, redacted
;; evidence already present in each run record. Counts are bounded and never
;; include raw arguments, messages, paths, or model text.
(define (run-v10311-campaign! #:manifest manifest-path
                              #:authorization authorization-path
                              #:review review-path
                              #:workspace-root workspace-root
                              #:consumption-record consumption-path
                              #:out [out-path #f]
                              #:simulated? [simulated? #f]
                              #:rehearsal-endpoint [rehearsal-endpoint #f]
                              #:repo-dir [repo-dir (current-directory)])
  (define context-box
    (box (hasheq 'phase
                 "init"
                 'manifest-path
                 (path->string manifest-path)
                 'authorization-path
                 (path->string authorization-path)
                 'consumption-record
                 (path->string consumption-path)
                 'simulated?
                 simulated?)))
  ;; The handler runs in the parameterization of with-handlers, not the
  ;; one inside its body. Cover recovery, classification and both exports.
  (parameterize ([current-v10311-failure-context context-box]
                 [current-monetary-accounting? #f]
                 [current-coding-price-table #f])
    (define (safe-sha path)
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (and (file-exists? path) (sha-of path))))
    (define (report-and-raise e)
      (with-handlers ([exn:fail? void])
        (write-v10311-failure! #:out out-path
                               #:manifest-sha (safe-sha manifest-path)
                               #:authorization-sha (safe-sha authorization-path)
                               #:consumption-record consumption-path
                               #:context (unbox context-box)
                               #:exception e))
      (raise e))
    (with-handlers ([exn:fail? report-and-raise])
      (run-v10311-campaign/core #:manifest manifest-path
                                #:authorization authorization-path
                                #:review review-path
                                #:workspace-root workspace-root
                                #:consumption-record consumption-path
                                #:out out-path
                                #:simulated? simulated?
                                #:rehearsal-endpoint rehearsal-endpoint
                                #:repo-dir repo-dir))))

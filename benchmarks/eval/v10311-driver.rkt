#lang racket/base

;; benchmarks/eval/v10311-driver.rkt — v1.03.11 D2 campaign driver.
;;
;; THIN driver: it owns only the v1.03.11 manifest/authorization/review gates,
;; the 18-run OFF/ON schedule, workspace isolation and the final report. All
;; transport, strict token/request accounting, controlled-run authorization,
;; evaluation workloads and behavioral oracles are reused unchanged from the
;; existing campaign infrastructure. No new platform or verifier is introduced.

(require json
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  current-completion-verification-runtime)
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
                  campaign-totals
                  current-live-authorization
                  current-campaign-limits
                  current-campaign-monotonic-ms)
         "controlled-campaign.rkt"
         "../mission/provider.rkt"
         (only-in "../mission/runner.rkt" current-mission-config-extras))

(provide run-v10311-campaign!
         validate-v10311-manifest!
         v10311-manifest-limits
         current-v10311-clock
         current-v10311-head
         current-v10311-ancestry-check
         live-reconciliation-extras
         v10311-verify-settings
         make-v10311-cfg)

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
    (unless (and (string? (hash-ref r 'workspace_key #f))
                 (non-empty-string? (hash-ref r 'workspace_key)))
      (fail 'schedule "workspace_key must be a non-empty string" i)))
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
    (fail 'lineage "qualified implementation SHA is not in HEAD lineage" impl-sha))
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

(define (v10311-manifest-limits ceilings prior-states started started-ms)
  ;; `started` is the authorization wall clock. All deadline arithmetic and
  ;; campaign enforcement use one monotonic domain.
  (define used-tokens
    (for/sum ([s (in-list prior-states)])
             (define t (campaign-totals s))
             (+ (hash-ref t 'input-tokens) (hash-ref t 'output-tokens))))
  (define used-requests
    (for/sum ([s (in-list prior-states)]) (hash-ref (campaign-totals s) 'provider-quota)))
  (define used-model-ms
    (for/sum ([s (in-list prior-states)])
             (for/sum ([row (in-list (hash-ref s 'attempts '()))])
                      (define a (hash-ref row 'start-ms #f))
                      (define b (hash-ref row 'end-ms #f))
                      (if (and (integer? a) (integer? b) (>= b a))
                          (- b a)
                          0))))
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
          (hash-ref ceilings 'per_run_model_time_ms)
          'campaign-time-ms
          (hash-ref ceilings 'total_elapsed_ms)
          ;; Derive the per-send output cap from the reviewed manifest's
          ;; per-run token and request ceilings, leaving headroom for both
          ;; input and multiple sequential sends within one arm.
          'per-send-output-tokens
          (max 1024
               (quotient (hash-ref ceilings 'per_run_tokens)
                         (* 2 (hash-ref ceilings 'per_run_requests))))))

(define (make-v10311-cfg evidence-class)
  (make-controlled-config
   #:authorized? #t
   #:evidence-class evidence-class
   #:identity (make-controlled-identity #:requested-provider MODEL
                                        #:effective-provider MODEL
                                        #:requested-model MODEL
                                        #:effective-model MODEL
                                        #:requested-reasoning "thinking=enabled;reasoning_effort=low"
                                        #:effective-reasoning "thinking=enabled;reasoning_effort=low")
   #:ceilings (make-controlled-ceilings #:input-tokens 100000
                                        #:output-tokens 100000
                                        #:provider-quota 15
                                        ;; Subscription-only D2: no price table and no
                                        ;; monetary calculation of any kind.
                                        #:spend-usd #f
                                        #:retries 0
                                        #:wall-ms 60000)
   ;; set-task-state is present in both arms so the only treatment is the
   ;; trusted completion-verification runtime, not tool availability.
   #:tool-set '("read" "edit" "write" "bash" "set-task-state")))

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
(define failure-detail-keys
  '(expected completed
             unresolved
             physical-requests
             settled-failures
             unsettled
             observed-input
             observed-output
             reported-input
             reported-output
             kind
             value
             ceiling
             field
             stage
             pair
             workload
             ledger-arms
             phase))

(define (sanitize-controlled-detail detail)
  (if (hash? detail)
      (for/hasheq ([(k v) (in-hash detail)]
                   #:when (memq k failure-detail-keys))
        (values k (jsonable v)))
      (hasheq)))

;; Classify plain exceptions without exporting their free-form messages. The
;; message is inspected only to choose a closed set of stage codes.
(define (failure-stage e)
  (define m (exn-message e))
  (cond
    [(regexp-match? #px"(?i:authorization|review|consume-once|single.use)" m) "authorization"]
    [(regexp-match? #px"(?i:adapter.reconciliation|reconciliation)" m) "adapter-reconciliation"]
    [(regexp-match? #px"(?i:stream|network|timeout|malformed|incomplete|unexpected tool)" m)
     "provider-network"]
    [(regexp-match? #px"(?i:ceiling|budget|spend|usage|tokens|account|inactive or pending)" m)
     "accounting"]
    [(regexp-match? #px"(?i:isolation|simulated|rehearsal|endpoint)" m) "isolation"]
    [else "unclassified"]))

(define (failure-classification e ctx)
  (if (exn:fail:controlled-run? e)
      (hasheq 'code
              (symbol->string (exn:fail:controlled-run-code e))
              'detail
              (sanitize-controlled-detail (exn:fail:controlled-run-detail e)))
      (hasheq 'code
              (failure-stage e)
              'detail
              (sanitize-controlled-detail (hasheq 'kind
                                                  "exception"
                                                  'stage
                                                  (failure-stage e)
                                                  'phase
                                                  (hash-ref ctx 'phase #f)
                                                  'pair
                                                  (hash-ref ctx 'pair #f)
                                                  'workload
                                                  (hash-ref ctx 'workload #f))))))

(define (safe-ledger-evidence ctx)
  (define root (hash-ref ctx 'ledger-root #f))
  (if (and root (file-exists? (build-path (string->path root) "ledger.jsonl")))
      (with-handlers ([exn:fail? (lambda (_) (hasheq 'available? #t 'rows '()))])
        (define state (campaign-state (string->path root)))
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
          (jsonable (read-json-file consumption-path)))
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
                      (jsonable ctx)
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
  (call-with-output-file target (lambda (o) (write-json report o)) #:exists 'truncate/replace)
  (define diag-target
    (build-path dir (string-append (path->string (file-name-from-path target)) ".diagnostics.json")))
  (call-with-output-file diag-target
                         (lambda (o) (write-json (hash-set report 'kind "diagnostic-snapshot") o))
                         #:exists 'truncate/replace)
  (void target))

;; Mutable diagnostic context used by the top-level failure handler. It is a
;; box so nested pair/run updates survive changes of continuation.
(define current-v10311-failure-context (make-parameter (box (hasheq))))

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
  (define manifest-sha (sha-of manifest-path))
  (define manifest (validate-v10311-manifest! (read-json-file manifest-path)))
  (define auth-sha (sha-of authorization-path))
  (define auth
    (validate-authorization! (read-json-file authorization-path) manifest manifest-sha review-path))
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
  (define root (absolute-root! workspace-root))
  (make-directory* root)
  (file-or-directory-permissions root #o700)

  ;; Non-consuming prerequisites are complete. Only now consume the marker.
  (define now (inexact->exact (floor (/ ((current-v10311-clock)) 1000))))
  (consume-once! consumption-path auth-sha manifest-sha now)

  (define runs (hash-ref manifest 'runs))
  (define pairs
    (group-by (lambda (r) (hash-ref r 'workspace_key))
              (sort runs < #:key (lambda (r) (hash-ref r 'seq)))))
  (define started ((current-v10311-clock)))
  (define started-ms (current-inexact-monotonic-milliseconds))
  (define prior-states '())
  (define pair-reports '())

  ;; A rehearsal must not enter the live wire path even with a valid-looking
  ;; authorization hash; only a live campaign binds one. The rehearsal uses a
  ;; loopback endpoint but still runs every message through the production
  ;; controlled provider, streaming adapter and ledger.
  (for ([pair (in-list pairs)])
    ;; First desired arm is ledger B, second is ledger T. The runtime gate is
    ;; bound per ledger arm from the immutable schedule (counterbalanced).
    (define ledger-arms
      (if (= (length pair) 2)
          '(B T)
          '(B)))
    (define gate-runtimes
      (for/hash ([a (in-list ledger-arms)]
                 [r (in-list pair)])
        (values a
                (and (equal? (hash-ref r 'arm) "ON")
                     (gate-runtime (hash-ref r 'workspace_key)
                                   (string->symbol (hash-ref r 'workload)))))))
    (define pair-root (build-path root (hash-ref (first pair) 'workspace_key)))
    (make-directory* pair-root)
    (file-or-directory-permissions pair-root #o700)
    (initialize-campaign! pair-root)
    (set-box! (current-v10311-failure-context)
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
    ;; Live wire access exists only under a validated, manifest-derived
    ;; authorization; a rehearsal binds no live authorization. The
    ;; manifest-derived limits clamp every physical send, including retries,
    ;; and carry prior-run totals into cumulative checks. All clock-dependent
    ;; ceilings use one monotonic domain.
    (define pair-result
      (parameterize ([current-live-authorization (and (not simulated?)
                                                      (live-authorization manifest-sha api-key #f))]
                     [current-campaign-limits
                      (if simulated?
                          (current-campaign-limits)
                          (v10311-manifest-limits ceiling prior-states started started-ms))]
                     [current-campaign-monotonic-ms current-inexact-monotonic-milliseconds]
                     [current-monetary-accounting? #f])
        (call-with-offline-pair
         pair-root
         'task
         (lambda (ledger-arm run-cfg make-producer)
           (define task (behavioral-coding-task (string->symbol (hash-ref (first pair) 'workload))))
           (set-box! (current-v10311-failure-context)
                     (hash-set (unbox (current-v10311-failure-context)) 'phase "run"))
           (parameterize ([current-coding-price-table #f]
                          [current-request-child-scripts (hasheq)]
                          ;; Sole OFF/ON treatment: completion-verification runtime. Every
                          ;; other producer setting is identical in both arms.
                          [current-mission-config-extras
                           (hasheq 'task-ledger-enabled?
                                   #f
                                   'context-selection-authority-enabled?
                                   #f
                                   'compaction-entity-preservation-enabled?
                                   #f
                                   'memory-staleness-filter-enabled?
                                   #f
                                   'contribution-acceptance-enabled?
                                   #f)])
             (define rec
               (run-controlled-coding-task task 0 run-cfg (make-producer void) #:repo-dir repo-dir))
             ;; Keep the sealed ledger result JSON-safe, as run-campaign does:
             ;; the full controlled record carries cfg ceilings (floats) that
             ;; the canonical evidence subset deliberately rejects. The live
             ;; path additionally carries the ledger reconciliation fields that
             ;; call-with-offline-pair requires whenever an endpoint is bound.
             (define condensed
               (hasheq 'task
                       (symbol->string (coding-task-id task))
                       'verified
                       (hash-ref rec 'verified-completion? #f)
                       'economy
                       (hash-ref rec 'economy (hasheq))
                       'infra-failure?
                       (and (hash-ref rec 'infra-failure? #f) #t)))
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
         ;; Rehearsal uses the same production config (including tool set) so
         ;; it exercises the real gate and accounting seams, never a reduced
         ;; scripted stand-in.
         #:config (make-v10311-cfg evidence-class)
         #:gate-runtimes gate-runtimes)))
    ;; Fail closed on infrastructure failures and unresolved accounting.
    (for ([rec (in-list (hash-ref pair-result 'records))])
      (when (hash-ref rec 'infra-failure? #f)
        (fail 'infrastructure "controlled run reported an infrastructure failure")))
    (define state (campaign-state pair-root))
    (define totals (campaign-totals state))
    (unless (zero? (hash-ref totals 'unresolved))
      (fail 'accounting "unresolved accounting rows"))
    (when (and (not simulated?)
               (for/or ([row (in-list (hash-ref state 'attempts '()))])
                 (define s (hash-ref row 'serialized #f))
                 (or (not s)
                     (not (equal? (hash-ref s 'model #f) MODEL))
                     (not (equal? (hash-ref s 'thinking #f) (hasheq 'type "enabled")))
                     (not (equal? (hash-ref s 'reasoning-effort #f) "low")))))
      (fail 'identity "outbound serialized identity mismatch"))
    (set! prior-states (cons state prior-states))
    (set! pair-reports
          (cons (hasheq 'workspace-key
                        (hash-ref (first pair) 'workspace_key)
                        'runs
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
                             ledger-arms)
                        'evidence-class
                        (hash-ref pair-result 'evidence-class)
                        'totals
                        totals)
                pair-reports)))

  (define elapsed (- (current-inexact-monotonic-milliseconds) started-ms))
  (define report
    (hasheq 'evidence-class
            (symbol->string evidence-class)
            'manifest-sha256
            manifest-sha
            'authorization-sha256
            auth-sha
            'run-count
            RUN-COUNT
            'runs
            (reverse pair-reports)
            'ceilings
            ceiling
            'elapsed-ms
            elapsed
            'accounting-integrity
            #t
            'combine-with-original
            #f
            'limitations
            (if simulated?
                "offline deterministic rehearsal; no provider consumption"
                "paired single-model campaign; no statistical significance claimed")))
  (when out-path
    (call-with-output-file out-path
                           (lambda (out) (write-json report out))
                           #:exists 'truncate/replace))
  report)

;; Public entry point: every refusal produces durable redacted evidence before
;; the exception propagates. The campaign record is never silently lost.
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
  (with-handlers ([exn:fail? (lambda (e)
                               (define manifest-sha
                                 (if (file-exists? manifest-path)
                                     (sha-of manifest-path)
                                     #f))
                               (define auth-sha
                                 (if (file-exists? authorization-path)
                                     (sha-of authorization-path)
                                     #f))
                               (write-v10311-failure! #:out out-path
                                                      #:manifest-sha manifest-sha
                                                      #:authorization-sha auth-sha
                                                      #:consumption-record consumption-path
                                                      #:context (unbox context-box)
                                                      #:exception e)
                               (raise e))])
    (parameterize ([current-v10311-failure-context context-box]
                   [current-monetary-accounting? #f])
      (run-v10311-campaign/core #:manifest manifest-path
                                #:authorization authorization-path
                                #:review review-path
                                #:workspace-root workspace-root
                                #:consumption-record consumption-path
                                #:out out-path
                                #:simulated? simulated?
                                #:rehearsal-endpoint rehearsal-endpoint
                                #:repo-dir repo-dir))))

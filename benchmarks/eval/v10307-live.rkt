#lang racket/base
;; v1.03.07 Stage A controlled live driver.
;; This module is the ONLY enabled live dispatch path. It never changes
;; ordinary q defaults, never prices usage, and never authorizes itself:
;; every physical send is gated by campaign-accounting.rkt plus the
;; manifest-derived current-live-authorization parameter.
(require racket/date
         racket/format
         racket/file
         racket/list
         racket/port
         racket/system
         racket/string
         (only-in "../../util/json/checksum.rkt" sha256-file)
         json
         (only-in "c1-restart.rkt" run-c1-pair)
         (only-in "campaign-accounting.rkt"
                  current-live-authorization
                  current-campaign-limits
                  initialize-campaign!
                  campaign-state
                  campaign-totals)
         (only-in "../../runtime/auth/auth-store.rkt" lookup-credential credential-api-key))
(provide run-stage-a!
         validate-manifest!
         validate-fresh-manifest!
         manifest-sha256
         current-stage-a-head
         current-stage-a-peer
         current-stage-a-evidence
         current-stage-a-renewal-path
         load-renewal!
         current-stage-a-fresh-auth-path
         load-fresh-authorization!)

(define expected-sha "f84ce493b94c8443fe65cf111cb20037c34345a1ec1a84cf1c4c7a43752f211a")
(define expected-base-head "e8afc91c091da6c770c66b52fd678f05b51c3227")
(define expected-implementation-sha "aa57f4292608421a10f406b3fdc31747518275ad")
(define endpoint "https://api.z.ai/api/coding/paas/v4")
(define renewal-schema "q-v10307-stage-a-renewal-v1")
(define renewed-grant-utc "2026-12-18T07:33:06Z")
(define renewed-expiry-utc "2026-12-19T07:33:06Z")

;; Fresh, separately accounted campaign allocation authorized against the
;; reviewed failure-stage implementation. Old v4 constants remain for the
;; historical driver path and are never reused for the fresh allocation.
(define fresh-sha "f812c6cd61497fb8b8b78243490f8e963fc628f7a325350af307a6630bdd0a1a")
(define fresh-authorization-schema "q-v10307-stage-a-fresh-authorization-v1")
(define fresh-implementation-sha "2a9f3d00530a8c3c182948b4a2604c458a9bd13e")
(define fresh-grant-utc "2026-12-18T14:59:48Z")
(define fresh-expiry-utc "2026-12-19T14:59:48Z")

;; Test seams only. Production always reads git HEAD, the fixed endpoint and
;; the fixed evidence class; tests may pin the head and a loopback peer.
;; A non-#f peer never loads a credential and can only emit
;; deterministic-fixture evidence.
(define current-stage-a-head (make-parameter #f))
(define current-stage-a-peer (make-parameter #f))
(define current-stage-a-evidence (make-parameter #f))
;; Test seam for the machine-readable owner renewal record. Production uses
;; the fixed relative path; tests may pin a temporary path.
(define current-stage-a-renewal-path (make-parameter #f))
;; Test seam for the fresh-campaign authorization record. Production uses the
;; fixed relative path; tests may pin a temporary path.
(define current-stage-a-fresh-auth-path (make-parameter #f))

(define (fail code message [detail #f])
  (error 'v10307-live
         (format "~a: ~a~a"
                 code
                 message
                 (if detail
                     (format " (~a)" detail)
                     ""))))

(define (manifest-sha256 path)
  (sha256-file path))

(define (iso-utc->seconds value)
  (define m
    (regexp-match #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})T([0-9]{2}):([0-9]{2}):([0-9]{2})Z$"
                  (format "~a" value)))
  (unless m
    (fail 'renewal "invalid UTC renewal timestamp" value))
  (define n (lambda (i) (string->number (list-ref m i))))
  (find-seconds (n 6) (n 5) (n 4) (n 3) (n 2) (n 1) #t))

(define (load-renewal!)
  (define path
    (or (current-stage-a-renewal-path)
        (build-path (current-directory)
                    ".planning/v10307-research/STAGE-A-AUTHORIZATION-RENEWAL.json")))
  (unless (file-exists? path)
    (fail 'authorization-required "no Stage A renewal record" path))
  (define r (call-with-input-file path read-json))
  (define (flag key)
    (eq? (hash-ref r key #f) #t))
  (unless (and (hash? r)
               (equal? (hash-ref r 'schema #f) renewal-schema)
               (equal? (hash-ref r 'manifest_sha256 #f) expected-sha)
               (equal? (hash-ref r 'qualified_implementation_sha256 #f) expected-implementation-sha)
               (equal? (hash-ref r 'scope #f) "Stage A only")
               (equal? (hash-ref r 'grant_utc #f) renewed-grant-utc)
               (equal? (hash-ref r 'expiry_utc #f) renewed-expiry-utc)
               (= (- (iso-utc->seconds (hash-ref r 'expiry_utc))
                     (iso-utc->seconds (hash-ref r 'grant_utc)))
                  86400)
               (> (iso-utc->seconds (hash-ref r 'expiry_utc)) (current-seconds))
               (flag 'previous_terms_confirmed)
               (flag 'overage_disabled)
               (flag 'additional_charging_disabled)
               (flag 'no_model_substitution)
               (flag 'no_paid_fallback)
               (flag 'subscription_quota_only)
               (flag 'preserve_prior_consumption)
               (flag 'conservative_accounting))
    (fail 'authorization-required "Stage A renewal record is invalid or expired" path))
  r)

;; Fresh allocation gate. The historical renewal gate above is never reused
;; for this campaign: the fresh record pins a different manifest, a different
;; reviewed implementation, and a new 24-hour authorization window.
(define (load-fresh-authorization!)
  (define path
    (or (current-stage-a-fresh-auth-path)
        (build-path (current-directory)
                    ".planning/v10307-research/STAGE-A-FRESH-AUTHORIZATION.json")))
  (unless (file-exists? path)
    (fail 'fresh-authorization-required "no fresh Stage A authorization record" path))
  (define r (call-with-input-file path read-json))
  (define (flag key)
    (eq? (hash-ref r key #f) #t))
  (define grant-seconds
    (and (string? (hash-ref r 'grant_utc #f)) (iso-utc->seconds (hash-ref r 'grant_utc))))
  (define expiry-seconds
    (and (string? (hash-ref r 'expiry_utc #f)) (iso-utc->seconds (hash-ref r 'expiry_utc))))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (define implementation-ok?
    (or (equal? head fresh-implementation-sha)
        (zero? (system*/exit-code git-executable
                                  "merge-base"
                                  "--is-ancestor"
                                  fresh-implementation-sha
                                  "HEAD"))))
  (define caps (hash-ref r 'net_ceilings #f))
  (define historical (hash-ref r 'historical_accounting #f))
  (unless (and (hash? r)
               (equal? (hash-ref r 'schema #f) fresh-authorization-schema)
               (equal? (hash-ref r 'manifest_sha256 #f) fresh-sha)
               (equal? (hash-ref r 'qualified_implementation_sha256 #f) fresh-implementation-sha)
               implementation-ok?
               (equal? (hash-ref r 'scope #f) "Stage A only")
               (eq? (hash-ref r 'fresh_allocation #f) #t)
               (equal? (hash-ref r 'grant_utc #f) fresh-grant-utc)
               (equal? (hash-ref r 'expiry_utc #f) fresh-expiry-utc)
               (= (hash-ref r 'grant_unix #f) grant-seconds)
               (= (hash-ref r 'expiry_unix #f) expiry-seconds)
               (= (hash-ref r 'duration_seconds #f) 86400)
               (= (- expiry-seconds grant-seconds) 86400)
               (> expiry-seconds (current-seconds))
               (flag 'previous_terms_confirmed)
               (flag 'overage_disabled)
               (flag 'additional_charging_disabled)
               (flag 'no_model_substitution)
               (flag 'no_paid_fallback)
               (flag 'subscription_quota_only)
               (flag 'preserve_prior_consumption)
               (flag 'separate_new_allocation)
               (flag 'conservative_accounting)
               (flag 'no_supplementary_diagnostic_requests)
               (flag 'no_replacement_runs)
               (hash? caps)
               (= (hash-ref caps 'runs #f) 4)
               (= (hash-ref caps 'total_tokens #f) 400000)
               (= (hash-ref caps 'physical_provider_requests #f) 60)
               (= (hash-ref caps 'cumulative_model_time_ms #f) 240000)
               (= (hash-ref caps 'total_elapsed_ms #f) 1800000)
               (= (hash-ref caps 'per_run_tokens #f) 100000)
               (= (hash-ref caps 'per_run_requests #f) 15)
               (hash? historical)
               (eq? (hash-ref historical 'preserve_all_seven_unresolved_rows #f) #t)
               (= (hash-ref historical 'preserve_encumbered_tokens #f) 777168)
               (= (hash-ref historical 'preserve_measured_tokens #f) 988)
               (eq? (hash-ref historical 'do_not_erase_or_reinterpret #f) #t)
               (eq? (hash-ref historical 'no_fabricated_settlement #f) #t))
    (fail 'fresh-authorization-required "fresh Stage A authorization is invalid or expired" path))
  r)

(define git-executable (or (find-executable-path "git") "/usr/bin/git"))

(define (git-output . args)
  (with-output-to-string (lambda ()
                           (unless (zero? (apply system*/exit-code git-executable args))
                             (fail 'git-failed "git command failed" args)))))

(define (verify-head-lineage! manifest)
  (define base (hash-ref manifest 'base_head #f))
  (unless (equal? base expected-base-head)
    (fail 'manifest-base-head "unexpected manifest base head" base))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (unless (equal? head expected-base-head)
    ;; The reviewed driver merges on top of the authorized base. Accept any
    ;; descendant, never an unrelated tree.
    (unless (zero? (system*/exit-code git-executable
                                      "merge-base"
                                      "--is-ancestor"
                                      expected-base-head
                                      "HEAD"))
      (fail 'head-lineage "merged head is not a descendant of authorized base"))))

(define (validate-manifest!
         [path (build-path (current-directory) ".planning/v10307-research/STAGE-A-MANIFEST.json")])
  (define sha (manifest-sha256 path))
  (unless (string=? sha expected-sha)
    (fail 'manifest-hash "manifest SHA256 mismatch" sha))
  (define manifest (call-with-input-file path read-json))
  (unless (equal? (hash-ref manifest 'schema #f) "q-v10307-stage-a-manifest-v4")
    (fail 'manifest-schema "unexpected manifest schema" (hash-ref manifest 'schema #f)))
  (unless (equal? (hash-ref manifest 'base_head #f) expected-base-head)
    (fail 'manifest-base-head "unexpected manifest base head" (hash-ref manifest 'base_head #f)))
  (verify-head-lineage! manifest)
  (define auth (hash-ref manifest 'authorization #f))
  (define terms (and auth (hash-ref auth 'billing_terms #f)))
  (unless (and (hash? auth)
               (equal? (hash-ref auth 'prior_scope #f) "stage A only")
               (equal? (hash-ref auth 'prior_expiry #f) "permanent")
               (boolean? (hash-ref auth 'renewal_required #f))
               (string? (hash-ref auth 'zai_written_confirmation #f))
               (hash? terms)
               (equal? (hash-ref terms 'route #f) "zai-coding-plan")
               (equal? (hash-ref terms 'stage_a_model #f) "glm-5.3-flash")
               (equal? (hash-ref terms 'overage_confirmation_utc #f) "2026-12-17T21:29:41Z")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "disabled")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no charging")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no paid fallback"))
    (fail 'authorization-terms "manifest authorization terms are insufficient"))
  (define backend (hash-ref manifest 'backend #f))
  (unless (and (hash? backend)
               (equal? (hash-ref backend 'endpoint #f) endpoint)
               (equal? (hash-ref backend 'model #f) "glm-5.3-flash")
               (equal? (hash-ref backend 'provider_name #f) "openai-compatible")
               (equal? (hash-ref backend 'thinking #f) (hasheq 'type "enabled"))
               (equal? (hash-ref backend 'reasoning_effort #f) "low")
               (eq? (hash-ref backend 'fallback #f) #f))
    (fail 'backend-pin "manifest backend pin mismatch"))
  (define runs (hash-ref manifest 'runs #f))
  (unless (and (list? runs)
               (= 4 (length runs))
               (equal? (map (lambda (r) (string->symbol (format "~a" (hash-ref r 'arm #f)))) runs)
                       '(B T T B))
               (for/and ([r (in-list runs)])
                 (and (equal? (hash-ref r 'comparison #f) "C1")
                      (equal? (hash-ref r 'workload #f) "W-BF")
                      (eq? (hash-ref r 'interrupted #f) #t))))
    (fail 'runs "Stage A run manifest mismatch"))
  (define caps (hash-ref manifest 'ceilings #f))
  (unless (and (hash? caps)
               (equal? (hash-ref caps 'runs #f) 4)
               (equal? (hash-ref caps 'total_tokens #f) 399012)
               (equal? (hash-ref caps 'physical_provider_requests #f) 48)
               (equal? (hash-ref caps 'cumulative_model_time_ms #f) 240000)
               (equal? (hash-ref caps 'total_elapsed_ms #f) 1800000)
               (equal? (hash-ref caps 'per_run_tokens #f) 100000)
               (equal? (hash-ref caps 'per_run_requests #f) 15))
    (fail 'ceilings "Stage A ceilings mismatch"))
  (define accounting (hash-ref manifest 'accounting #f))
  (unless (and (hash? accounting)
               (eq? (hash-ref accounting 'include_failed_attempts #f) #t)
               (eq? (hash-ref accounting 'quota_only #f) #t)
               (eq? (hash-ref accounting 'monetary_calculation #f) #f)
               (eq? (hash-ref accounting 'paid_fallback #f) #f)
               (eq? (hash-ref accounting 'extra_usage_purchase #f) #f)
               (eq? (hash-ref accounting 'model_substitution #f) #f)
               (eq? (hash-ref accounting 'prior_consumption_separately #f) #t))
    (fail 'accounting "accounting policy mismatch"))
  (define prior (hash-ref manifest 'prior_consumption #f))
  (unless (and (hash? prior)
               (eq? (hash-ref prior 'separate_accounting #f) #t)
               (eq? (hash-ref prior 'reconciliation_required_before_dispatch #f) #t)
               (equal? (hash-ref prior 'physical_requests #f) 12)
               (equal? (hash-ref prior 'observed_tokens #f) 988)
               (equal? (hash-ref prior 'unresolved_harness_rows #f) 6))
    (fail 'prior-consumption "prior consumption is not separately accounted"))
  (unless (equal? (hash-ref (hash-ref manifest 'evidence_policy #f) 'allowed_live_class #f)
                  "controlled-real-model")
    (fail 'evidence-policy "evidence policy mismatch"))
  (values manifest sha auth backend))

;; Fresh, separately accounted campaign allocation. This path deliberately
;; duplicates the shared backend/run checks instead of relaxing the v4 gate.
(define (validate-fresh-manifest!
         [path (build-path (current-directory) ".planning/v10307-research/STAGE-A-MANIFEST-v5.json")])
  (define sha (manifest-sha256 path))
  (unless (string=? sha fresh-sha)
    (fail 'fresh-manifest-hash "fresh manifest SHA256 mismatch" sha))
  (define manifest (call-with-input-file path read-json))
  (unless (equal? (hash-ref manifest 'schema #f) "q-v10307-stage-a-manifest-v5")
    (fail 'fresh-manifest-schema "unexpected fresh manifest schema" (hash-ref manifest 'schema #f)))
  (unless (equal? (hash-ref manifest 'base_head #f) expected-base-head)
    (fail 'manifest-base-head "unexpected manifest base head" (hash-ref manifest 'base_head #f)))
  (verify-head-lineage! manifest)
  (define auth (hash-ref manifest 'authorization #f))
  (define terms (and auth (hash-ref auth 'billing_terms #f)))
  (unless (and (hash? auth)
               (string? (hash-ref auth 'grant_record #f))
               (equal? (hash-ref auth 'granted_utc #f) fresh-grant-utc)
               (equal? (hash-ref auth 'expiry_utc #f) fresh-expiry-utc)
               (equal? (hash-ref auth 'scope #f) "Stage A only")
               (eq? (hash-ref auth 'fresh_allocation #f) #t)
               (equal? (hash-ref auth 'qualified_implementation_sha256 #f) fresh-implementation-sha)
               (string? (hash-ref auth 'zai_written_confirmation #f))
               (hash? terms)
               (equal? (hash-ref terms 'route #f) "zai-coding-plan")
               (equal? (hash-ref terms 'stage_a_model #f) "glm-5.3-flash")
               (equal? (hash-ref terms 'overage_confirmation_utc #f) "2026-12-17T21:29:41Z")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "disabled")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no charging")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no paid fallback"))
    (fail 'fresh-authorization-terms "fresh manifest authorization terms are insufficient"))
  (define backend (hash-ref manifest 'backend #f))
  (unless (and (hash? backend)
               (equal? (hash-ref backend 'endpoint #f) endpoint)
               (equal? (hash-ref backend 'model #f) "glm-5.3-flash")
               (equal? (hash-ref backend 'provider_name #f) "openai-compatible")
               (equal? (hash-ref backend 'thinking #f) (hasheq 'type "enabled"))
               (equal? (hash-ref backend 'reasoning_effort #f) "low")
               (eq? (hash-ref backend 'fallback #f) #f))
    (fail 'backend-pin "manifest backend pin mismatch"))
  (define runs (hash-ref manifest 'runs #f))
  (unless (and (list? runs)
               (= 4 (length runs))
               (equal? (map (lambda (r) (string->symbol (format "~a" (hash-ref r 'arm #f)))) runs)
                       '(B T T B))
               (for/and ([r (in-list runs)])
                 (and (equal? (hash-ref r 'comparison #f) "C1")
                      (equal? (hash-ref r 'workload #f) "W-BF")
                      (eq? (hash-ref r 'interrupted #f) #t))))
    (fail 'runs "Stage A run manifest mismatch"))
  (define caps (hash-ref manifest 'ceilings #f))
  (unless (and (hash? caps)
               (equal? (hash-ref caps 'runs #f) 4)
               (equal? (hash-ref caps 'total_tokens #f) 400000)
               (equal? (hash-ref caps 'physical_provider_requests #f) 60)
               (equal? (hash-ref caps 'cumulative_model_time_ms #f) 240000)
               (equal? (hash-ref caps 'total_elapsed_ms #f) 1800000)
               (equal? (hash-ref caps 'per_run_tokens #f) 100000)
               (equal? (hash-ref caps 'per_run_requests #f) 15))
    (fail 'fresh-ceilings "fresh Stage A ceilings mismatch"))
  (define accounting (hash-ref manifest 'accounting #f))
  (unless (and (hash? accounting)
               (eq? (hash-ref accounting 'include_failed_attempts #f) #t)
               (eq? (hash-ref accounting 'quota_only #f) #t)
               (eq? (hash-ref accounting 'monetary_calculation #f) #f)
               (eq? (hash-ref accounting 'paid_fallback #f) #f)
               (eq? (hash-ref accounting 'extra_usage_purchase #f) #f)
               (eq? (hash-ref accounting 'model_substitution #f) #f)
               (eq? (hash-ref accounting 'prior_consumption_separately #f) #t)
               (eq? (hash-ref accounting 'fresh_allocation_separately #f) #t))
    (fail 'accounting "fresh accounting policy mismatch"))
  (define prior (hash-ref manifest 'prior_consumption #f))
  (unless (and (hash? prior)
               (eq? (hash-ref prior 'separate_accounting #f) #t)
               (eq? (hash-ref prior 'new_allocation_separate #f) #t)
               (eq? (hash-ref prior 'reconciliation_required_before_dispatch #f) #t)
               (equal? (hash-ref prior 'physical_requests #f) 13)
               (equal? (hash-ref prior 'credentialed_requests #f) 12)
               (equal? (hash-ref prior 'observed_tokens #f) 988)
               (equal? (hash-ref prior 'unresolved_harness_rows #f) 7)
               (equal? (hash-ref prior 'unresolved_encumbered_tokens #f) 777168))
    (fail 'prior-consumption "historical consumption is not separately preserved"))
  (unless (equal? (hash-ref (hash-ref manifest 'evidence_policy #f) 'allowed_live_class #f)
                  "controlled-real-model")
    (fail 'evidence-policy "evidence policy mismatch"))
  (values manifest sha auth backend))

(define (find-provider-config cfg model)
  (define providers (hash-ref cfg 'providers #f))
  (unless (hash? providers)
    (fail 'config "q config has no providers"))
  (define matches
    (for/list ([(name p) (in-hash providers)]
               #:when (and (hash? p)
                           (equal? (hash-ref p 'base-url #f) endpoint)
                           (equal? (hash-ref p 'default-model #f) model)))
      (cons name p)))
  (unless (= 1 (length matches))
    (fail 'config "expected exactly one matching provider config" (length matches)))
  (cdar matches))

(define (load-live-credential! model)
  (define config-path (build-path (find-system-path 'home-dir) ".q" "config.json"))
  (define cfg (call-with-input-file config-path read-json))
  (define provider-config (find-provider-config cfg model))
  (define cred (lookup-credential model provider-config #:project-dir (current-directory)))
  (unless cred
    (fail 'credential "no subscription credential for fixed backend" model))
  ;; Kept only inside the live authorization hash; never logged or exported.
  (credential-api-key cred))

(define (run-wall-ms state [arm #f])
  (for/sum ([row (in-list (hash-ref state 'attempts '()))]
            #:when (or (not arm) (equal? arm (hash-ref row 'arm #f))))
           (define start (hash-ref row 'start-ms #f))
           (define finish (hash-ref row 'end-ms #f))
           (if (and (integer? start) (integer? finish) (>= finish start))
               (- finish start)
               0)))

(define (state-totals state)
  (define totals (campaign-totals state))
  (hasheq 'tokens
          (+ (hash-ref totals 'input-tokens) (hash-ref totals 'output-tokens))
          'requests
          (hash-ref totals 'provider-quota)
          'wall-ms
          (run-wall-ms state)
          'observed-input
          (hash-ref totals 'observed-input)
          'observed-output
          (hash-ref totals 'observed-output)
          'unresolved-input
          (hash-ref totals 'unresolved-input)
          'unresolved-output
          (hash-ref totals 'unresolved-output)))

(define (state-arm-totals state)
  (define arms
    (remove-duplicates (for/list ([row (in-list (hash-ref state 'attempts '()))])
                         (hash-ref row 'arm))))
  (for/hash ([arm (in-list arms)])
    (define t (campaign-totals state arm))
    (values arm
            (hasheq 'tokens
                    (+ (hash-ref t 'input-tokens) (hash-ref t 'output-tokens))
                    'requests
                    (hash-ref t 'provider-quota)
                    'wall-ms
                    (run-wall-ms state arm)))))

(define (check-caps! states caps elapsed-ms)
  (define totals (map state-totals states))
  (define runs
    (append* (for/list ([s (in-list states)])
               (hash-values (state-arm-totals s)))))
  (define sum (lambda (key) (for/sum ([t (in-list totals)]) (hash-ref t key))))
  (for ([run (in-list runs)])
    (when (> (hash-ref run 'tokens) (hash-ref caps 'per_run_tokens))
      (fail 'per-run-tokens "per-run token ceiling exceeded"))
    (when (> (hash-ref run 'requests) (hash-ref caps 'per_run_requests))
      (fail 'per-run-requests "per-run request ceiling exceeded")))
  (when (> (sum 'tokens) (hash-ref caps 'total_tokens))
    (fail 'total-tokens "cumulative token ceiling exceeded"))
  (when (> (sum 'requests) (hash-ref caps 'physical_provider_requests))
    (fail 'total-requests "cumulative request ceiling exceeded"))
  (when (> (sum 'wall-ms) (hash-ref caps 'cumulative_model_time_ms))
    (fail 'model-time "cumulative model wall time exceeded"))
  (when (> elapsed-ms (hash-ref caps 'total_elapsed_ms))
    (fail 'elapsed "total elapsed ceiling exceeded"))
  (when (for/or ([t (in-list totals)])
          (or (positive? (hash-ref t 'unresolved-input)) (positive? (hash-ref t 'unresolved-output))))
    (fail 'accounting "unresolved attempt accounting"))
  totals)

(define (manifest-limits caps states started-ms)
  (define used-tokens (for/sum ([s (in-list states)]) (hash-ref (state-totals s) 'tokens)))
  (define used-requests (for/sum ([s (in-list states)]) (hash-ref (state-totals s) 'requests)))
  (define used-model-ms (for/sum ([s (in-list states)]) (hash-ref (state-totals s) 'wall-ms)))
  (hasheq 'per-run-tokens
          (hash-ref caps 'per_run_tokens)
          'per-run-requests
          (hash-ref caps 'per_run_requests)
          'total-tokens
          (hash-ref caps 'total_tokens)
          'total-requests
          (hash-ref caps 'physical_provider_requests)
          'cumulative-model-time-ms
          (hash-ref caps 'cumulative_model_time_ms)
          'total-elapsed-ms
          (hash-ref caps 'total_elapsed_ms)
          'elapsed-start-ms
          (inexact->exact (floor started-ms))
          'prior-tokens
          used-tokens
          'prior-requests
          used-requests
          'prior-model-time-ms
          used-model-ms
          'input-tokens
          110000
          'output-tokens
          4000
          'provider-quota
          12
          'retries
          1
          'spend-usd
          1.26
          'arm-time-ms
          600000
          'campaign-time-ms
          1200000
          'per-send-output-tokens
          1024))

(define (observed-serialized states)
  (append* (for/list ([s (in-list states)])
             (for/list ([row (in-list (hash-ref s 'attempts '()))]
                        #:when (hash-ref row 'serialized #f))
               (hash-ref row 'serialized)))))

(define (verify-serialized! states)
  (define observations (observed-serialized states))
  (when (null? observations)
    (fail 'serialized-identity "no serialized outbound identity observed"))
  (unless (for/and ([o (in-list observations)])
            (and (equal? (hash-ref o 'model #f) "glm-5.3-flash")
                 (equal? (hash-ref o 'thinking #f) (hasheq 'type "enabled"))
                 (equal? (hash-ref o 'reasoning-effort #f) "low")))
    (fail 'serialized-identity "outbound identity/thinking mismatch"))
  observations)

(define (run-stage-a! #:workspace workspace
                      #:manifest [manifest-path
                                  (build-path (current-directory)
                                              ".planning/v10307-research/STAGE-A-MANIFEST.json")])
  (define fresh? (string=? (manifest-sha256 manifest-path) fresh-sha))
  (define-values (manifest sha auth backend)
    (if fresh?
        (validate-fresh-manifest! manifest-path)
        (validate-manifest! manifest-path)))
  (define caps (hash-ref manifest 'ceilings))
  (define model (hash-ref backend 'model))
  (define peer (current-stage-a-peer))
  (define simulated? (and peer #t))
  ;; Evidence class is derived from the transport, never trusted from a test
  ;; override. A loopback simulation cannot assert real-model evidence.
  (define requested-evidence (current-stage-a-evidence))
  (define evidence (if simulated? 'deterministic-fixture 'controlled-real-model))
  (when (and requested-evidence (not (eq? requested-evidence evidence)))
    (fail 'evidence-class
          "evidence override contradicts the dispatch transport"
          requested-evidence
          evidence))
  (when (and fresh? (not simulated?))
    (load-fresh-authorization!))
  (when (and (not fresh?)
             (not simulated?)
             (hash-ref (hash-ref manifest 'authorization) 'renewal_required #f))
    (load-renewal!))
  (when (and peer
             (not (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]{1,5}/api/coding/paas/v4$" peer)))
    (fail 'simulation-peer "loopback simulation peer must be a localhost endpoint" peer))
  (define target (or peer endpoint))
  (define key
    (if simulated?
        "loopback"
        (load-live-credential! model)))
  (define live-auth
    (hasheq 'endpoint
            target
            'model
            model
            'api-key
            key
            'simulation?
            simulated?
            'thinking-field
            (hash-ref backend 'thinking)
            'reasoning-effort-field
            (hash-ref backend 'reasoning_effort)
            'manifest-sha256
            sha))
  (define started (current-inexact-monotonic-milliseconds))
  (define states '())
  (define records '())
  (define settings
    (hasheq 'thinking
            (hash-ref backend 'thinking)
            'reasoning-effort
            (hash-ref backend 'reasoning_effort)))
  (define pairs (list (cons "C1-W-BF-AB-1" '(B T)) (cons "C1-W-BF-BA-2" '(T B))))
  (with-handlers ([exn:fail? (lambda (e)
                               (fail 'stage-aborted
                                     (format "Stage A aborted after ~a runs: ~a"
                                             (length records)
                                             (exn-message e))))])
    (parameterize ([current-live-authorization live-auth])
      (for ([pair (in-list pairs)])
        (define workspace-key (car pair))
        (define arms (cdr pair))
        (define root (build-path workspace workspace-key))
        (define sandbox (build-path workspace (string-append workspace-key "-work")))
        (make-directory* root)
        (file-or-directory-permissions root #o700)
        (make-directory* sandbox)
        (file-or-directory-permissions sandbox #o700)
        (initialize-campaign! root)
        (define outcome-box (box #f))
        ;; Enforce cumulative ceilings before dispatch, not only after a
        ;; completed pair. The campaign layer clamps every physical send,
        ;; including retries, from these same manifest-derived limits.
        (check-caps! states
                     caps
                     (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started))))
        (let ([result (parameterize ([current-directory sandbox]
                                     [current-campaign-limits (manifest-limits caps states started)])
                        (run-c1-pair root
                                     #:endpoint target
                                     #:arms arms
                                     #:settings settings
                                     #:evidence-class evidence
                                     #:progress-interrupt? #t
                                     #:outcome-box outcome-box))])
          (for ([r (in-list (hash-ref result 'records '()))]
                #:unless (equal? (hash-ref r 'outcome #f) "verified-task-completion"))
            (fail 'outcome "Stage A run did not verify task completion" (hash-ref r 'outcome #f)))
          (set! records
                (cons (hasheq 'workspace-key
                              workspace-key
                              'arms
                              arms
                              'outcome-box
                              (let ([v (unbox outcome-box)]) (and v (symbol->string v)))
                              'result
                              result)
                      records))
          (set! states (cons (campaign-state root) states))
          (check-caps! (reverse states)
                       caps
                       (inexact->exact (floor (- (current-inexact-monotonic-milliseconds)
                                                 started))))))))
  (define final-states (reverse states))
  (define serialized (verify-serialized! final-states))
  (define totals
    (check-caps! final-states
                 caps
                 (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started)))))
  (hasheq 'evidence-class
          (symbol->string evidence)
          'manifest-sha256
          sha
          'base-head
          (hash-ref manifest 'base_head)
          'runs
          (reverse records)
          'ceilings
          caps
          'totals
          totals
          'serialized-observations
          serialized
          'elapsed-ms
          (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started)))
          'accounting-integrity
          #t))

(module+ main
  (require racket/cmdline)
  (define workspace #f)
  (define manifest-path #f)
  (command-line
   #:program "q v1.03.07 Stage A controlled live driver"
   #:once-each [("--workspace") dir "Isolated Stage A workspace root" (set! workspace dir)]
   [("--manifest") path "Manifest to execute" (set! manifest-path path)]
   #:args ()
   (unless workspace
     (fail 'workspace "Stage A requires an isolated --workspace"))
   (define report
     (if manifest-path
         (run-stage-a! #:workspace workspace #:manifest manifest-path)
         (run-stage-a! #:workspace workspace)))
   (define out (build-path workspace "stage-a-report.json"))
   (call-with-output-file out
                          #:exists 'truncate/replace
                          (lambda (o)
                            (write-json report o)
                            (newline o)))
   (displayln (format "Stage A complete: ~a runs, ~a tokens, ~a requests"
                      (length (hash-ref report 'runs))
                      (for/sum ([t (in-list (hash-ref report 'totals))]) (hash-ref t 'tokens))
                      (for/sum ([t (in-list (hash-ref report 'totals))]) (hash-ref t 'requests))))))

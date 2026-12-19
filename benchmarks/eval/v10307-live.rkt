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
         racket/path
         racket/runtime-path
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
         (only-in "../../runtime/auth/auth-store.rkt" lookup-credential credential-api-key)
         (only-in "../../extensions/gsd/supplemental-evidence-store.rkt" root!)
         (only-in "../../extensions/gsd/supplemental-evidence-authority.rkt"
                  current-supplemental-authority-root))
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
         load-fresh-authorization!
         validate-final-manifest!
         load-final-authorization!
         current-stage-a-final-auth-path
         current-stage-a-final-review-path
         current-stage-a-final-consumption-path
         current-stage-a-clock
         stage-a-now-seconds
         current-stage-a-credential-loader
         consume-final-authorization!
         provision-campaign!
         validate-recovery-manifest!
         run-stage-a-recovery!
         current-stage-a-recovery-auth-path
         current-stage-a-recovery-review-path
         current-stage-a-recovery-consumption-path)

(define expected-sha "f84ce493b94c8443fe65cf111cb20037c34345a1ec1a84cf1c4c7a43752f211a")
(define expected-base-head "e8afc91c091da6c770c66b52fd678f05b51c3227")
(define expected-implementation-sha "aa57f4292608421a10f406b3fdc31747518275ad")
(define endpoint "https://api.z.ai/api/coding/paas/v4")
(define renewal-schema "q-v10307-stage-a-renewal-v1")
(define renewed-grant-utc "2026-12-18T07:33:06Z")
(define renewed-expiry-utc "2026-12-19T07:33:06Z")

;; Fresh manifest selection digest. All campaign-specific authorization values
;; are read from independently reviewed records, never pinned in the driver.
(define fresh-sha "f812c6cd61497fb8b8b78243490f8e963fc628f7a325350af307a6630bdd0a1a")
(define fresh-authorization-schema "q-v10307-stage-a-fresh-authorization-v1")

;; Independently reviewed allocation records carry all campaign-specific
;; digests, timestamps and historical counts. The driver pins only generic
;; schemas and absolute safety ceilings, then cross-binds record and manifest.
(define final-authorization-schema "q-v10307-stage-a-final-authorization-v1")
(define final-manifest-schema "q-v10307-stage-a-manifest-final-v1")
(define final-grant-relative ".planning/v10307-research/STAGE-A-FINAL-AUTHORIZATION.json")
(define final-consumption-relative
  ".planning/v10307-research/STAGE-A-FINAL-AUTHORIZATION-CONSUMPTION.json")
(define max-total-tokens 400000)
(define max-physical-requests 60)
(define max-model-time-ms 240000)
(define max-elapsed-ms 1800000)
(define max-per-run-tokens 100000)
(define max-per-run-requests 15)

;; Independently reviewed single-arm recovery of the one invalid fourth run.
;; These ceilings are a strict subset of the original Stage A ceilings.
(define recovery-authorization-schema "q-v10307-stage-a-recovery-authorization-v1")
(define recovery-manifest-schema "q-v10307-stage-a-recovery-manifest-v1")
(define recovery-grant-relative ".planning/v10307-research/STAGE-A-RECOVERY-AUTHORIZATION.json")
(define recovery-review-relative ".planning/v10307-research/REVIEW-V1.03.07-RECOVERY.md")
(define recovery-consumption-relative ".planning/v10307-research/STAGE-A-RECOVERY-CONSUMPTION.json")
(define recovery-workspace-key "C1-W-BF-BA-2-R")
(define recovery-caps
  (hasheq 'runs
          1
          'total_tokens
          100000
          'physical_provider_requests
          15
          'cumulative_model_time_ms
          60000
          'total_elapsed_ms
          600000
          'per_run_tokens
          100000
          'per_run_requests
          15))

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
;; Test seams for the independently reviewed final authorization and its
;; review/consumption records. Production always uses the fixed relative paths.
(define current-stage-a-final-auth-path (make-parameter #f))
(define current-stage-a-final-review-path (make-parameter #f))
(define current-stage-a-final-consumption-path (make-parameter #f))
;; Test seams for the single-arm recovery authorization and its review/marker.
(define current-stage-a-recovery-auth-path (make-parameter #f))
(define current-stage-a-recovery-review-path (make-parameter #f))
(define current-stage-a-recovery-consumption-path (make-parameter #f))
;; Test seam for authorization expiry checks. Production uses the real clock;
;; deterministic tests may pin a time inside the reviewed grant window.
(define current-stage-a-clock (make-parameter #f))
(define (stage-a-now-seconds)
  (or (current-stage-a-clock) (current-seconds)))
;; Test seam for credential resolution. Production uses load-live-credential!;
;; tests may inject a failing loader to prove the marker is not consumed.
(define current-stage-a-credential-loader (make-parameter #f))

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

(define (sha256-hex? value)
  (and (string? value) (regexp-match? #px"^[0-9a-f]{64}$" value)))

(define (git-sha? value)
  (and (string? value) (regexp-match? #px"^[0-9a-f]{40}$" value)))

(define (final-auth-path)
  (or (current-stage-a-final-auth-path) (build-path (current-directory) final-grant-relative)))

(define (final-consumption-path)
  (or (current-stage-a-final-consumption-path)
      (build-path (current-directory) final-consumption-relative)))

(define (recovery-auth-path)
  (or (current-stage-a-recovery-auth-path) (build-path (current-directory) recovery-grant-relative)))

(define (recovery-review-path)
  (or (current-stage-a-recovery-review-path)
      (build-path (current-directory) recovery-review-relative)))

(define (recovery-consumption-path)
  (or (current-stage-a-recovery-consumption-path)
      (build-path (current-directory) recovery-consumption-relative)))

(define (read-record path code)
  (unless (file-exists? path)
    (fail code "authorization record not found" path))
  (define r (call-with-input-file path read-json))
  (unless (hash? r)
    (fail code "authorization record is not a JSON object" path))
  r)

(define (authorization-flags! r code keys)
  (for ([key (in-list keys)])
    (unless (eq? (hash-ref r key #f) #t)
      (fail code "authorization flag is missing or false" key))))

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
               (> (iso-utc->seconds (hash-ref r 'expiry_utc)) (stage-a-now-seconds))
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
(define (load-fresh-authorization!
         #:manifest [manifest-path
                     (build-path (current-directory)
                                 ".planning/v10307-research/STAGE-A-MANIFEST-v5.json")])
  (define path
    (or (current-stage-a-fresh-auth-path)
        (build-path (current-directory)
                    ".planning/v10307-research/STAGE-A-FRESH-AUTHORIZATION.json")))
  (define r (read-record path 'fresh-authorization-required))
  (define manifest-data (call-with-input-file manifest-path read-json))
  (define manifest-auth (hash-ref manifest-data 'authorization #f))
  (define grant-seconds
    (and (string? (hash-ref r 'grant_utc #f)) (iso-utc->seconds (hash-ref r 'grant_utc))))
  (define expiry-seconds
    (and (string? (hash-ref r 'expiry_utc #f)) (iso-utc->seconds (hash-ref r 'expiry_utc))))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (define implementation (hash-ref r 'qualified_implementation_sha256 #f))
  (define implementation-ok?
    (or (equal? head implementation)
        (and
         (git-sha? implementation)
         (zero?
          (system*/exit-code git-executable "merge-base" "--is-ancestor" implementation "HEAD")))))
  (define caps (hash-ref r 'net_ceilings #f))
  (define historical (hash-ref r 'historical_accounting #f))
  (authorization-flags! r
                        'fresh-authorization-required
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
  (unless (and (hash? r)
               (equal? (hash-ref r 'schema #f) fresh-authorization-schema)
               (sha256-hex? (hash-ref r 'manifest_sha256 #f))
               (equal? (hash-ref r 'manifest_sha256) (manifest-sha256 manifest-path))
               (git-sha? implementation)
               implementation-ok?
               (equal? (hash-ref r 'qualified_implementation_sha256)
                       (hash-ref manifest-auth 'qualified_implementation_sha256 #f))
               (equal? (hash-ref r 'grant_utc) (hash-ref manifest-auth 'granted_utc #f))
               (equal? (hash-ref r 'expiry_utc) (hash-ref manifest-auth 'expiry_utc #f))
               (equal? (hash-ref r 'scope #f) "Stage A only")
               (equal? (hash-ref r 'grant_unix #f) grant-seconds)
               (equal? (hash-ref r 'expiry_unix #f) expiry-seconds)
               (= (hash-ref r 'duration_seconds #f) 86400)
               (= (- expiry-seconds grant-seconds) 86400)
               (> expiry-seconds (stage-a-now-seconds))
               (hash? caps)
               (positive-int? (hash-ref caps 'runs #f))
               (= (hash-ref caps 'runs) 4)
               (positive-int? (hash-ref caps 'total_tokens #f))
               (<= (hash-ref caps 'total_tokens) max-total-tokens)
               (positive-int? (hash-ref caps 'physical_provider_requests #f))
               (<= (hash-ref caps 'physical_provider_requests) max-physical-requests)
               (positive-int? (hash-ref caps 'cumulative_model_time_ms #f))
               (<= (hash-ref caps 'cumulative_model_time_ms) max-model-time-ms)
               (positive-int? (hash-ref caps 'total_elapsed_ms #f))
               (<= (hash-ref caps 'total_elapsed_ms) max-elapsed-ms)
               (positive-int? (hash-ref caps 'per_run_tokens #f))
               (<= (hash-ref caps 'per_run_tokens) max-per-run-tokens)
               (positive-int? (hash-ref caps 'per_run_requests #f))
               (<= (hash-ref caps 'per_run_requests) max-per-run-requests)
               (hash? historical)
               (positive-int? (hash-ref historical 'preserve_measured_tokens #f))
               (eq? (hash-ref historical 'preserve_all_seven_unresolved_rows #f) #t)
               (eq? (hash-ref historical 'do_not_erase_or_reinterpret #f) #t)
               (eq? (hash-ref historical 'no_fabricated_settlement #f) #t))
    (fail 'fresh-authorization-required "fresh Stage A authorization is invalid or expired" path))
  r)

(define git-executable (or (find-executable-path "git") "/usr/bin/git"))

(define (git-output . args)
  (with-output-to-string (lambda ()
                           (unless (zero? (apply system*/exit-code git-executable args))
                             (fail 'git-failed "git command failed" args)))))

(define (verify-head-lineage! manifest [implementation expected-base-head])
  (define base (hash-ref manifest 'base_head #f))
  (unless (equal? base implementation)
    (fail 'manifest-base-head "manifest base head is not the authorized implementation" base))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (unless (equal? head implementation)
    ;; The reviewed driver merges on top of the authorized implementation.
    ;; Accept descendants, never an unrelated or older tree.
    (unless (zero?
             (system*/exit-code git-executable "merge-base" "--is-ancestor" implementation "HEAD"))
      (fail 'head-lineage "merged head is not a descendant of the authorized implementation"))))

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

;; Fresh, separately accounted campaign allocation. The reviewed record is
;; the authority; only generic schema and absolute guardrails are pinned here.
(define (validate-fresh-manifest!
         [path (build-path (current-directory) ".planning/v10307-research/STAGE-A-MANIFEST-v5.json")])
  (define record (load-fresh-authorization! #:manifest path))
  (define sha (manifest-sha256 path))
  (define manifest (call-with-input-file path read-json))
  (define auth (hash-ref manifest 'authorization #f))
  (define terms (and auth (hash-ref auth 'billing_terms #f)))
  (define historical (hash-ref record 'historical_accounting))
  (unless (and (equal? (hash-ref manifest 'schema #f) "q-v10307-stage-a-manifest-v5")
               (equal? (hash-ref manifest 'base_head #f) expected-base-head)
               (verify-head-lineage! manifest expected-base-head)
               (hash? auth)
               (string? (hash-ref auth 'grant_record #f))
               (equal? (hash-ref auth 'granted_utc #f) (hash-ref record 'grant_utc))
               (equal? (hash-ref auth 'expiry_utc #f) (hash-ref record 'expiry_utc))
               (equal? (hash-ref auth 'scope #f) "Stage A only")
               (eq? (hash-ref auth 'fresh_allocation #f) #t)
               (equal? (hash-ref auth 'qualified_implementation_sha256 #f)
                       (hash-ref record 'qualified_implementation_sha256))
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
  (define auth-caps (hash-ref record 'net_ceilings))
  (define (cap-ok? key)
    (define value (hash-ref caps key #f))
    (define authorized (hash-ref auth-caps key #f))
    (and (positive-int? value) (positive-int? authorized) (<= value authorized)))
  (unless (andmap cap-ok?
                  '(runs total_tokens
                         physical_provider_requests
                         cumulative_model_time_ms
                         total_elapsed_ms
                         per_run_tokens
                         per_run_requests))
    (fail 'fresh-ceilings "fresh Stage A ceilings exceed the authorized record"))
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
               (equal? (hash-ref prior 'physical_requests #f)
                       (hash-ref historical 'preserve_physical_requests #f))
               (equal? (hash-ref prior 'credentialed_requests #f)
                       (hash-ref historical 'preserve_credentialed_requests #f))
               (equal? (hash-ref prior 'observed_tokens #f)
                       (hash-ref historical 'preserve_measured_tokens #f))
               (equal? (hash-ref prior 'unresolved_harness_rows #f)
                       (hash-ref historical 'preserve_unresolved_rows #f))
               (equal? (hash-ref prior 'unresolved_encumbered_tokens #f)
                       (hash-ref historical 'preserve_encumbered_tokens #f)))
    (fail 'prior-consumption "historical consumption is not separately preserved"))
  (unless (equal? (hash-ref (hash-ref manifest 'evidence_policy #f) 'allowed_live_class #f)
                  "controlled-real-model")
    (fail 'evidence-policy "evidence policy mismatch"))
  (values manifest sha record backend))

;; Independently reviewed final allocation. No campaign-specific digest,
;; timestamp or historical count is pinned here; every such value comes from
;; the reviewed authorization record and is cross-bound to the manifest.
(define (positive-int? v)
  (and (integer? v) (positive? v)))

(define (load-final-authorization! #:manifest [manifest-path #f])
  (define path (final-auth-path))
  (define r (read-record path 'final-authorization-required))
  (define grant-seconds
    (and (string? (hash-ref r 'grant_utc #f)) (iso-utc->seconds (hash-ref r 'grant_utc))))
  (define expiry-seconds
    (and (string? (hash-ref r 'expiry_utc #f)) (iso-utc->seconds (hash-ref r 'expiry_utc))))
  (define manifest-digest (hash-ref r 'manifest_sha256 #f))
  (define implementation (hash-ref r 'qualified_implementation_sha256 #f))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (define implementation-ok?
    (or (equal? head implementation)
        (and
         (git-sha? implementation)
         (zero?
          (system*/exit-code git-executable "merge-base" "--is-ancestor" implementation "HEAD")))))
  (define caps (hash-ref r 'net_ceilings #f))
  (define historical (hash-ref r 'historical_accounting #f))
  (define review (hash-ref r 'review #f))
  (define review-relative (and (hash? review) (hash-ref review 'review_record #f)))
  (define review-path
    (or (current-stage-a-final-review-path)
        (and (string? review-relative) (build-path (current-directory) review-relative))))
  (define review-text
    (and review-path (file-exists? review-path) (call-with-input-file review-path port->string)))
  (authorization-flags! r
                        'final-authorization-required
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
  (unless (and (equal? (hash-ref r 'schema #f) final-authorization-schema)
               (equal? (hash-ref r 'source #f) "owner")
               (equal? (hash-ref r 'owner #f) "coinerd")
               (equal? (hash-ref r 'scope #f) "Stage A only")
               grant-seconds
               expiry-seconds
               (= (hash-ref r 'grant_unix #f) grant-seconds)
               (= (hash-ref r 'expiry_unix #f) expiry-seconds)
               (= (hash-ref r 'duration_seconds #f) 86400)
               (= (- expiry-seconds grant-seconds) 86400)
               (> expiry-seconds (stage-a-now-seconds))
               (sha256-hex? manifest-digest)
               (or (not manifest-path) (equal? manifest-digest (manifest-sha256 manifest-path)))
               (git-sha? implementation)
               implementation-ok?
               (hash? caps)
               (positive-int? (hash-ref caps 'runs #f))
               (= (hash-ref caps 'runs) 4)
               (positive-int? (hash-ref caps 'total_tokens #f))
               (<= (hash-ref caps 'total_tokens) max-total-tokens)
               (positive-int? (hash-ref caps 'physical_provider_requests #f))
               (<= (hash-ref caps 'physical_provider_requests) max-physical-requests)
               (positive-int? (hash-ref caps 'cumulative_model_time_ms #f))
               (<= (hash-ref caps 'cumulative_model_time_ms) max-model-time-ms)
               (positive-int? (hash-ref caps 'total_elapsed_ms #f))
               (<= (hash-ref caps 'total_elapsed_ms) max-elapsed-ms)
               (positive-int? (hash-ref caps 'per_run_tokens #f))
               (<= (hash-ref caps 'per_run_tokens) max-per-run-tokens)
               (positive-int? (hash-ref caps 'per_run_requests #f))
               (<= (hash-ref caps 'per_run_requests) max-per-run-requests)
               (equal? (map (lambda (x) (string->symbol (format "~a" (hash-ref x 'arm #f))))
                            (hash-ref r 'runs #f))
                       '(B T T B))
               (hash? historical)
               (positive-int? (hash-ref historical 'physical_requests #f))
               (positive-int? (hash-ref historical 'credentialed_requests #f))
               (positive-int? (hash-ref historical 'observed_tokens #f))
               (positive-int? (hash-ref historical 'unresolved_rows #f))
               (positive-int? (hash-ref historical 'encumbered_tokens #f))
               (eq? (hash-ref historical 'preserve_all_rows #f) #t)
               (eq? (hash-ref historical 'do_not_erase_or_reinterpret #f) #t)
               (eq? (hash-ref historical 'no_fabricated_settlement #f) #t)
               (hash? review)
               (string? review-relative)
               (sha256-hex? (hash-ref review 'review_sha256 #f))
               (equal? (hash-ref review 'review_sha256) (sha256-file review-path))
               (equal? (hash-ref review 'decision #f) "APPROVED")
               (string? (hash-ref review 'reviewer #f))
               (string? review-text)
               (string-contains? review-text "Decision: APPROVED")
               (string-contains? review-text manifest-digest))
    (fail 'final-authorization-required
          "final Stage A authorization record, review or binding is invalid"
          path))
  r)

(define (check-final-authorization-unused!)
  (define path (final-consumption-path))
  (when (file-exists? path)
    (fail 'final-authorization-consumed
          "final Stage A authorization has already been consumed"
          path)))

(define (consume-final-authorization! sha)
  (check-final-authorization-unused!)
  (define path (final-consumption-path))
  (define parent (or (path-only path) (current-directory)))
  (make-directory* parent)
  (call-with-output-file path
                         #:exists 'error
                         (lambda (o)
                           (write-json (hasheq 'authorization_sha256
                                               (manifest-sha256 (final-auth-path))
                                               'manifest_sha256
                                               sha
                                               'consumed_utc
                                               (format "~a" (current-seconds))
                                               'single_use
                                               #t)
                                       o)
                           (newline o))))

(define (validate-final-manifest!
         [path
          (build-path (current-directory) ".planning/v10307-research/STAGE-A-MANIFEST-FINAL.json")])
  (define auth (load-final-authorization! #:manifest path))
  (define sha (manifest-sha256 path))
  (define manifest (call-with-input-file path read-json))
  (define implementation (hash-ref auth 'qualified_implementation_sha256))
  (define grant (hash-ref manifest 'authorization #f))
  (define terms (and grant (hash-ref grant 'billing_terms #f)))
  (define caps (hash-ref manifest 'ceilings #f))
  (define auth-caps (hash-ref auth 'net_ceilings))
  (define historical (hash-ref auth 'historical_accounting))
  (define (cap-ok? key)
    (define value (hash-ref caps key #f))
    (define authorized (hash-ref auth-caps key #f))
    (and (positive-int? value) (positive-int? authorized) (<= value authorized)))
  (unless (and (equal? (hash-ref manifest 'schema #f) final-manifest-schema)
               (equal? (hash-ref manifest 'base_head #f) expected-base-head)
               (verify-head-lineage! manifest expected-base-head)
               (hash? grant)
               (equal? (hash-ref grant 'grant_record #f) final-grant-relative)
               (equal? (hash-ref grant 'granted_utc #f) (hash-ref auth 'grant_utc))
               (equal? (hash-ref grant 'expiry_utc #f) (hash-ref auth 'expiry_utc))
               (equal? (hash-ref grant 'scope #f) "Stage A only")
               (eq? (hash-ref grant 'fresh_allocation #f) #t)
               (equal? (hash-ref grant 'qualified_implementation_sha256 #f) implementation)
               (string? (hash-ref grant 'zai_written_confirmation #f))
               (hash? terms)
               (equal? (hash-ref terms 'route #f) "zai-coding-plan")
               (equal? (hash-ref terms 'stage_a_model #f) "glm-5.3-flash")
               (equal? (hash-ref terms 'overage_confirmation_utc #f) "2026-12-17T21:29:41Z")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "disabled")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no charging")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no paid fallback")
               (andmap cap-ok?
                       '(runs total_tokens
                              physical_provider_requests
                              cumulative_model_time_ms
                              total_elapsed_ms
                              per_run_tokens
                              per_run_requests)))
    (fail 'final-manifest "final Stage A manifest is not bound to its authorization"))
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
    (fail 'accounting "final accounting policy mismatch"))
  (define prior (hash-ref manifest 'prior_consumption #f))
  (unless (and (hash? prior)
               (eq? (hash-ref prior 'separate_accounting #f) #t)
               (eq? (hash-ref prior 'new_allocation_separate #f) #t)
               (eq? (hash-ref prior 'reconciliation_required_before_dispatch #f) #t)
               (equal? (hash-ref prior 'physical_requests #f)
                       (hash-ref historical 'physical_requests))
               (equal? (hash-ref prior 'credentialed_requests #f)
                       (hash-ref historical 'credentialed_requests))
               (equal? (hash-ref prior 'observed_tokens #f) (hash-ref historical 'observed_tokens))
               (equal? (hash-ref prior 'unresolved_harness_rows #f)
                       (hash-ref historical 'unresolved_rows))
               (equal? (hash-ref prior 'unresolved_encumbered_tokens #f)
                       (hash-ref historical 'encumbered_tokens)))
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

;; Non-consuming campaign-root preflight. The private authority store refuses
;; roots inside project/control source; check that before consuming an allocation.
(define-runtime-path q-source-root "../..")
(define (path-within? path base)
  (define p (explode-path (simplify-path path #f)))
  (define b (explode-path (simplify-path base #f)))
  (and (<= (length b) (length p)) (equal? b (take p (length b)))))
(define (verify-campaign-root! workspace)
  (unless (complete-path? workspace)
    (error 'v10307-live "absolute campaign workspace required" workspace))
  (define root (simplify-path workspace #f))
  (when (or (path-within? root (current-directory)) (path-within? root q-source-root))
    (error 'v10307-live "campaign authority root is inside project/control source" root))
  ;; Refuse any git checkout ancestor, including other worktrees, not just the
  ;; currently executing source root.
  (let checkout-loop ([p root])
    (define marker (build-path p ".git"))
    (when (or (file-exists? marker) (directory-exists? marker) (link-exists? marker))
      (error 'v10307-live "campaign workspace is inside a source checkout" root))
    (define-values (base _name _dir?) (split-path p))
    (when (path? base)
      (checkout-loop base)))
  (make-directory* root)
  (file-or-directory-permissions root #o700)
  (parameterize ([current-supplemental-authority-root root])
    (root!))
  root)

;; Provision both campaign roots and their work sandboxes, including the sealed
;; ledgers, before a live authorization is consumed. A local filesystem or
;; ledger failure must not burn the single-use marker.
(define (provision-campaign! root workspace-key)
  (define campaign-root (build-path root workspace-key))
  (define sandbox (build-path root (string-append workspace-key "-work")))
  (make-directory* campaign-root)
  (file-or-directory-permissions campaign-root #o700)
  (make-directory* sandbox)
  (file-or-directory-permissions sandbox #o700)
  ;; Provisioning is idempotent: a non-consuming preflight may have already
  ;; initialized the sealed ledger for this workspace before authorization.
  ;; Never reinitialize an existing ledger; reload it and fail closed if it is
  ;; malformed or unreadable.
  (unless (file-exists? (build-path campaign-root "campaign.json"))
    (initialize-campaign! campaign-root))
  ;; Reload the sealed ledger now so malformed/permission failures are
  ;; non-consuming prerequisites too.
  (campaign-state campaign-root)
  (void))

(define (run-stage-a! #:workspace workspace
                      #:manifest [manifest-path
                                  (build-path (current-directory)
                                              ".planning/v10307-research/STAGE-A-MANIFEST.json")])
  (define final?
    (and (file-exists? manifest-path)
         (equal? (hash-ref (call-with-input-file manifest-path read-json) 'schema #f)
                 final-manifest-schema)))
  (define fresh? (and (not final?) (string=? (manifest-sha256 manifest-path) fresh-sha)))
  (define-values (manifest sha auth backend)
    (cond
      [final? (validate-final-manifest! manifest-path)]
      [fresh? (validate-fresh-manifest! manifest-path)]
      [else (validate-manifest! manifest-path)]))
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
  (when (and (not final?)
             (not fresh?)
             (not simulated?)
             (hash-ref (hash-ref manifest 'authorization) 'renewal_required #f))
    (load-renewal!))
  (when (and peer
             (not (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]{1,5}/api/coding/paas/v4$" peer)))
    (fail 'simulation-peer "loopback simulation peer must be a localhost endpoint" peer))
  ;; The campaign authority root must be outside project/control source. Check
  ;; this before consuming the allocation, not during campaign initialization.
  (define campaign-root (verify-campaign-root! workspace))
  (for ([pair (in-list (list (cons "C1-W-BF-AB-1" '(B T)) (cons "C1-W-BF-BA-2" '(T B))))])
    (provision-campaign! campaign-root (car pair)))
  (define target (or peer endpoint))
  ;; Credential/configuration availability is a non-consuming prerequisite.
  ;; Resolve it before writing the single-use marker so a local setup failure
  ;; cannot burn the allocation. The key is never logged or exported.
  (define key
    (if simulated?
        "loopback"
        ((or (current-stage-a-credential-loader) load-live-credential!) model)))
  ;; Live final allocation is single-use. Consume only after every
  ;; non-consuming prerequisite above has succeeded, and before any network
  ;; dispatch; simulated fixtures never consume a real authorization.
  (when (and final? (not simulated?))
    (consume-final-authorization! sha))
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
        (define root (build-path campaign-root workspace-key))
        (define sandbox (build-path campaign-root (string-append workspace-key "-work")))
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
                              (map symbol->string arms)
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
  (define final-records (reverse records))
  (define run-count
    (for/sum ([pair (in-list final-records)])
             (length (hash-ref (hash-ref pair 'result) 'records '()))))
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
          final-records
          'run-count
          run-count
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

;; Single-arm recovery gate. Every campaign-specific digest, timestamp and
;; accounting value comes from independently reviewed records; this manifest
;; never authorizes itself.
(define (check-external-read-only-root! path who)
  (unless (complete-path? path)
    (fail who "absolute campaign workspace required" path))
  (define clean (simplify-path path #f))
  (when (or (path-within? clean (current-directory)) (path-within? clean q-source-root))
    (fail who "campaign authority root is inside project/control source" clean))
  (let checkout-loop ([p clean])
    (define marker (build-path p ".git"))
    (when (or (file-exists? marker) (directory-exists? marker) (link-exists? marker))
      (fail who "campaign workspace is inside a source checkout" clean))
    (define-values (base _name _dir?) (split-path p))
    (when (path? base)
      (checkout-loop base)))
  clean)

(define (load-recovery-authorization! #:manifest [manifest-path #f])
  (define path (recovery-auth-path))
  (define r (read-record path 'recovery-authorization-required))
  (define grant-seconds
    (and (string? (hash-ref r 'grant_utc #f)) (iso-utc->seconds (hash-ref r 'grant_utc))))
  (define expiry-seconds
    (and (string? (hash-ref r 'expiry_utc #f)) (iso-utc->seconds (hash-ref r 'expiry_utc))))
  (define manifest-digest (hash-ref r 'manifest_sha256 #f))
  (define implementation (hash-ref r 'qualified_implementation_sha256 #f))
  (define head (or (current-stage-a-head) (string-trim (git-output "rev-parse" "HEAD"))))
  (define implementation-ok?
    (or (equal? head implementation)
        (and
         (git-sha? implementation)
         (zero?
          (system*/exit-code git-executable "merge-base" "--is-ancestor" implementation "HEAD")))))
  (define caps (hash-ref r 'net_ceilings #f))
  (define review (hash-ref r 'review #f))
  (define review-relative (and (hash? review) (hash-ref review 'review_record #f)))
  (define review-path
    (or (current-stage-a-recovery-review-path)
        (and (string? review-relative) (build-path (current-directory) review-relative))))
  (define review-text
    (and review-path (file-exists? review-path) (call-with-input-file review-path port->string)))
  (authorization-flags! r
                        'recovery-authorization-required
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
                                           no_replacement_runs
                                           single_arm_recovery_only
                                           no_repetition_of_retained_runs
                                           preserve_invalid_attempt))
  (unless (and (equal? (hash-ref r 'schema #f) recovery-authorization-schema)
               (equal? (hash-ref r 'source #f) "owner")
               (equal? (hash-ref r 'owner #f) "coinerd")
               (equal? (hash-ref r 'scope #f) "Stage A recovery only")
               grant-seconds
               expiry-seconds
               (= (hash-ref r 'grant_unix #f) grant-seconds)
               (= (hash-ref r 'expiry_unix #f) expiry-seconds)
               (= (hash-ref r 'duration_seconds #f) 86400)
               (= (- expiry-seconds grant-seconds) 86400)
               (> expiry-seconds (stage-a-now-seconds))
               (sha256-hex? manifest-digest)
               (or (not manifest-path) (equal? manifest-digest (manifest-sha256 manifest-path)))
               (git-sha? implementation)
               implementation-ok?
               (equal? caps recovery-caps)
               (list? (hash-ref r 'runs #f))
               (= 1 (length (hash-ref r 'runs)))
               (equal? (hash-ref (car (hash-ref r 'runs)) 'arm #f) "B")
               (= (hash-ref (car (hash-ref r 'runs)) 'replicate #f) 2)
               (hash? (hash-ref r 'source_campaign #f))
               (hash? (hash-ref r 'retained_evidence #f))
               (hash? review)
               (string? review-relative)
               (sha256-hex? (hash-ref review 'review_sha256 #f))
               (equal? (hash-ref review 'review_sha256) (sha256-file review-path))
               (equal? (hash-ref review 'decision #f) "APPROVED")
               (string? (hash-ref review 'reviewer #f))
               (string? review-text)
               (string-contains? review-text "Decision: APPROVED")
               (string-contains? review-text manifest-digest))
    (fail 'recovery-authorization-required
          "recovery authorization record, review or binding is invalid"
          path))
  r)

(define (check-recovery-authorization-unused!)
  (define path (recovery-consumption-path))
  (when (file-exists? path)
    (fail 'recovery-authorization-consumed
          "single-arm recovery authorization has already been consumed"
          path)))

(define (consume-recovery-authorization! sha)
  (check-recovery-authorization-unused!)
  (define path (recovery-consumption-path))
  (define parent (or (path-only path) (current-directory)))
  (make-directory* parent)
  (call-with-output-file path
                         #:exists 'error
                         (lambda (o)
                           (write-json (hasheq 'authorization_sha256
                                               (manifest-sha256 (recovery-auth-path))
                                               'manifest_sha256
                                               sha
                                               'consumed_utc
                                               (format "~a" (current-seconds))
                                               'single_use
                                               #t)
                                       o)
                           (newline o))))

(define (validate-recovery-manifest!
         [path
          (build-path (current-directory)
                      ".planning/v10307-research/STAGE-A-MANIFEST-RECOVERY.json")])
  (define auth (load-recovery-authorization! #:manifest path))
  (define sha (manifest-sha256 path))
  (define manifest (call-with-input-file path read-json))
  (define implementation (hash-ref auth 'qualified_implementation_sha256))
  (define source (hash-ref manifest 'source_campaign #f))
  (define retained (hash-ref manifest 'retained_evidence #f))
  (unless (and (equal? (hash-ref manifest 'schema #f) recovery-manifest-schema)
               (equal? (hash-ref manifest 'base_head #f) expected-base-head)
               (verify-head-lineage! manifest expected-base-head)
               (hash? source)
               (equal? source (hash-ref auth 'source_campaign))
               (hash? retained)
               (equal? retained (hash-ref auth 'retained_evidence)))
    (fail 'recovery-manifest "recovery manifest is not bound to its authorization"))
  (define grant (hash-ref manifest 'authorization #f))
  (define terms (and grant (hash-ref grant 'billing_terms #f)))
  (unless (and (hash? grant)
               (equal? (hash-ref grant 'grant_record #f) recovery-grant-relative)
               (equal? (hash-ref grant 'granted_utc #f) (hash-ref auth 'grant_utc))
               (equal? (hash-ref grant 'expiry_utc #f) (hash-ref auth 'expiry_utc))
               (equal? (hash-ref grant 'scope #f) "Stage A recovery only")
               (eq? (hash-ref grant 'fresh_allocation #f) #t)
               (equal? (hash-ref grant 'qualified_implementation_sha256 #f) implementation)
               (string? (hash-ref grant 'zai_written_confirmation #f))
               (hash? terms)
               (equal? (hash-ref terms 'route #f) "zai-coding-plan")
               (equal? (hash-ref terms 'stage_a_model #f) "glm-5.3-flash")
               (equal? (hash-ref terms 'overage_confirmation_utc #f) "2026-12-17T21:29:41Z")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "disabled")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no charging")
               (string-contains? (format "~a" (hash-ref terms 'overage #f)) "no paid fallback"))
    (fail 'recovery-grant "recovery manifest grant mismatch"))
  (define caps (hash-ref manifest 'ceilings #f))
  (unless (and (hash? caps) (equal? caps recovery-caps))
    (fail 'recovery-ceilings "recovery manifest ceilings mismatch"))
  (define backend (hash-ref manifest 'backend #f))
  (unless (and (hash? backend)
               (equal? (hash-ref backend 'endpoint #f) endpoint)
               (equal? (hash-ref backend 'model #f) "glm-5.3-flash")
               (equal? (hash-ref backend 'provider_name #f) "openai-compatible")
               (equal? (hash-ref backend 'thinking #f) (hasheq 'type "enabled"))
               (equal? (hash-ref backend 'reasoning_effort #f) "low")
               (eq? (hash-ref backend 'fallback #f) #f))
    (fail 'recovery-backend "recovery backend pin mismatch"))
  (define runs (hash-ref manifest 'runs #f))
  (unless (and (list? runs)
               (= 1 (length runs))
               (equal? (hash-ref (car runs) 'arm #f) "B")
               (= (hash-ref (car runs) 'replicate #f) 2)
               (equal? (hash-ref (car runs) 'comparison #f) "C1")
               (equal? (hash-ref (car runs) 'workload #f) "W-BF")
               (eq? (hash-ref (car runs) 'interrupted #f) #t))
    (fail 'recovery-runs "recovery run manifest mismatch"))
  (define accounting (hash-ref manifest 'accounting #f))
  (unless (and (hash? accounting)
               (eq? (hash-ref accounting 'include_failed_attempts #f) #t)
               (eq? (hash-ref accounting 'quota_only #f) #t)
               (eq? (hash-ref accounting 'monetary_calculation #f) #f)
               (eq? (hash-ref accounting 'paid_fallback #f) #f)
               (eq? (hash-ref accounting 'extra_usage_purchase #f) #f)
               (eq? (hash-ref accounting 'model_substitution #f) #f)
               (eq? (hash-ref accounting 'prior_consumption_separately #f) #t)
               (eq? (hash-ref accounting 'invalid_attempt_separately #f) #t)
               (eq? (hash-ref accounting 'recovery_separately #f) #t))
    (fail 'recovery-accounting "recovery accounting policy mismatch"))
  (define policy (hash-ref manifest 'evidence_policy #f))
  (unless (and (hash? policy)
               (equal? (hash-ref policy 'allowed_live_class #f) "controlled-real-model")
               (eq? (hash-ref policy 'combine_with_original #f) #f))
    (fail 'recovery-evidence-policy "recovery evidence policy mismatch"))
  ;; Original campaign and evidence are read-only and cross-bound by digest.
  (define source-root
    (check-external-read-only-root! (hash-ref source 'workspace #f) 'recovery-source))
  (define ledgers (hash-ref source 'ledgers #f))
  (unless (and (hash? ledgers)
               (= 2 (hash-count ledgers))
               (for/and ([key (in-list (list "C1-W-BF-AB-1" "C1-W-BF-BA-2"))])
                 (sha256-hex? (hash-ref ledgers key #f)))
               (equal? (hash-ref ledgers "C1-W-BF-AB-1")
                       (sha256-file (build-path source-root "C1-W-BF-AB-1" "campaign.json")))
               (equal? (hash-ref ledgers "C1-W-BF-BA-2")
                       (sha256-file (build-path source-root "C1-W-BF-BA-2" "campaign.json")))
               (sha256-hex? (hash-ref source 'consumed_authorization_sha256 #f))
               (sha256-hex? (hash-ref source 'execution_report_sha256 #f))
               (equal? (hash-ref source 'consumed_authorization_sha256)
                       (sha256-file (hash-ref source 'consumed_authorization_record #f)))
               (equal? (hash-ref source 'execution_report_sha256)
                       (sha256-file (hash-ref source 'execution_report_record #f))))
    (fail 'recovery-source "original campaign provenance is not bound"))
  (define invalid (hash-ref source 'invalid_run #f))
  (define bad-state (campaign-state (build-path source-root "C1-W-BF-BA-2")))
  (define bad-attempts
    (filter (lambda (r) (equal? "B" (hash-ref r 'arm #f))) (hash-ref bad-state 'attempts '())))
  (unless (and (hash? invalid)
               (equal? (hash-ref invalid 'workspace_key #f) "C1-W-BF-BA-2")
               (equal? (hash-ref invalid 'arm #f) "B")
               (equal? (hash-ref invalid 'classification #f) "invalid-experimental-execution")
               (string? (hash-ref invalid 'root_cause #f))
               (eq? (hash-ref invalid 'do_not_repeat #f) #t)
               (= (hash-ref invalid 'physical_requests #f) (length bad-attempts))
               (= (hash-ref invalid 'measured_tokens #f)
                  (for/sum ([r (in-list bad-attempts)])
                           (for/sum ([tokens (in-list (hash-ref r 'actual '(0 0)))]) tokens)))
               (not (hash-ref bad-state 'B #f))
               (zero? (hash-ref (campaign-totals bad-state "B") 'unresolved)))
    (fail 'recovery-invalid-run "invalid fourth run is not preserved as invalid"))
  (define retained-runs (and (hash? retained) (hash-ref retained 'runs #f)))
  (unless (and (list? retained-runs)
               (= 3 (length retained-runs))
               (hash? retained)
               (equal? (hash-ref retained 'evidence_class #f) "controlled-real-model"))
    (fail 'recovery-retained "retained evidence run set mismatch"))
  (for ([r (in-list retained-runs)])
    (define key (hash-ref r 'workspace_key #f))
    (define arm-string (hash-ref r 'arm #f))
    (define arm (string->symbol arm-string))
    (define state (campaign-state (build-path source-root key)))
    (define arm-state (hash-ref state arm #f))
    (define totals (campaign-totals state arm-string))
    (define attempts
      (filter (lambda (a) (equal? arm-string (hash-ref a 'arm #f))) (hash-ref state 'attempts '())))
    (unless (and (member key '("C1-W-BF-AB-1" "C1-W-BF-BA-2"))
                 (member arm-string '("B" "T"))
                 (hash? arm-state)
                 (equal? (hash-ref arm-state 'outcome #f) "verified-task-completion")
                 (= (hash-ref r 'requests #f) (hash-ref totals 'provider-quota))
                 (= (hash-ref r 'tokens #f)
                    (+ (hash-ref totals 'input-tokens) (hash-ref totals 'output-tokens)))
                 (= (hash-ref r 'reasoning_tokens #f)
                    (for/sum ([a (in-list attempts)]) (hash-ref a 'reasoning-tokens 0)))
                 (pair? (hash-ref arm-state 'checks '()))
                 (for/or ([c (in-list (hash-ref arm-state 'checks '()))])
                   (equal? (hash-ref c 'reason #f) "recheck"))
                 (for/and ([a (in-list attempts)])
                   (and (equal? (hash-ref a 'identity-disposition #f) "match")
                        (equal? (hash-ref (hash-ref a 'serialized #f) 'model #f) "glm-5.3-flash"))))
      (fail 'recovery-retained "retained run does not match its sealed ledger" key arm-string)))
  (values manifest sha auth backend))

(define (run-stage-a-recovery!
         #:workspace workspace
         #:manifest [manifest-path
                     (build-path (current-directory)
                                 ".planning/v10307-research/STAGE-A-MANIFEST-RECOVERY.json")])
  (define-values (manifest sha _auth backend) (validate-recovery-manifest! manifest-path))
  (define caps (hash-ref manifest 'ceilings))
  (define model (hash-ref backend 'model))
  (define peer (current-stage-a-peer))
  (define simulated? (and peer #t))
  (define evidence (if simulated? 'deterministic-fixture 'controlled-real-model))
  (when (and (current-stage-a-evidence) (not (eq? (current-stage-a-evidence) evidence)))
    (fail 'evidence-class
          "evidence override contradicts the dispatch transport"
          (current-stage-a-evidence)
          evidence))
  (when (and peer
             (not (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]{1,5}/api/coding/paas/v4$" peer)))
    (fail 'simulation-peer "loopback simulation peer must be a localhost endpoint" peer))
  (define campaign-root (verify-campaign-root! workspace))
  (define source-root
    (check-external-read-only-root! (hash-ref (hash-ref manifest 'source_campaign) 'workspace)
                                    'recovery-source))
  (when (equal? (simplify-path campaign-root #f) (simplify-path source-root #f))
    (fail 'recovery-workspace "recovery workspace must not overwrite the original campaign"))
  (provision-campaign! campaign-root recovery-workspace-key)
  (define key
    (if simulated?
        "loopback"
        ((or (current-stage-a-credential-loader) load-live-credential!) model)))
  (check-recovery-authorization-unused!)
  (unless simulated?
    (consume-recovery-authorization! sha))
  (define live-auth
    (hasheq 'endpoint
            (or peer endpoint)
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
  (define state #f)
  (define record #f)
  (with-handlers ([exn:fail? (lambda (e)
                               (fail 'stage-aborted
                                     (format "Recovery aborted after ~a runs: ~a"
                                             (if record 1 0)
                                             (exn-message e))))])
    (parameterize ([current-live-authorization live-auth])
      (define root (build-path campaign-root recovery-workspace-key))
      (define sandbox (build-path campaign-root (string-append recovery-workspace-key "-work")))
      (define outcome-box (box #f))
      (check-caps! '()
                   caps
                   (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started))))
      (set! record
            (parameterize ([current-directory sandbox]
                           [current-campaign-limits (manifest-limits caps '() started)])
              (run-c1-pair root
                           #:endpoint (or peer endpoint)
                           #:arms '(B)
                           #:settings (hasheq 'thinking
                                              (hash-ref backend 'thinking)
                                              'reasoning-effort
                                              (hash-ref backend 'reasoning_effort))
                           #:evidence-class evidence
                           #:progress-interrupt? #t
                           #:outcome-box outcome-box)))
      (for ([r (in-list (hash-ref record 'records '()))]
            #:unless (equal? (hash-ref r 'outcome #f) "verified-task-completion"))
        (fail 'outcome "Recovery run did not verify task completion" (hash-ref r 'outcome #f)))
      (set! state (campaign-state root))))
  (define source-ledgers (hash-ref (hash-ref manifest 'source_campaign) 'ledgers))
  (for ([key (in-list (list "C1-W-BF-AB-1" "C1-W-BF-BA-2"))])
    (unless (equal? (hash-ref source-ledgers key)
                    (sha256-file (build-path source-root key "campaign.json")))
      (fail 'source-mutated "original campaign ledger changed during recovery" key)))
  (define states (list state))
  (define serialized (verify-serialized! states))
  (define totals
    (check-caps! states
                 caps
                 (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started)))))
  (hasheq 'evidence-class
          (symbol->string evidence)
          'manifest-sha256
          sha
          'source-campaign
          (hash-ref manifest 'source_campaign)
          'retained-evidence
          (hash-ref manifest 'retained_evidence)
          'runs
          (list (hasheq 'workspace-key recovery-workspace-key 'arms '("B") 'result record))
          'run-count
          (length (hash-ref record 'records '()))
          'ceilings
          caps
          'totals
          totals
          'serialized-observations
          serialized
          'elapsed-ms
          (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) started)))
          'accounting-integrity
          #t
          'combine-with-original
          #f
          'limitations
          "Recovery evidence is reported separately from retained evidence; ABSTAIN is retained."))

(module+ main
  (require racket/cmdline)
  (define workspace #f)
  (define manifest-path #f)
  (define recovery? #f)
  (command-line
   #:program "q v1.03.07 Stage A controlled live driver"
   #:once-each [("--workspace") dir "Isolated Stage A workspace root" (set! workspace dir)]
   [("--manifest") path "Manifest to execute" (set! manifest-path path)]
   [("--recovery") "Execute the authorized single-arm recovery" (set! recovery? #t)]
   #:args ()
   (unless workspace
     (fail 'workspace "Stage A requires an isolated --workspace"))
   (define report
     (cond
       [recovery? (run-stage-a-recovery! #:workspace workspace #:manifest manifest-path)]
       [manifest-path (run-stage-a! #:workspace workspace #:manifest manifest-path)]
       [else (run-stage-a! #:workspace workspace)]))
   (define out
     (build-path workspace (if recovery? "stage-a-recovery-report.json" "stage-a-report.json")))
   (call-with-output-file out
                          #:exists 'truncate/replace
                          (lambda (o)
                            (write-json report o)
                            (newline o)))
   (displayln (format "Stage A complete: ~a runs, ~a tokens, ~a requests"
                      (hash-ref report 'run-count)
                      (for/sum ([t (in-list (hash-ref report 'totals))]) (hash-ref t 'tokens))
                      (for/sum ([t (in-list (hash-ref report 'totals))]) (hash-ref t 'requests))))))

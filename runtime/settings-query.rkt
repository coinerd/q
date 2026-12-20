#lang racket/base
;; runtime/settings-query.rkt — Settings query/accessor functions (F6b extraction)
;;
;; Pure query functions that read from q-settings struct.
;; Depends only on settings-core.rkt for the struct definition.
;;
;; STABILITY: public (re-exported through settings.rkt facade)

(require "settings-core.rkt"
         racket/contract
         racket/dict
         racket/hash
         racket/file
         racket/string
         racket/runtime-path
         "../util/config-paths.rkt")

;; v1.03.00 W2 activation surface. Plain provide because these are internal
;; query helpers consumed by the four feature-gate modules, not public CLI API.
(provide v103-activation-flag-keys
         v103-activation-setting
         v103-session-flag
         v103-session-feature-enabled?)

;; Resolve worker-main.rkt to an absolute path at compile time.
;; This ensures the execution plane works regardless of current-directory.
(define-runtime-path default-worker-main-rkt "../sandbox/worker-main.rkt")

(provide (contract-out
          [setting-ref (->* (q-settings? (or/c symbol? string?)) (any/c) any/c)]
          [setting-ref* (->* (q-settings? (listof any/c)) (any/c) any/c)]
          [provider-config (-> q-settings? (or/c symbol? string?) (or/c hash? #f))]
          [provider-names (-> q-settings? (listof symbol?))]
          [parallel-tools-enabled? (-> q-settings? boolean?)]
          [http-request-timeout (-> q-settings? number?)]
          [get-model-timeout (-> q-settings? string? symbol? (or/c number? #f))]
          [effective-request-timeout (-> q-settings? string? number?)]
          [warn-on-destructive? (-> q-settings? boolean?)]
          [security-config-from-settings (-> q-settings? hash?)]
          [setting-permission-mode (-> q-settings? (or/c 'strict 'permissive))]
          [default-session-dir (-> path-string?)]
          [default-project-dir (-> path?)]
          [session-dir-from-settings (-> q-settings? (or/c path-string? #f))]
          [project-dir-from-settings (-> q-settings? (or/c path-string? #f))]
          [trace-enabled? (-> q-settings? boolean?)]
          [trace-max-files (-> q-settings? exact-positive-integer?)]
          [steering-gentle-threshold (-> q-settings? number?)]
          [steering-strong-threshold (-> q-settings? number?)]
          [steering-hard-cap (-> q-settings? number?)]
          [steering-same-file-dedup? (-> q-settings? boolean?)]
          [credential-policy
           (-> q-settings? (or/c 'auto 'keychain-preferred 'keychain-required 'env-only))]
          [shell-risk-classifier (-> q-settings? (or/c 'regex 'structured 'both))]
          [setting-context-assembly-profile (-> q-settings? symbol?)]
          [setting-memory-injection-budget (-> q-settings? (or/c exact-positive-integer? #f))]
          [setting-memory-backend (-> q-settings? (or/c symbol? hash? #f))]
          [setting-memory-auto-extraction-enabled? (-> q-settings? boolean?)]
          [setting-memory-auto-extraction-min-confidence
           (-> q-settings? (and/c real? (between/c 0 1)))]
          [setting-memory-user-scope-enabled? (-> q-settings? boolean?)]
          [setting-memory-auto-reflection-enabled? (-> q-settings? boolean?)]
          [setting-memory-auto-reflection-min-items
           (-> q-settings? (and/c exact-positive-integer? (>=/c 2)))]
          [setting-reflection-prompt-enabled? (-> q-settings? boolean?)]
          [setting-auto-distillation-enabled? (-> q-settings? (or/c boolean? 'unset))]
          [execution-plane-enabled? (-> q-settings? boolean?)]
          [execution-plane-timeout-ms (-> q-settings? exact-positive-integer?)]
          [execution-plane-command (-> q-settings? (or/c string? #f))]
          [execution-plane-worker-args (-> q-settings? (listof string?))]
          [verifier-enabled? (-> q-settings? boolean?)]
          [verifier-model (-> q-settings? (or/c string? #f))]
          [verifier-risk-threshold (-> q-settings? symbol?)]
          [verifier-max-rework-iterations (-> q-settings? exact-positive-integer?)]
          [blackboard-enabled? (-> q-settings? boolean?)]
          [hot-swap-enabled? (-> q-settings? boolean?)]
          [auto-reload-enabled? (-> q-settings? boolean?)]
          [mcp-enabled? (-> q-settings? boolean?)]
          [mcp-server-enabled? (-> q-settings? boolean?)]
          [mcp-server-transport (-> q-settings? string?)]
          [mcp-client-servers (-> q-settings? (listof any/c))]
          [broker-enabled? (-> q-settings? boolean?)]
          [broker-remote-host (-> q-settings? string?)]
          [broker-remote-port (-> q-settings? exact-positive-integer?)]
          [broker-cert-dir (-> q-settings? string?)]
          [broker-capability-secret (-> q-settings? (or/c string? #f))]
          [gsd-worktree-isolation-enabled? (-> q-settings? boolean?)]
          [gsd-stall-soft-limit (-> (or/c q-settings? #f) (or/c exact-positive-integer? #f))]
          [gsd-stall-hard-limit (-> (or/c q-settings? #f) (or/c exact-positive-integer? #f))]
          [gsd-stall-window (-> (or/c q-settings? #f) (or/c exact-positive-integer? #f))]
          [gsd-stall-backstop (-> (or/c q-settings? #f) (or/c exact-positive-integer? #f))]
          [gsd-campaign-infra-retries (-> (or/c q-settings? #f) (or/c exact-nonnegative-integer? #f))]
          [gsd-campaign-infra-patience
           (-> (or/c q-settings? #f) (or/c exact-nonnegative-integer? #f))]
          [gsd-campaign-infra-max-delay
           (-> (or/c q-settings? #f) (or/c exact-nonnegative-integer? #f))]
          [gsd-campaign-max-cost (-> (or/c q-settings? #f) (or/c (and/c real? positive?) #f))]
          [gsd-campaign-max-tokens (-> (or/c q-settings? #f) (or/c exact-positive-integer? #f))]
          [gsd-notify-desktop-command (-> (or/c q-settings? #f) (or/c string? #f))]
          [gsd-notify-webhook-url (-> (or/c q-settings? #f) (or/c string? #f))]))

;; ============================================================
;; GSD stall-threshold defaults (v1.00.21 W1 — BUG-0044)
;;
;; Canonical source of the four watchdog thresholds. The runtime layer
;; owns config defaults; extensions/gsd/wave-executor.rkt re-exports
;; these under the STALL-*-DEFAULT names for its callers, so there is
;; exactly ONE place that defines 8/15/30/300.
;; ============================================================

(define STALL-SOFT-LIMIT-DEFAULT 8)
(define STALL-HARD-LIMIT-DEFAULT 15)
(define STALL-REPETITION-WINDOW-DEFAULT 30)
(define STALL-BACKSTOP-LIMIT-DEFAULT 300)

(provide STALL-SOFT-LIMIT-DEFAULT
         STALL-HARD-LIMIT-DEFAULT
         STALL-REPETITION-WINDOW-DEFAULT
         STALL-BACKSTOP-LIMIT-DEFAULT)

;; Query
;; ============================================================

;; Get a setting by key from merged settings.
;; Returns default if key not found.
(define (setting-ref settings key [default #f])
  (hash-ref (q-settings-merged settings) key default))

;; Get a nested setting by key path (list of keys).
;; e.g., (setting-ref* settings '(providers openai base-url))
;; Accepts both symbol and string keys.
;; Returns default if any step in the path is missing.
(define (setting-ref* settings key-path [default #f])
  (cond
    [(null? key-path) default]
    [else
     (define result (hash-nested-ref (q-settings-merged settings) key-path))
     (if (not-found? result) default result)]))

;; Get a specific provider's config hash.
;; Returns #f if provider not configured.
(define (provider-config settings provider-name)
  (setting-ref* settings (list 'providers provider-name)))

;; List configured provider names.
(define (provider-names settings)
  (define providers-hash (setting-ref settings 'providers (hash)))
  (hash-keys providers-hash))

;; ============================================================
;; Boolean coercion helper (v0.99.36 W8: extracted from 12 duplicated instances)
;; ============================================================

;; Coerce a raw config value to boolean.
;; Accepts: #t/#f, or strings "true"/"1"/"yes" (case-insensitive).
;; Returns the default for any other value.
(define (coerce-config-boolean raw [default #f])
  (cond
    [(boolean? raw) raw]
    [(string? raw) (and (member (string-downcase raw) '("true" "1" "yes")) #t)]
    [else default]))

;; ============================================================
;; Parallel execution setting
;; ============================================================

;; Whether tools may be executed in parallel within a batch.
;; Reads 'parallel-tools from merged settings, defaults to #f.
(define (parallel-tools-enabled? settings)
  (setting-ref settings 'parallel-tools #f))

;; ============================================================
;; HTTP request timeout setting
;; ============================================================

;; Overall HTTP request timeout in seconds (covers connection + response reading).
;; Defaults to 600 seconds (10 minutes).
;; v0.99.78 FIX: raised from 300s — reasoning models (deepseek-v4-flash, GLM)
;; can pause >5 min between thinking chunks; 300s fired spurious timeouts that
;; killed /go turns after retries (observed live).
(define (http-request-timeout settings)
  (setting-ref settings 'http-request-timeout 600))

;; ============================================================
;; Destructive command warning setting
;; ============================================================

;; Whether to emit a warning to stderr when destructive commands are detected.
;; Defaults to #f (no warning).
(define (warn-on-destructive? settings)
  (setting-ref settings 'warn-on-destructive #f))

;; ============================================================
;; GSD worktree isolation (v1.00.19 W2 — BUG-0028 S1)
;; Config key: gsd.worktree-isolation (project or global config.json).
;; Coerced strict boolean; absent key ⇒ #f (isolation stays OFF — the
;; v1.00.17 BUG-0028 hotfix default is preserved until the W6 bake).
;; Read by extensions/gsd/wave-executor.rkt via
;; project-gsd-worktree-isolation — do NOT read this from more than one
;; place (single wiring point at the executor composition root).
;; ============================================================
(define (gsd-worktree-isolation-enabled? settings)
  ;; Coerce strict boolean, fail closed on junk: only #t / "true" enable.
  (define raw (setting-ref* settings '(gsd worktree-isolation) #f))
  (cond
    [(boolean? raw) raw]
    [(string? raw) (string-ci=? raw "true")]
    [else #f]))

;; ============================================================
;; GSD stall-threshold settings (v1.00.21 W1 — BUG-0044)
;; Config keys: gsd.stall.soft-limit, gsd.stall.hard-limit,
;;              gsd.stall.window, gsd.stall.backstop
;;
;; Semantics per key (shared helper below):
;;   absent (or settings #f — nothing could be loaded)
;;                      → default (8/15/30/300)
;;   exact positive int → that value
;;   #f                 → #f (limit disabled; the watchdog treats
;;                          window #f as "use the default window")
;;   anything else      → default + a warning. A typo'd settings file
;;                        must NEVER crash a campaign mid-wave.
;; ============================================================

(define (stall-threshold-value key-path settings default)
  (cond
    [(not settings) default]
    [else
     (define raw (setting-ref* settings key-path default))
     (cond
       [(eq? raw #f) #f]
       [(exact-positive-integer? raw) raw]
       [else
        (log-warning "gsd.stall: key ~a has invalid value ~s — using default ~a"
                     (string-join (map symbol->string key-path) ".")
                     raw
                     default)
        default])]))

(define (gsd-stall-soft-limit settings)
  (stall-threshold-value '(gsd stall soft-limit) settings STALL-SOFT-LIMIT-DEFAULT))

(define (gsd-stall-hard-limit settings)
  (stall-threshold-value '(gsd stall hard-limit) settings STALL-HARD-LIMIT-DEFAULT))

(define (gsd-stall-window settings)
  (stall-threshold-value '(gsd stall window) settings STALL-REPETITION-WINDOW-DEFAULT))

(define (gsd-stall-backstop settings)
  (stall-threshold-value '(gsd stall backstop) settings STALL-BACKSTOP-LIMIT-DEFAULT))

;; ============================================================
;; GSD campaign infra-retry settings (BUG-0067)
;; Config keys: gsd.campaign-infra-retries (documented in policy.rkt
;; since v1.00.22 but never wired until BUG-0067),
;; gsd.campaign-infra-patience, gsd.campaign-infra-max-delay.
;;
;; Same never-crash semantics as the stall keys: absent (or #f
;; settings — nothing could be loaded) → #f (the resolver falls back
;; to the canonical parameter default); exact non-negative int → that
;; value; #f → #f; anything else → #f + a warning. A typo'd settings
;; file must NEVER crash a campaign mid-wave.
;; ============================================================

(define (infra-retry-setting-value key-path settings)
  (cond
    [(not settings) #f]
    [else
     (define raw (setting-ref* settings key-path #f))
     (cond
       [(eq? raw #f) #f]
       [(exact-nonnegative-integer? raw) raw]
       [else
        (log-warning "gsd.campaign-infra: key ~a has invalid value ~s — using the built-in default"
                     (string-join (map symbol->string key-path) ".")
                     raw)
        #f])]))

(define (gsd-campaign-infra-retries settings)
  (infra-retry-setting-value '(gsd campaign-infra-retries) settings))

(define (gsd-campaign-infra-patience settings)
  (infra-retry-setting-value '(gsd campaign-infra-patience) settings))

(define (gsd-campaign-infra-max-delay settings)
  (infra-retry-setting-value '(gsd campaign-infra-max-delay) settings))

;; ============================================================
;; GSD campaign budget ceilings (v1.00.22 W5 — BUG-0039)
;; Config keys: gsd.campaign.max-cost (positive real, USD),
;;              gsd.campaign.max-tokens (positive integer)
;; Absent key / #f settings → #f (ceiling disabled — the campaign
;; runs unbounded, exactly as before W5). A typo'd value logs a
;; warning and resolves to #f (disabled): a malformed settings file
;; must never crash or silently shrink a campaign. Strings are
;; coerced to numbers so hand-edited JSON keeps working.
;; Read by extensions/gsd/go-orchestrator.rkt at attempt boundaries
;; (budget-pause-violation?) — single wiring point.
;; ============================================================
(define (gsd-campaign-max-cost settings)
  (cond
    [(not settings) #f]
    [else
     (define raw (setting-ref* settings '(gsd campaign max-cost) #f))
     (define (valid? v)
       (and (real? v) (positive? v)))
     (cond
       [(eq? raw #f) #f]
       [(valid? raw) raw]
       [(string? raw)
        (define n (string->number raw))
        (if (valid? n) n #f)]
       [else
        (log-warning "gsd.campaign.max-cost: invalid value ~s — treating as disabled" raw)
        #f])]))

(define (gsd-campaign-max-tokens settings)
  (cond
    [(not settings) #f]
    [else
     (define raw (setting-ref* settings '(gsd campaign max-tokens) #f))
     (cond
       [(eq? raw #f) #f]
       [(exact-positive-integer? raw) raw]
       [(and (real? raw) (positive? raw)) (inexact->exact (floor raw))]
       [(string? raw)
        (define n (string->number raw))
        (cond
          [(exact-positive-integer? n) n]
          [(and (real? n) (positive? n)) (inexact->exact (floor n))]
          [else #f])]
       [else
        (log-warning "gsd.campaign.max-tokens: invalid value ~s — treating as disabled" raw)
        #f])]))

;; ============================================================
;; GSD campaign notification sinks (v1.00.22 W6 — BUG-0040)
;; Config keys: gsd.notify.desktop-command (shell command template;
;;              placeholders {message} {kind} {campaign} {wave}),
;;              gsd.notify.webhook-url (HTTP POST target for a small
;;              JSON payload).
;; Absent key / #f settings / junk value → #f (sink disabled) with a
;; ONE-TIME warning for junk: unknown or misconfigured sinks warn and
;; are skipped, never crash a campaign. The tmux sink needs no key
;; (active automatically under $TMUX); desktop/webhook are strictly
;; opt-in. Read by extensions/gsd/notify.rkt
;; (gsd-notify-sinks-from-settings) — single wiring point.
;; ============================================================
(define (gsd-notify-string-setting settings key-path what)
  (cond
    [(not settings) #f]
    [else
     (define raw (setting-ref* settings key-path #f))
     (cond
       [(eq? raw #f) #f]
       [(and (string? raw) (positive? (string-length (string-trim raw)))) (string-trim raw)]
       [else
        (log-warning "gsd.notify.~a: invalid value ~s — sink disabled" what raw)
        #f])]))

(define (gsd-notify-desktop-command settings)
  (gsd-notify-string-setting settings '(gsd notify desktop-command) 'desktop-command))

(define (gsd-notify-webhook-url settings)
  (gsd-notify-string-setting settings '(gsd notify webhook-url) 'webhook-url))

;; ============================================================
;; Security config loader (v0.25.2 — F3)
;; ============================================================

(define (security-config-from-settings settings)
  (define merged (q-settings-merged settings))
  (hasheq 'execution-policy-mode
          (hash-ref merged 'execution-policy (hash-ref merged 'execution-policy.mode #f))
          'execution-policy-allowed
          (hash-ref merged 'execution-policy.allowed '())
          'secret-scrub-extra-denylist
          (hash-ref merged 'secret-scrub.extra-denylist '())
          'secret-scrub-allowlist
          (hash-ref merged 'secret-scrub.allowlist '())
          'secret-scrub-patterns
          (hash-ref merged 'secret-scrub.patterns '())))

;; Permission mode is fail-closed: only the two documented values are
;; accepted, and missing or malformed values resolve to strict.
(define (setting-permission-mode settings)
  (define raw (setting-ref* settings '(security permission-mode) 'strict))
  (cond
    [(memq raw '(strict permissive)) raw]
    [(string? raw)
     (define mode (string->symbol (string-downcase raw)))
     (if (memq mode '(strict permissive)) mode 'strict)]
    [else 'strict]))

;; ============================================================
;; Sandbox settings — re-exported from util/sandbox-config.rkt
;; ============================================================

;; ============================================================
;; Defaults and derived paths
;; ============================================================

;; Default session directory: ~/.q/sessions
(define (default-session-dir)
  (build-path (global-config-dir) "sessions"))

;; Default project directory: current working directory
(define (default-project-dir)
  (current-directory))

;; Get session-dir from merged settings, falling back to default
(define (session-dir-from-settings settings)
  (or (setting-ref settings 'session-dir #f) (default-session-dir)))

;; Get project-dir from merged settings, falling back to default
(define (project-dir-from-settings settings)
  (or (setting-ref settings 'project-dir #f) (default-project-dir)))

;; ============================================================
;; Per-model timeout profiles (v0.14.2 Wave 3)
;; ============================================================

;; Get per-model timeout override for a specific timeout kind.
;; Config schema: { "timeouts": { "models": { "glm-5.1": { "request": 900 } } } }
;; Returns #f if no per-model override configured.
(define (get-model-timeout settings model-name timeout-key)
  (define model-overrides (setting-ref* settings `(timeouts models ,(string->symbol model-name)) #f))
  (and model-overrides (hash? model-overrides) (hash-ref model-overrides timeout-key #f)))

;; Get effective request timeout: per-model override or global default.
(define (effective-request-timeout settings model-name)
  (or (get-model-timeout settings model-name 'request) (http-request-timeout settings)))

;; ============================================================
;; Trace logging config (v0.15.0)
;; ============================================================

;; Is trace logging enabled? Reads logging.trace.enabled from config.
;; Default: #f (disabled — zero overhead when off)
(define (trace-enabled? settings)
  (define trace-cfg (setting-ref* settings '(logging trace) #f))
  (and (hash? trace-cfg) (hash-ref trace-cfg 'enabled #f)))

;; Maximum trace files to keep (rotation). Default: 10.
(define (trace-max-files settings)
  (define trace-cfg (setting-ref* settings '(logging trace) #f))
  (if (hash? trace-cfg)
      (hash-ref trace-cfg 'max-files 10)
      10))

;; ============================================================
;; Steering config (v0.18.0)
;; ============================================================

;; Gentle steering threshold. Default: 8 (raised from 5 in v0.18.0).
(define (steering-gentle-threshold settings)
  (setting-ref* settings '(steering gentle_threshold) 8))

;; Strong steering threshold. Default: 12 (raised from 7 in v0.18.0).
(define (steering-strong-threshold settings)
  (setting-ref* settings '(steering strong_threshold) 12))

;; Hard cap for steering. Default: 20 (raised from 12 in v0.18.0).
(define (steering-hard-cap settings)
  (setting-ref* settings '(steering hard_cap) 20))

;; Whether same-file dedup is enabled. Default: #t.
(define (steering-same-file-dedup? settings)
  (setting-ref* settings '(steering same_file_dedup) #t))

;; ============================================================
;; Context assembly profile (v0.79.0)
;; ============================================================

;; Context assembly profile from settings.
;; Reads (context-assembly profile) from merged settings.
;; Returns a symbol: off, observe, bounded, self-healing, or full.
;; Default: 'off.
(define (setting-context-assembly-profile settings)
  (define raw (setting-ref* settings '(context-assembly profile) "observe"))
  (define sym
    (if (symbol? raw)
        raw
        (string->symbol raw)))
  (if (memq sym '(off observe bounded self-healing full)) sym 'off))

;; v0.95.15 W4: Memory injection budget from settings
(define (setting-memory-injection-budget settings)
  (define raw (setting-ref* settings '(memory injection-budget) #f))
  (cond
    [(exact-positive-integer? raw) raw]
    [(string? raw)
     (define n (string->number raw))
     (if (exact-positive-integer? n) n #f)]
    [else #f]))

;; v0.95.16: Memory backend from settings (config.json)
;; Reads memory.memory-backend from config. Valid values:
;;   'hash, 'file-jsonl, #f (disabled)
;;   immutable hash spec for complex backends (v0.95.16 W4)
(define (setting-memory-backend settings)
  (define raw (setting-ref* settings '(memory backend) #f))
  (cond
    [(symbol? raw) (if (memq raw '(hash file-jsonl)) raw #f)]
    [(string? raw)
     (define sym (string->symbol raw))
     (if (memq sym '(hash file-jsonl)) sym #f)]
    [(and (hash? raw) (hash-has-key? raw 'type))
     ;; Complex backend spec — validate type field
     (define t (hash-ref raw 'type #f))
     (if (memq t '(chained external)) raw #f)]
    [else #f]))

;; v0.95.16 W1: Auto-extraction enabled from settings
;; Reads (memory auto-extraction enabled) from config.
;; Default: #f (disabled).
(define (setting-memory-auto-extraction-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(memory auto-extraction enabled) #f)))

;; v0.95.16 W1: Auto-extraction min-confidence from settings
;; Reads (memory auto-extraction min-confidence) from config.
;; Default: 0.5. Coerces strings to numbers.
(define (setting-memory-auto-extraction-min-confidence settings)
  (define raw (setting-ref* settings '(memory auto-extraction min-confidence) 0.5))
  (cond
    [(and (real? raw) (<= 0 raw 1)) raw]
    [(string? raw)
     (define n (string->number raw))
     (if (and (real? n) (<= 0 n 1)) n 0.5)]
    [else 0.5]))

;; v0.95.21 W1: User-scope enabled from settings
;; Reads (memory user-scope enabled) from config.
;; Default: #f (disabled).
(define (setting-memory-user-scope-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(memory user-scope enabled) #f)))

;; v0.95.21 W2: Auto-reflection enabled from settings
;; Reads (memory auto-reflection enabled) from config.
;; Default: #f (disabled).
(define (setting-memory-auto-reflection-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(memory auto-reflection enabled) #f)))

;; v0.95.21 W2: Auto-reflection min-items from settings
;; Reads (memory auto-reflection min-items) from config.
;; Default: 5. Must be >= 2.
(define (setting-memory-auto-reflection-min-items settings)
  (define raw (setting-ref* settings '(memory auto-reflection min-items) 5))
  (cond
    [(and (exact-positive-integer? raw) (>= raw 2)) raw]
    [(string? raw)
     (define n (string->number raw))
     (if (and (exact-positive-integer? n) (>= n 2)) n 5)]
    [else 5]))

;; v0.96.14: Reflection prompt enabled from settings
;; Reads (reflection-prompt-enabled) from config.
;; Default: #f (disabled).
(define (setting-reflection-prompt-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(reflection-prompt-enabled) #f)))

;; v0.96.14: Auto-distillation enabled from settings (overrides profile default)
;; Reads (auto-distillation-enabled) from config.
;; When not set, falls back to the context-assembly profile.
(define (setting-auto-distillation-enabled? settings)
  (define raw (setting-ref* settings '(auto-distillation-enabled) 'unset))
  (if (eq? raw 'unset)
      'unset
      (coerce-config-boolean raw 'unset)))

;; ============================================================
;; Credential policy (v0.70.1)
;; ============================================================

;; Credential policy controls how credential backends behave when
;; keychain is unavailable and file/env fallback would be used.
;;
;; Modes:
;;   'auto               — current chain, no policy enforcement (default, backward-compatible)
;;   'keychain-preferred — file fallback allowed with warning
;;   'keychain-required  — file fallback forbidden for store/load
;;   'env-only           — no local credential file writes
;;
;; Config key: credentials.policy

(define (credential-policy settings)
  (setting-ref* settings '(credentials policy) 'auto))

;; ============================================================
;; Shell risk classifier mode (v0.70.3)
;; ============================================================

;; Controls which shell risk detection method to use.
;; Modes:
;;   'regex     — use regex-based patterns only (default, backward-compatible)
;;   'structured — use structured classifier only
;;   'both       — use both; classifier wins on disagreement
;;
;; Config key: security.shell-risk-classifier
(define (shell-risk-classifier settings)
  (setting-ref* settings '(security shell-risk-classifier) 'regex))

;; ============================================================
;; Execution Plane Settings (v0.99.2 MAS Schritt 2)
;; ============================================================

;; Config key: mas.execution-plane.enabled (default #t — Phase 3 activation)
(define (execution-plane-enabled? settings)
  (setting-ref* settings '(mas execution-plane enabled) #t))

;; Config key: mas.execution-plane.timeout-ms (default 120000)
(define (execution-plane-timeout-ms settings)
  (setting-ref* settings '(mas execution-plane timeout-ms) 120000))

;; Config key: mas.execution-plane.command (default #f = use "racket")
(define (execution-plane-command settings)
  (setting-ref* settings '(mas execution-plane command) #f))

;; Config key: mas.execution-plane.worker-args (default: absolute path to worker-main.rkt)
(define (execution-plane-worker-args settings)
  (setting-ref* settings
                '(mas execution-plane worker-args)
                (list "-tm" (path->string default-worker-main-rkt))))

;; ============================================================
;; Verifier Agent Settings (v0.99.5 MAS Schritt 3)
;; ============================================================

;; Config key: mas.verifier.enabled (default #t — enabled by default since v0.99.15)
;; When #t, verification gate runs between executing and idle/done.
;; v0.99.15: Flipped default from #f to #t (MAS Phase 2: Verifier Default-On).
;; The verifier only activates for GSD wave-done commands in sessions with
;; a verifier provider configured; non-GSD sessions are unaffected.
;; Safe fallback chain: no provider → auto-approve, error → escalate, timeout → escalate.
(define (verifier-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas verifier enabled) #t) #t))

;; Config key: mas.verifier.model (default #f = use session model)
;; When set, verification uses a specific model instead of the session default.
(define (verifier-model settings)
  (define raw (setting-ref* settings '(mas verifier model) #f))
  (cond
    [(string? raw) raw]
    [(symbol? raw) (symbol->string raw)]
    [else #f]))

;; Config key: mas.verifier.risk-threshold (default 'high — conservative since v0.99.15)
;; Valid values: 'low, 'medium, 'high.
;; Decisions with risk-level >= threshold are forced to require human review.
;; v0.99.15: Changed default from 'medium to 'high so the verifier gate
;; only escalates genuinely high-risk decisions by default.
(define (verifier-risk-threshold settings)
  (define raw (setting-ref* settings '(mas verifier risk-threshold) "high"))
  (define sym
    (if (symbol? raw)
        raw
        (string->symbol raw)))
  (if (memq sym '(low medium high)) sym 'high))

;; Config key: mas.verifier.max-rework-iterations (default 3)
;; v0.99.20 W1: Maximum consecutive verifying→executing (rework) transitions
;; before the GSD state machine blocks and forces 'idle (done).
;; Prevents infinite verifier-rework loops.
(define (verifier-max-rework-iterations settings)
  (define raw (setting-ref* settings '(mas verifier max-rework-iterations) 3))
  (cond
    [(exact-positive-integer? raw) raw]
    [(and (integer? raw) (positive? raw)) raw]
    [(string? raw)
     (define n (string->number raw))
     (if (and (exact-positive-integer? n)) n 3)]
    [else 3]))

;; ============================================================
;; Blackboard Settings (v0.99.7 MAS Schritt 4)
;; ============================================================

;; Config key: mas.blackboard.enabled (default #t — enabled by default since v0.99.14)
;; When #t, blackboard subscriber starts on session startup,
;; context injection is enabled, and crash recovery runs from trace.jsonl.
;; v0.99.14: Flipped default from #f to #t (MAS Phase 1: Blackboard Default-On).
(define (blackboard-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas blackboard enabled) #t)))

;; Check whether hot-swap (registry-based dispatch) is enabled.
;; Config path: mas.hot-swap.enabled
;; Default: #t (Phase 4 activation — enabled by default since v0.99.18)
(define (hot-swap-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas hot-swap enabled) #t) #t))

;; v0.99.20 W3 (§3.4): Check whether auto-reload (filesystem watcher) is enabled.
;; Config path: mas.hot-swap.auto-reload.enabled
;; Default: #f (opt-in — even when hot-swap is default-on, auto-reload stays off)
;; When #t, the registry watcher monitors agent/roles/ for file changes
;; and automatically registers new agent versions for hot-swap.
(define (auto-reload-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas hot-swap auto-reload enabled) #f)))

;; ============================================================
;; MCP Settings (v0.99.10 MAS Schritt 6)
;; ============================================================

;; Config key: mas.mcp.enabled (default #f — MCP feature gate)
;; Master switch for all MCP functionality.
(define (mcp-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas mcp enabled) #f)))

;; Config key: mas.mcp.server.enabled (default #f)
;; When #t, q runs as an MCP server over stdio.
(define (mcp-server-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas mcp server enabled) #f)))

;; Config key: mas.mcp.server.transport (default "stdio")
;; Phase 1 only supports local stdio. All other values fall back to stdio.
(define (mcp-server-transport settings)
  (define raw (setting-ref* settings '(mas mcp server transport) "stdio"))
  (cond
    [(string? raw) "stdio"]
    [(symbol? raw) "stdio"]
    [else "stdio"]))

;; Config key: mas.mcp.client.servers (default '())
;; List of external MCP server paths to connect to.
(define (mcp-client-servers settings)
  (define raw (setting-ref* settings '(mas mcp client servers) '()))
  (if (list? raw)
      raw
      '()))

;; ============================================================
;; Broker Settings (v0.99.12 MAS Schritt 6 Phase 2)
;; ============================================================

;; Config key: mas.broker.enabled (default #f — always disabled by default)
;; When #t, high-risk tool execution can be routed to remote executor nodes
;; via mTLS TCP broker.
(define (broker-enabled? settings)
  (coerce-config-boolean (setting-ref* settings '(mas broker enabled) #f)))

;; Config key: mas.broker.remote-host (default "localhost")
;; Hostname of the remote executor node.
(define (broker-remote-host settings)
  (setting-ref* settings '(mas broker remote-host) "localhost"))

;; Config key: mas.broker.remote-port (default 8443)
;; Port of the remote executor node.
(define (broker-remote-port settings)
  (define raw (setting-ref* settings '(mas broker remote-port) 8443))
  (if (exact-positive-integer? raw) raw 8443))

;; Config key: mas.broker.cert-dir (default "~/.q/certs/")
;; Directory containing mTLS certificates (ca.pem, client.pem, client-key.pem).
(define (broker-cert-dir settings)
  (setting-ref* settings '(mas broker cert-dir) "~/.q/certs/"))

;; Config key: mas.broker.capability-secret (default #f — MUST be set when enabled)
;; HMAC secret for signing capability tokens. Required for broker operation.
(define (broker-capability-secret settings)
  (setting-ref* settings '(mas broker capability-secret) #f))

;; ============================================================
;; v1.03.00 activation surface (W2 #10255)
;; ============================================================
;;
;; These accessors are the minimal documented settings surface for the
;; delivered-but-inactive v1.02.x mechanisms. Every default is #f: feature-off
;; sessions stay byte-identical to v1.02.10. Activation of any flag is a W4
;; decision (#10257) and must be backed by controlled real-model evidence.
;;
;; Settings paths (all default #f):
;;   v1.activation.task-ledger-enabled?
;;   v1.activation.context-selection-authority-enabled?
;;   v1.activation.compaction-entity-preservation-enabled?
;;   v1.activation.memory-staleness-filter-enabled?
;;   v1.activation.contribution-acceptance-enabled?

(define v103-activation-flag-keys
  '(task-ledger-enabled? context-selection-authority-enabled?
                         compaction-entity-preservation-enabled?
                         memory-staleness-filter-enabled?
                         contribution-acceptance-enabled?))

(define (v103-activation-setting settings key)
  (define raw (setting-ref* settings (list 'v1 'activation key) #f))
  (and (boolean? raw) raw))

(define (v103-session-flag cfg key)
  ;; An explicit session-config value wins (preserves all existing benchmark
  ;; and test fixtures). Otherwise resolve the documented settings path from
  ;; the q-settings value already carried in every session config.
  ;; v1.03.05 W2 (#10297): session configs reach these seams both as hashes
  ;; (fixtures, SDK dicts) and as the session-config struct (gen:dict) —
  ;; resolve explicit keys and the settings path through the dict generic so
  ;; the opt-in seams are reachable from real sessions, not only from hash
  ;; fixtures. Hash inputs behave exactly as before (hash? is a subset of
  ;; dict?); absent keys still resolve to #f.
  (cond
    [(and cfg (dict? cfg) (dict-has-key? cfg key))
     (define explicit (dict-ref cfg key #f))
     (and (boolean? explicit) explicit)]
    [else
     (define settings (and cfg (dict? cfg) (dict-ref cfg 'settings #f)))
     (and settings (v103-activation-setting settings key))]))

;; v1.03.08 W4: the single fail-closed boolean guard shared by all v103
;; activation seams. `#:project-explicit` preserves the task-ledger store's
;; historical behavior of projecting a single explicit dict override without
;; resolving the settings path for non-hash configs.
(define (v103-session-feature-enabled? cfg key #:project-explicit [project-explicit? #f])
  (and cfg
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (define effective
           (if (and project-explicit? (not (hash? cfg)) (dict? cfg) (dict-has-key? cfg key))
               (hasheq key (dict-ref cfg key #f))
               cfg))
         (eq? #t (v103-session-flag effective key)))))

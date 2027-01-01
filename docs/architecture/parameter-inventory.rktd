;; docs/architecture/parameter-inventory.rktd
;;
;; Audited inventory of every production dynamic parameter (make-parameter)
;; in the application layers.
;;
;; PURPOSE
;;   Every process-global Racket parameter must declare its semantic lifetime.
;;   A parameter whose dynamic scope does not match its semantic lifetime is a
;;   hidden-state risk (e.g. a process-global parameter secretly representing
;;   cross-turn session state). This inventory makes that classification an
;;   explicit, CI-enforced architectural decision.
;;
;; SCOPE
;;   Application layers: agent/ runtime/ llm/ tools/ tui/ wiring/ interfaces/
;;   util/ extensions/ sandbox/ cli/ gui/.
;;   NOT audited here: scripts/ (CI/build tooling — separate processes, no
;;   session state) and tests/ (test-only helpers). Those directories are out
;;   of scope for the session-state invariant.
;;
;; FORMAT
;;   ((module-path (parameter . CATEGORY) ...) ...)
;;
;; CATEGORIES
;;   CONFIGURATION   — set at startup/registration; a policy, knob, or threshold.
;;                     Never per-turn, never per-session mutable.
;;   TURN_LOCAL      — rebound/reset at the start of each turn; discarded after.
;;   ITERATION_LOCAL — rebound/reset at the start of each iteration.
;;   PROMPT_LOCAL    — bound for one prompt and unwound afterward.
;;   SERVICE_HANDLE  — injected callable/service/registry/backend handle.
;;   OTHER_REVIEWED  — human-reviewed; not cross-turn session state. Each such
;;                     entry carries an inline note in the module header.
;;
;; RULE
;;   Adding a make-parameter without an inventory entry fails CI. The developer
;;   must classify its semantic lifetime. State that spans turns within one
;;   session belongs in session-owned lifecycle-state, NOT a dynamic parameter.

(;; v1.03.11 trusted completion evidence. Runtime-owned verification policy,
 ;; set at orchestration startup/registration from validated external checks;
 ;; never from tool args or model output. Fail-closed default.
 ("runtime/context-assembly/trusted-evidence.rkt"
  (current-verification-config . CONFIGURATION))
 ;; Corrective W5 (#10370): runtime-owned completion-verification binding.
 ;; Bound at orchestration setup and rebound per tool batch; never derived
 ;; from tool arguments or model output.
 ("runtime/context-assembly/trusted-evidence.rkt"
  (current-completion-verification-runtime . CONFIGURATION))
 ;; Single evidence record and bounded attempt counter, rebound for one
 ;; completion decision/prompt and unwound afterward; never cross-turn state.
 ("runtime/context-assembly/trusted-evidence.rkt"
  (current-trusted-completion-evidence . PROMPT_LOCAL)
  (current-completion-attempts . PROMPT_LOCAL))
 ;; Append-only session evidence log path and per-check timeout: fixed runtime
 ;; configuration for the process/run, not per-turn mutable state.
 ("runtime/context-assembly/trusted-evidence.rkt"
  (current-completion-evidence-log-path . CONFIGURATION)
  (current-verification-timeout . CONFIGURATION))
 ;; Injected revision-snapshot service seam for workspace identity; production
 ;; shells out to git, tests may inject an immutable (base . tree) pair.
 ("runtime/goal/workspace-revision.rkt"
  (current-revision-snapshot . SERVICE_HANDLE))
 ;; Bound only during one owned author-phase executor dispatch, unwound on
 ;; return/failure; not durable author authority or session state. Reviewed
 ;; here: a phase dispatch may span turns, so TURN_LOCAL would be misleading.
 ;; Its immutable tool-admission scope is neither configuration nor a service.
 ("extensions/gsd-planning/execution-policy.rkt" (current-gsd-author-phase . OTHER_REVIEWED))
 ;; Immutable descriptor bound only for one owned author dispatch, unwound on
 ;; return/failure; not durable authority or cross-invocation session state.
 ("extensions/gsd/supplemental-author-contract.rkt"
  (current-supplemental-author-contract . OTHER_REVIEWED))
 ;; Trusted callable projection/admission handle captured in session-owned
 ;; in-memory config, rebound for each turn and scheduler worker. Never JSON.
 ("util/worker-tool-policy.rkt" (current-worker-tool-policy . SERVICE_HANDLE))
 ("extensions/gsd/author-session-recovery.rkt" (current-gsd-author-recovery-timeout-sec . CONFIGURATION))
 ("agent/blackboard.rkt" (current-blackboard . SERVICE_HANDLE))
 ("agent/iteration/main-loop.rkt" (current-iteration-fsm-state . ITERATION_LOCAL))
 ("agent/loop-fsm.rkt" (current-turn-fsm-state . TURN_LOCAL))
 ("agent/roles/supervisor.rkt" (current-use-registry . CONFIGURATION))
 ("agent/roles/tool-gateway.rkt" (current-remote-tool-executor . SERVICE_HANDLE)
                                 (current-tool-executor . SERVICE_HANDLE)
                                 (current-routing-policy . CONFIGURATION))
 ("agent/state.rkt" (current-empty-response-retried? . TURN_LOCAL)
                    (current-empty-response-nudge . TURN_LOCAL))
 ("agent/stream-reducer.rkt" (MAX-STREAM-CHUNKS . CONFIGURATION))
 ("agent/verification/verifier-core.rkt" (current-verifier-timeout-ms . CONFIGURATION)
                                         (current-verifier-provider . CONFIGURATION)
                                         (current-verifier-risk-threshold . CONFIGURATION)
                                         (current-verifier-model . CONFIGURATION)
                                         (current-verifier-enabled . CONFIGURATION))
 ("agent/verification/verifier-prompt.rkt" (current-verifier-max-file-lines . CONFIGURATION)
                                           (current-verifier-max-diff-chars . CONFIGURATION)
                                           (current-verifier-max-files-shown . CONFIGURATION))
 ("cli/generate-certificates.rkt" (force? . OTHER_REVIEWED) (output-dir . OTHER_REVIEWED))
 ("extensions/combinators.rkt" (current-hook-violation-callback . SERVICE_HANDLE))
 ("extensions/github/helpers.rkt" (gh-binary-path . CONFIGURATION)
                                  (git-binary-path . CONFIGURATION)
                                  (current-gh-exec-result . SERVICE_HANDLE)
                                  (current-git-exec-result . SERVICE_HANDLE))
 ("extensions/gsd/core.rkt" (current-gsd-campaign-owner . OTHER_REVIEWED)
                            (current-gsd-lifecycle-reset-suppressed? . OTHER_REVIEWED))
 ("extensions/gsd/system-adapters.rkt" (current-gsd-timeout-wait . SERVICE_HANDLE)
                                        (current-gsd-timeout-now-ms . SERVICE_HANDLE))
 ("extensions/gsd/events.rkt" (current-gsd-correlation-id . TURN_LOCAL))
 ("extensions/gsd/plan-context-builder.rkt" (current-git-root . CONFIGURATION))
 ("extensions/gsd/composition-root.rkt" (current-gsd-effect-ports . SERVICE_HANDLE)
                                        ;; v1.00.24 W3 verification-truth: the ONE
                                        ;; process-wide owned-singleton verification
                                        ;; registry; tests rebind to an isolated
                                        ;; registry per case
                                        (current-gsd-verification-registry . SERVICE_HANDLE))
 ("extensions/gsd/delivery-verifier.rkt" (current-gsd-delivery-verify-command . SERVICE_HANDLE)
                                          (current-gsd-delivery-verify-timeout-sec . CONFIGURATION)
                                          (current-gsd-delivery-branch-context . SERVICE_HANDLE)
                                          ;; injectable Git-facts runner: #f keeps the real git
                                          ;; boundary in production; a (git-root args) -> (exit out
                                          ;; err) procedure lets decision-logic tests substitute the
                                          ;; whole boundary at once (W3 architecture review)
                                          (current-gsd-git-runner . SERVICE_HANDLE)
                                          ;; owned-proof slice: scoped terminal-completion
                                          ;; observation seam (default void; only the
                                          ;; registry completion callback observes) and the
                                          ;; trusted operational --jobs knob for Verify
                                          ;; (never a command/profile override).
                                          (current-gsd-delivery-verify-jobs . CONFIGURATION)
                                          (current-owned-verify-observer . ITERATION_LOCAL)
                                          ;; BUG-0088: inert supplemental-verification request,
                                          ;; authenticated against private authority immediately
                                          ;; before launch. Bound by the owned proof wrapper for
                                          ;; exactly one verification attempt (alongside
                                          ;; current-owned-verify-observer), unwound after; never
                                          ;; a command override.
                                          (current-owned-supplemental-verification . ITERATION_LOCAL)
                                          ;; R102 identity contract: authenticated attempt/fence
                                          ;; facts bound at bridge entry — once per verifier
                                          ;; invocation, before the job exists, never at
                                          ;; event-arrival time and never from model text. Like
                                          ;; the owned-proof seams above it is rebound for
                                          ;; exactly one verification attempt and unwound
                                          ;; after, so ITERATION_LOCAL; #f carries only
                                          ;; registry-trusted identity.
                                          (current-gsd-verification-attempt-context . ITERATION_LOCAL)
                                          ;; R102: monotone session-attachment generation bound by
                                          ;; the owning TUI lifecycle when the event source
                                          ;; attaches to a session (attach/switch/restore) and
                                          ;; read during that attachment's events. An attachment
                                          ;; spans many turns and iterations, so none of the four
                                          ;; clean lifetimes fits; reviewed here (OTHER_REVIEWED):
                                          ;; the value is an opaque monotone stale-event token —
                                          ;; never authority, never model-supplied, and the owning
                                          ;; counter lives in TUI session state
                                          ;; (tui/state-types.rkt), not in this parameter. #f when
                                          ;; unattached; consumers treat #f as generation-0.
                                          (current-gsd-verification-attachment-generation . OTHER_REVIEWED))
 ("extensions/gsd/go-orchestrator.rkt" (current-gsd-wave-cancel! . SERVICE_HANDLE))
 ;; v1.00.33 recovery continuation: origin-policy DI seam for the recovery
 ;; candidate resolver's independent-clone production check (tests relax
 ;; ONLY the origin URL policy for file:// fixtures; snapshot/verification
 ;; always run production code).
 ("extensions/gsd/delivery-recovery.rkt" (current-gsd-recovery-github-origin? . SERVICE_HANDLE))
 ;; owned-proof slice: trusted host configuration locating the content-
 ;; addressed retained proof store (never a model/command-supplied path).
 ("extensions/gsd/review-proof.rkt" (current-owned-proof-root . CONFIGURATION))
 ;; BUG-0087: trusted host configuration locating private correction authority;
 ;; injected durable-cut fault hook never supplies approval or session state.
 ("extensions/gsd/owner-correction.rkt" (current-owner-correction-root . CONFIGURATION)
                                         (current-owner-correction-cut . SERVICE_HANDLE))
 ;; BUG-0079: test/embedding seam overriding the approved-head publisher
 ;; (default runs the trusted native publish-head action,
 ;; scripts/gsd-delivery-publish.rkt, through the ONE
 ;; controller-environment credential boundary); never set in prod.
 ("extensions/gsd/delivery-publication.rkt" (current-gsd-approved-head-publisher . OTHER_REVIEWED))
 ;; BUG-0088 governed supplemental evidence replan: trusted host
 ;; configuration locating the operator's private authority store (never a
 ;; model/command-supplied path); the journal's durable-cut hook may only
 ;; interrupt storage, never supply authority or facts; the owner-UI
 ;; publisher receives immutable correlation hashes only — it can neither
 ;; decide, grant, nor present a different proposal than the registered
 ;; bytes.
 ("extensions/gsd/supplemental-evidence-authority.rkt"
  (current-supplemental-authority-root . CONFIGURATION))
 ;; Private test-support DATA, not a callback/grant or core lifecycle state.
 ;; Bound only under a validated isolated temporary private authority root;
 ;; unreachable from settings, task JSON, CLI and owner UI. fixture-predecessor
 ;; likewise: immutable fixture ancestry DATA for the fixed three-link spent
 ;; history, same restricted seam and never production authority.
 ("extensions/gsd/supplemental-disposition-policy.rkt"
  (fixture-amendment . OTHER_REVIEWED) (fixture-predecessor . OTHER_REVIEWED))
 ;; BUG-0090 extraction: the crash-cut fault hook (and its invariant — it may
 ;; only interrupt storage, never supply authority or facts) moved verbatim
 ;; from supplemental-evidence-journal.rkt into this storage-only core; the
 ;; journal now requires it from here. Still SERVICE_HANDLE: injected
 ;; procedure seam, default void in production.
 ("extensions/gsd/supplemental-evidence-store-core.rkt"
  (current-supplemental-journal-crash-cut . SERVICE_HANDLE))
 ;; R76 (BUG-0076): injectable Git-invocation seam for the shared delivery-root
 ;; resolver — a (dir args) -> (list exit-code stdout stderr) procedure; the
 ;; default shells REAL git. Tests pin the boundary without a filesystem;
 ;; production callers leave it untouched because resolution authenticity
 ;; requires the real git answers. Same shape as current-gsd-git-runner.
 ("extensions/gsd/git-root-layout.rkt"
  (current-git-root-layout-run-git . SERVICE_HANDLE))
 ("extensions/gsd/supplemental-evidence-operator.rkt"
  (current-supplemental-operator-publisher . SERVICE_HANDLE))
 ("extensions/gsd/stall-policy.rkt" (current-gsd-stall-steerer . SERVICE_HANDLE))
 ("extensions/gsd/campaign-budgets.rkt" (current-campaign-usage-observation . TURN_LOCAL))
 ;; Request-scoped fresh reviewer port, carried by production /go requests
 ;; across the TUI thread and SDK boundary; #f preserves manual fixtures.
 ("extensions/gsd/review-dispatch.rkt" (current-gsd-auto-review-runner . SERVICE_HANDLE))
 ;; BUG-0084: bounded review-lane relaunch ceiling (default 2); consumed
 ;; count is durable in the delivery journal, never in this param.
 ("extensions/gsd/delivery-finalize.rkt" (current-gsd-review-infra-retry-limit . CONFIGURATION))
 ;; test seam: overrides the version-freshness probe (running version vs
 ;; checkout) so tests can simulate a stale build; never set in prod
 ("extensions/gsd/freshness.rkt" (current-gsd-freshness-check . OTHER_REVIEWED))
 ;; W3 register F5 test/embedding seam: overrides the origin ls-remote
 ;; remote-backing probe so offline fixtures can withhold receipts; the
 ;; production default performs the real check and is never set in prod
 ("extensions/gsd/delivery-receipt.rkt" (current-gsd-remote-published . OTHER_REVIEWED))
 ("extensions/gsd/policy.rkt" (current-gsd-wave-max-iterations . CONFIGURATION)
                              (current-gsd-wave-no-change-retries . CONFIGURATION)
                              (current-gsd-wave-verification-repair-retries . CONFIGURATION)
                              ;; Automatic independent review slice A: the
                              ;; bounded persistent rejection-retry ceiling
                              ;; (default 1); consumed count is durable in
                              ;; the delivery journal, never in this param.
                              (current-gsd-wave-review-rejection-retries . CONFIGURATION)
                              (current-gsd-campaign-infra-retries . CONFIGURATION)
                              (current-gsd-campaign-infra-retry-delay . TURN_LOCAL)
                              ;; BUG-0067: slow-lane patience/backoff knobs —
                              ;; settings-driven configuration; the slow-delay
                              ;; shape is an injectable seam like retry-delay.
                              (current-gsd-campaign-infra-patience . CONFIGURATION)
                              (current-gsd-campaign-infra-max-delay . CONFIGURATION)
                              (current-gsd-campaign-infra-slow-delay . TURN_LOCAL)
                              (current-gsd-campaign-infra-wait-chunk-secs . CONFIGURATION)
                              (current-gsd-wave-timeout-retries . CONFIGURATION)
                              (current-gsd-wave-timeout-seconds . CONFIGURATION)
                              (current-gsd-wave-failure-context . TURN_LOCAL)
                              (current-gsd-max-consecutive-tool-calls . CONFIGURATION)
                              (current-gsd-release-check . CONFIGURATION))
 ("extensions/gsd/wave-executor.rkt" (current-gsd-worktree-isolation . CONFIGURATION)
                                     ;; BUG-0029 W5: per-request inherited-artifacts block
                                     (current-gsd-wave-inherited-artifacts . TURN_LOCAL))
 ("extensions/gsd/notify.rkt" (current-gsd-notify-sinks . SERVICE_HANDLE))
 ("extensions/gsd/session-state.rkt" (current-gsd-session-id . SERVICE_HANDLE)
                                     (current-gsd-ctx . SERVICE_HANDLE))
 ("extensions/gsd/state-machine.rkt" (gsd-max-rework-iterations . CONFIGURATION)
                                     (gsd-wave-gate-interval . CONFIGURATION)
                                     (gsd-wave-gate-counter . OTHER_REVIEWED))
 ("extensions/hooks.rkt" (current-hook-timeout-ms . CONFIGURATION))
 ("extensions/loader.rkt" (current-extension-startup-timeout . CONFIGURATION)
                          (current-reload-bytecode-roots . CONFIGURATION))
 ("extensions/mcp/protocol.rkt" (current-mcp-execute-fn . SERVICE_HANDLE))
 ("extensions/mcp/tool-bridge.rkt" (current-mcp-event-sink . SERVICE_HANDLE))
 ("extensions/quarantine.rkt" (current-quarantine-dir . CONFIGURATION))
 ("extensions/remote-collab/ssh-helpers.rkt" (ssh-strict-mode . CONFIGURATION))
 ("extensions/ui-surface.rkt" (current-ui-registry . SERVICE_HANDLE)
                              (current-ui-event-runtime . SERVICE_HANDLE))
 ("extensions/widget-lifecycle.rkt" (current-lifecycle-focus . OTHER_REVIEWED))
 ("gui/lifecycle-hooks.rkt" (current-gui-event-runtime . SERVICE_HANDLE)
                            (current-gui-lifecycle-hooks . SERVICE_HANDLE))
 ("gui/main.rkt" (current-gui-theme-manager . SERVICE_HANDLE))
 ("gui/state-sync.rkt" (notification-pending? . TURN_LOCAL))
 ("interfaces/sessions.rkt" (current-sessions-fs-ops . SERVICE_HANDLE))
 ("llm/gemini.rkt" (current-gemini-tool-id-counter . TURN_LOCAL))
 ("llm/request-policy.rkt" (current-model-timeouts . CONFIGURATION)
                           (current-model-sse-read-timeouts . CONFIGURATION)
                           (current-model-thinking-idle-timeouts . CONFIGURATION)
                           (current-model-body-read-timeouts . CONFIGURATION)
                           (current-http-request-timeout . CONFIGURATION)
                           (current-peer-close-probe-secs . CONFIGURATION)
                           (current-max-thinking-gap-secs . CONFIGURATION)
                           (current-model-thinking-gap-caps . CONFIGURATION))
 ("llm/http-helpers.rkt" (current-provider-http-sendrecv . SERVICE_HANDLE))
 ("llm/stream.rkt" (current-request-mechanism-observer . SERVICE_HANDLE))
 ("llm/conn-pool.rkt" (current-conn-pool . SERVICE_HANDLE))
 ("runtime/auth/oauth.rkt" (current-oauth-http-sendrecv . SERVICE_HANDLE))
 ("runtime/auto-retry.rkt" (current-random-source . SERVICE_HANDLE)
                           (current-auto-retry-sleep-scale . CONFIGURATION))
 ("runtime/context-assembly/auto-distillation.rkt" (current-llm-distill-fn . SERVICE_HANDLE)
                                                   (current-auto-distillation-enabled? .
                                                                                       CONFIGURATION))
 ;; Opt-in completion gate; both parameters are static policy knobs, never per-turn state.
 ("runtime/context-assembly/completion-verification.rkt"
  (current-completion-verification-enabled . CONFIGURATION)
  (current-completion-verification-max-attempts . CONFIGURATION))
 ("runtime/context-assembly/config.rkt" (current-ws-evolution-enabled? . CONFIGURATION)
                                        (current-conclusion-token-budget . CONFIGURATION)
                                        (current-graph-conclusion-selection? . CONFIGURATION)
                                        (current-task-state-aware-assembly? . CONFIGURATION))
 ("runtime/context-assembly/memory-builder.rkt" (current-memory-max-entry-chars . CONFIGURATION)
                                                (current-memory-injection-budget . CONFIGURATION)
                                                (current-memory-retrieval-timeout-ms . CONFIGURATION))
 ("runtime/context-assembly/rollback-actions.rkt" (current-revert-state-fn . SERVICE_HANDLE)
                                                  (current-expand-context-fn . SERVICE_HANDLE)
                                                  (current-force-distill-fn . SERVICE_HANDLE)
                                                  (current-rollback-action-execution? . CONFIGURATION)
                                                  (current-rollback-state . OTHER_REVIEWED))
 ("runtime/context-assembly/state-aware-builder.rkt"
  (current-blackboard-injection-enabled . CONFIGURATION))
 ("runtime/context-assembly/state-inference.rkt" (current-state-inference-threshold . CONFIGURATION))
 ("runtime/credentials/protocol.rkt" (current-shell-command-runner . SERVICE_HANDLE)
                                     (current-external-command-runner . SERVICE_HANDLE))
 ("runtime/goal/goal-runner.rkt" (current-goal-session-log-path . CONFIGURATION)
                                 (current-simulated-prompt-sink . SERVICE_HANDLE)
                                 (current-eval-timeout-secs . CONFIGURATION))
 ("runtime/gsd-query.rkt" (current-gsd-mode-query . SERVICE_HANDLE)
                          (current-gsd-campaign-active-query . SERVICE_HANDLE))
 ("runtime/iteration/retry-policy.rkt" (current-loop-cooldown-left . ITERATION_LOCAL))
 ("runtime/iteration/step-executor.rkt" (current-post-tool-result-hook . SERVICE_HANDLE)
                                        (current-reflection-prompt-enabled . CONFIGURATION))
 ("runtime/tool-coordinator.rkt" (current-tool-dispatch-timeout-ms . CONFIGURATION))
 ("runtime/memory/auto-extraction.rkt" (current-auto-extraction-min-confidence . CONFIGURATION)
                                       (current-auto-extraction-enabled . CONFIGURATION))
 ("runtime/memory/backends/external-protocol.rkt" (current-external-timeout-ms . CONFIGURATION)
                                                  (current-external-backend-enabled . CONFIGURATION))
 ("runtime/memory/conclusion-bridge.rkt" (current-conclusion-to-memory-bridge-enabled .
                                                                                      CONFIGURATION))
 ("runtime/memory/embeddings.rkt" (current-embedding-cache . SERVICE_HANDLE)
                                  (current-batch-embedding-provider . CONFIGURATION)
                                  (current-embedding-dimension . CONFIGURATION)
                                  (current-embedding-provider . CONFIGURATION))
 ("runtime/memory/reflection.rkt" (current-reflection-llm-fn . SERVICE_HANDLE)
                                  (current-reflection-overlap-threshold . CONFIGURATION)
                                  (current-reflection-min-group-size . CONFIGURATION))
 ("runtime/memory/service.rkt" (current-auto-reflection-min-items . CONFIGURATION)
                               (current-auto-reflection-enabled . CONFIGURATION)
                               (current-memory-policy . CONFIGURATION)
                               (current-memory-backend . SERVICE_HANDLE))
 ("runtime/provider-retry.rkt" (current-provider-retry-ceiling-secs . CONFIGURATION)
                               (current-provider-retry-max-retries . CONFIGURATION)
                               (current-provider-retry-stall-max-consecutive . CONFIGURATION))
 ("runtime/package.rkt" (current-packages-dir . CONFIGURATION))
 ("runtime/safe-mode.rkt" (current-safe-mode-locked? . CONFIGURATION))
 ("runtime/session/session-config.rkt" (current-context-assembly-options-parameter . CONFIGURATION)
                                       (current-goal-loop-enabled? . CONFIGURATION)
                                       (current-context-assembly-profile . CONFIGURATION)
                                       (current-task-state-aware-rollout-rate . CONFIGURATION))
 ("runtime/session/session-events.rkt" (current-mid-session-bridge-enabled . CONFIGURATION))
 ("runtime/session/session-filesystem.rkt" (current-filesystem-backend . SERVICE_HANDLE))
 ("runtime/session/session-mutation.rkt" (current-archive-entry-fn . SERVICE_HANDLE)
                                         (current-prompt-operation-session . PROMPT_LOCAL))
 ("runtime/session/session-recall-parallel.rkt" (current-parallel-recall-override . CONFIGURATION))
 ("runtime/session/session-persistence.rkt" (current-crash-log-dir . CONFIGURATION))
 ("runtime/session/tracked-write-hygiene.rkt" (current-allow-stale-tracked-writes . CONFIGURATION)
                                              (current-q-pid-dir . CONFIGURATION)
                                              (current-tracked-write-override-observer .
                                                                                       SERVICE_HANDLE)
                                              (current-tracked-write-repo-root . CONFIGURATION)
                                              (current-tracked-write-running-version . CONFIGURATION))
 ("runtime/session/session-store-goal-task.rkt" (current-load-session-log-gt . SERVICE_HANDLE)
                                                (current-append-entry!-gt . SERVICE_HANDLE))
 ("runtime/session/session-store-tree.rkt" (current-append-entry! . SERVICE_HANDLE)
                                           (current-load-session-log . SERVICE_HANDLE))
 ("runtime/worker-tool-advertisement.rkt"
  (current-policy-tool-projection-enabled . CONFIGURATION)
  (current-conclusively-unavailable-tools . CONFIGURATION)
  (current-provider-tool-surface-log . OTHER_REVIEWED))
 ("sandbox/evaluator.rkt" (current-sandbox-path-limit . CONFIGURATION)
                          (current-sandbox-memory-limit . CONFIGURATION))
 ("sandbox/gateway-bridge.rkt" (current-remote-executor . SERVICE_HANDLE)
                               (current-execution-plane-timeout-ms . CONFIGURATION)
                               (current-worker-args . CONFIGURATION)
                               (current-worker-command . CONFIGURATION)
                               (current-execution-plane-enabled . CONFIGURATION))
 ("sandbox/gateway-ipc.rkt" (current-gateway-max-queue-depth . CONFIGURATION))
 ("sandbox/limits.rkt" (current-max-processes . CONFIGURATION)
                       (current-process-count . OTHER_REVIEWED))
 ("sandbox/subprocess.rkt" (current-subprocess-trace-id . OTHER_REVIEWED)
                           (subprocess-trace-counter . OTHER_REVIEWED)
                           (current-secret-scrub-patterns . CONFIGURATION)
                           (current-secret-scrub-allowlist . CONFIGURATION)
                           (current-secret-scrub-denylist . CONFIGURATION))
 ("sandbox/worker-tools.rkt" (current-worker-edit-before-write-hook . SERVICE_HANDLE)
                             (current-worker-cumulative-limit . CONFIGURATION)
                             (current-worker-write-limit . CONFIGURATION)
                             (current-allowed-roots . CONFIGURATION))
 ;; W2 single trusted scratch allocation: the sanctioned redirection root is
 ;; armed per bash execution from the SESSION's own trusted allocation and is
 ;; never a process-wide default (the former container-wide base was removed
 ;; because it sanctioned sibling sessions). It is not a turn, iteration or
 ;; prompt lifetime and not an injected service: reviewed here.
 ("tools/builtins/bash-safety.rkt" (current-sanctioned-scratch-root . OTHER_REVIEWED))
 ("tools/builtins/bash.rkt" (current-bash-execution-config . CONFIGURATION)
                            (current-allowed-commands . CONFIGURATION)
                            (current-execution-policy . CONFIGURATION))
 ("tools/builtins/edit.rkt" (current-edit-before-final-replace-hook . SERVICE_HANDLE)
                            (current-edit-before-replace-hook . SERVICE_HANDLE)
                            (current-fuzzy-edit-enabled? . CONFIGURATION))
 ("tools/builtins/spawn-coordinator.rkt" (current-agent-pool-limit . CONFIGURATION)
                                          (current-contribution-acceptor . SERVICE_HANDLE))
 ("tools/builtins/spawn-rate-limit.rkt" (current-spawn-timestamps . OTHER_REVIEWED))
 ("tools/builtins/write.rkt" (cumulative-write-budget . CONFIGURATION)
                             (current-max-write-bytes . CONFIGURATION))
 ("tools/file-mutation-queue.rkt" (current-file-mutation-queue-hook . SERVICE_HANDLE)
                                  (current-file-mutation-queue-owner . TURN_LOCAL))
 ("tools/scheduler-execution.rkt" (current-committed-tool-observer . SERVICE_HANDLE)
                                  (max-parallel-tools . CONFIGURATION))
 ;; W2 single trusted scratch allocation. The base directory is a platform
 ;; policy knob (default `<platform-temp>/q-agent-scratch`) overridable by the
 ;; trusted caller, so CONFIGURATION. The adopted session root is bound for
 ;; exactly ONE session creation in the same dynamic extent and consumed by the
 ;; first take, so it is neither startup configuration nor turn-local state;
 ;; reviewed here.
 ("tools/scratch.rkt" (current-scratch-base-dir . CONFIGURATION)
                      (current-adopted-session-scratch-root . OTHER_REVIEWED))
 ("tui/cell-diff-render.rkt" (current-full-render-threshold . CONFIGURATION))
 ("tui/clipboard.rkt" (current-clipboard-mode . CONFIGURATION))
 ("tui/commands/runtime-control.rkt" (current-browser-launcher . SERVICE_HANDLE))
 ("tui/component.rkt" (current-render-hooks . SERVICE_HANDLE))
 ("tui/input/state-types.rkt" (current-input-prompt-width . CONFIGURATION))
 ("tui/keybindings/binding-resolver.rkt" (current-keybindings-path . CONFIGURATION))
 ("tui/renderer.rkt" (current-assert-width . CONFIGURATION))
 ("tui/render-loop/watchdog.rkt" (current-streaming-watchdog-ms . CONFIGURATION)
                                 (current-busy-watchdog-ms . CONFIGURATION))
 ("tui/render/status-line.rkt" (current-show-context-pressure? . CONFIGURATION))
 ("tui/state-events/registry.rkt" (current-event-reducers . SERVICE_HANDLE))
 ("tui/state-ui.rkt" (widget-bar-height . CONFIGURATION))
 ("tui/terminal-input.rkt" (current-decoder . SERVICE_HANDLE))
 ("tui/terminal.rkt" (current-screen-size-provider . SERVICE_HANDLE)
                     (current-screen-size-cache-ttl-ms . CONFIGURATION))
 ("tui/theme.rkt" (current-tui-theme . CONFIGURATION))
 ("tui/tui-render-loop.rkt" (current-full-render-interval-frames . CONFIGURATION)
                            (current-resize-poll-interval-ms . CONFIGURATION)
                            (current-blink-interval-ms . CONFIGURATION)
                            (current-min-render-interval-ms . CONFIGURATION))
 ("tui/vdom-bridge.rkt" (use-vdom-render? . CONFIGURATION))
 ("util/audit-log.rkt" (current-audit-log-max-bytes . CONFIGURATION))
 ("util/capability.rkt" (current-session-capabilities . OTHER_REVIEWED))
 ("util/error/output-guard.rkt" (current-guarded-real-output-port . SERVICE_HANDLE))
 ("util/event/event-bus.rkt" (current-circuit-breaker-cooldown-secs . CONFIGURATION)
                             (current-circuit-breaker-threshold . CONFIGURATION)
                             (current-event-bus-error-handler . SERVICE_HANDLE))
 ("util/event/event-macro.rkt" (current-event-schema-registry . SERVICE_HANDLE)
                               (current-schema-version . CONFIGURATION)
                               (current-event-deserializer-registry . SERVICE_HANDLE)
                               (current-event-serializer-registry . SERVICE_HANDLE)
                               (current-event-field-registry . SERVICE_HANDLE))
 ("util/event/event-migration.rkt" (current-event-migration-registry . SERVICE_HANDLE))
 ("util/iteration/decision.rkt" (current-max-consecutive-tool-calls . CONFIGURATION))
 ("util/lockfile.rkt" (current-locks-dir . CONFIGURATION))
 ("util/racket-source-validation.rkt" (current-racket-parse-memory-limit-mb . CONFIGURATION)
                                      (current-racket-parse-timeout-ms . CONFIGURATION))
 ("util/safe-mode/safe-mode-state.rkt" (project-root . CONFIGURATION)
                                       (current-safe-mode-config . CONFIGURATION)
                                       (current-safe-mode . CONFIGURATION))
 ("util/tool-outcomes.rkt" (current-tool-outcome-observer . ITERATION_LOCAL)
                           (current-tool-phase-observer . ITERATION_LOCAL))
 ("util/truncation.rkt" (output-overflow-dir . CONFIGURATION)))

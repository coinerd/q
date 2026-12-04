;; docs/architecture/dependency-policy.rktd
;;
;; Machine-readable dependency policy for q architecture layers.
;; Tests in test-arch-boundaries.rkt and test-arch-fitness.rkt
;; load this file instead of hardcoding exception lists.
;;
;; Schema: ((section . data) ...)
;; Sections: layers, agent-llm-contracts, known-exceptions, agent-iteration-boundary,
;;           module-size, complexity-budgets, risk-notes, deep-module-conventions

;; Layer definitions with max boundary exceptions
((layers
  (runtime
   (max-exceptions . 12)
   (forbidden-from . (tools extensions))
   (rationale
    . "Runtime may depend downward on LLM provider contracts, but must not import upward into tools/extensions except via documented exceptions (including layer-adapters)."))
  (agent (max-exceptions . 2)
         (forbidden-from . (llm-concrete))
         (allowed-from . (llm-contracts))
         (rationale
          . "Agent may import owner-approved LLM contract modules only; concrete provider implementations remain forbidden"))
  (tui (max-exceptions . 0)
       (forbidden-from . (llm tools))
       (allowed-from . (runtime agent extensions util)))
  (extensions (max-exceptions . 5)
              (forbidden-from . (tui))
              (rationale . "Extensions may import from runtime/core but never TUI"))
  (llm (max-exceptions . 0)
       (forbidden-from . (runtime tools extensions))
       (rationale . "LLM providers are leaf modules with no upward imports"))
  (browser
   (max-exceptions . 0)
   (forbidden-from . (runtime tui extensions))
   (allowed-from . (agent util))
   (rationale
    . "Browser subsystem peer of tools — imports only agent/event and util. Never runtime/tui.")))
 ;; ARC-F02-F03-R2 (#10128): owner-approved narrow Agent→LLM contract rule.
 ;; Allowed modules are stable public contracts. llm/stream.rkt is a mixed
 ;; module, so only the named pure helper is admitted and only through
 ;; only-in; importing the module as a whole or importing any concrete
 ;; provider implementation remains a gate violation.
 (agent-llm-contracts
  (approval
   . "Owner-approved for milestone #904 / issue #10128: narrow stable contract imports; no concrete coupling and no interface relocation")
  (allowed-modules
   . ("llm/model.rkt"
      "llm/provider.rkt"
      "llm/provider-errors.rkt"
      "llm/token-budget.rkt"))
  (allowed-only-in
   . (("llm/stream.rkt" "accumulate-tool-call-deltas")))
  (forbidden-modules
   . ("llm/openai-compatible.rkt"
      "llm/gemini.rkt"
      "llm/azure-openai.rkt"
      "llm/conn-pool.rkt"
      "llm/http-helpers.rkt"
      "llm/request-policy.rkt"
      "llm/provider-telemetry.rkt")))
 ;; Known boundary exceptions (files that violate layer rules for documented reasons)
 ;; HISTORICAL (v0.99.88 W4: no live dated entries remain — all extension
 ;; exceptions are permanent pair waivers; see Dated format below only as
 ;; reference for pre-W4 entries):
 ;; Dated format: ((filename (rationale . "...") (owner . "...")
 ;;                           (revisit-by . "YYYY-MM-DD")
 ;;                           (boundary . tui|runtime|ui)
 ;;                           (destinations . ("module.rkt" ...))) ...)
 ;; Permanent format: ((filename (rationale . "...") (owner . "...")
 ;;                               (permanent-waiver . #t)
 ;;                               (waiver-justification . "...")
 ;;                               (boundary . tui|runtime|ui)
 ;;                               (destinations . ("module.rkt" ...))) ...)
 ;; Note: extension exceptions ALWAYS keep boundary + destinations
 ;; (pair-precise permanent waivers) — the extension fitness checker requires
 ;; them regardless of lifecycle; the runtime/agent checkers allow waivers
 ;; without destinations.
 ;; Owner and rationale are always required. Exactly one lifecycle form is required.
 ;; v0.99.87 W1: exceptions are pair-precise — each `destinations` entry is a
 ;; (source,destination) pair the exemption covers; `boundary` classifies the
 ;; crossing so Runtime and TUI exceptions are reported separately.
 ;; Permanent waivers remain tracked by exception-count and boundary-drift gates.
 (known-exceptions
  (runtime
   . ((layer-adapters.rkt
       (rationale . "explicit adapter facade routing tool/extension deps behind contained boundary")
       (owner . "runtime")
       (permanent-waiver . #t)
       (waiver-justification
        . "The adapter is the intentional composition boundary that contains all runtime-to-tool and runtime-to-extension wiring; removing it would spread forbidden imports across runtime consumers."))
      (permission/permission-gate.rkt
       (rationale
        . "BUG-0055 facade: spawn-approval (tools/builtins) consumes the resolved permission policy through this re-export plus the spawn auto-grant rule; dated so the rule relocates next to its canonical config after the W3 series")
       (owner . "runtime")
       (revisit-by . "2026-12-31"))))
  (agent . ())
  (extensions
   . ((dialog-api.rkt
       (rationale
        . "UI dialog primitives bridge to shared ui-core protocol layer (TUI-adjacent, not tui/)")
       (owner . "tui")
       (permanent-waiver . #t)
       (waiver-justification
        . "Intentional UI bridge (v0.99.88 W4): extension dialog primitives (ctx-notify/ctx-confirm/ctx-select, #721-724) integrate via the shared ui-core/ui-state-protocol layer (F3 extraction) that re-exports ui-state from tui/state-types. dialog-api is extension-framework infrastructure (runtime/extension-catalog.rkt infra list) and documented in docs/api-stability.md. No neutral ui-state protocol exists outside TUI; building one would be an abstract UI framework, which the roadmap prohibits. Consumers: extension framework + tests/test-dialog-api.rkt.")
       (boundary . ui)
       (destinations . ("ui-core/ui-state-protocol.rkt")))
      (ui-surface.rkt
       (rationale
        . "UI surface interface callbacks bridge to shared ui-core actions (TUI-adjacent, not tui/)")
       (owner . "tui")
       (permanent-waiver . #t)
       (waiver-justification
        . "Intentional UI bridge (v0.99.88 W4): extensions call UI callbacks via the parameter registry instead of importing TUI internals (ARCH-02 break); ui-core/ui-actions.rkt is the shared action protocol layer (F4). Static production consumers install callbacks: tui/tui-init.rkt and gui/main.rkt; extensions/widget-api.rkt and extensions/custom-ui-api.rkt depend on it. ui-core/ui-actions re-exports event types and runtime/settings-query.rkt; no neutral location exists without building an abstract UI framework.")
       (boundary . ui)
       (destinations . ("ui-core/ui-actions.rkt")))
      (widget-lifecycle.rkt
       (rationale . "Imports tui/component.rkt for q-component? type and make-q-component bridge")
       (owner . "extensions")
       (permanent-waiver . #t)
       (waiver-justification
        . "Intentional TUI component-model bridge (v0.99.88 W4): lifecycle widgets convert to q-components via widget->component using make-q-component/q-component? from tui/component.rkt; the q-component protocol lives in the TUI component model with no neutral equivalent (building one would be an abstract UI framework, which the roadmap prohibits). Shipped extension feature (#5253/#5254) listed as an available extension (non-infra; /activate); consumers: extension authors + tests/test-widget-lifecycle.rkt.")
       (boundary . tui)
       (destinations . ("tui/component.rkt")))
      ;; v0.99.88 W2: context.rkt exception REMOVED — the provider-registry
      ;; service is injected as a neutral host capability; the concrete registry
      ;; import lives only in runtime/extension-host-adapter.rkt (pinned by
      ;; H3 in tests/test-arch-fitness.rkt).
      ;; v0.99.88 W3: ext-package-manager.rkt exception REMOVED — the package
      ;; lifecycle capability is injected as a neutral package-host-service; the
      ;; concrete runtime/package.rkt import lives only in
      ;; runtime/extension-host-adapter.rkt (pinned by H5 in
      ;; tests/test-arch-fitness.rkt). MA-04 closed. Zero runtime-boundary
      ;; extension exceptions remain.
      )))
 ;; Agent iteration boundary (v0.99.87+)
 ;; agent/iteration/ MUST NOT require runtime/ except the documented
 ;; exceptions below. Shared iteration protocols and type predicates belong
 ;; in util/iteration/ and util/types/ (or another neutral layer).
 ;; Exception schema: ((source-file
 ;;   (source . "path")
 ;;   (destinations . (runtime/module.rkt ...))
 ;;   (kind . type-only | implementation)
 ;;   (reason . "...")
 ;;   (owner . "...")
 ;;   (revisit-by . "YYYY-MM-DD")
 ;;   (resolution . "...")) ...)
 ;;
 ;; v0.99.9x: ZERO exceptions. All four prior exceptions were eliminated:
 ;;   - loop-config.rkt / loop-phases.rkt: type predicates now come from the
 ;;     neutral shims util/types/ and util/ (no runtime/ imports).
 ;;   - main-loop.rkt: working-set construction moved behind the injected
 ;;     ensure-working-set-fn semantic operation; dead type-predicate imports
 ;;     removed. No runtime/ imports remain.
 ;;   - tool-turn-bridge.rkt: dead update-working-set-after-tools! removed;
 ;;     detect-read-spiral moved to runtime/iteration/step-executor.rkt
 ;;     (Runtime-owned). No runtime/ imports remain.
 (agent-iteration-boundary (rule . "agent/iteration/ MUST NOT require runtime/ (zero exceptions)")
                           (exceptions . ()))
 ;; Module size configuration
 (module-size (max-lines . 900) (known-large . ()))
 ;; Complexity budgets (informational in v0.22.8, enforced in v0.23.0)
 (complexity-budgets (max-lines-per-module . 900)
                     (max-function-length . 80)
                     (max-require-fan-in . 14))
 ;; Deep module conventions (v0.27.0)
 ;; Documents the sub-module directories created by the Deep Module Refactoring.
 ;; Each convention specifies the parent module, sub-directory, and budget.
 (deep-module-conventions
  (tui/input (parent . "tui/input.rkt")
             (sub-modules . (completion-ops editing-ops history-ops state-types))
             (budget . 300)
             (convention . "Stateless operation functions. Parent re-exports."))
  (tui/keybindings (parent . "tui/tui-keybindings.rkt")
                   (sub-modules . (binding-resolver default-map mode-map))
                   (budget . 150)
                   (convention . "Keymap resolution and default maps."))
  (agent/iteration
   (parent . "agent/iteration.rkt")
   (sub-modules
    . (loop-state counters step-interpreter main-loop tool-turn-bridge loop-config loop-phases))
   (budget . 400)
   (convention . "Agent iteration loop. Migrated from runtime/ in v0.73.4. TR module in loop-state."))
  (runtime/iteration
   (parent . "runtime/iteration.rkt")
   (sub-modules . (fsm-types directive
                             retry-policy
                             tool-turn-bridge
                             counters
                             decision
                             step-interpreter
                             main-loop
                             internal))
   (budget . 450)
   (convention
    . "Iteration loop decomposition. Pure logic in counters/decision, effectful in step-interpreter, orchestration in main-loop."))
  (runtime/session-persistence
   (parent . "runtime/session-lifecycle.rkt")
   (budget . 150)
   (convention
    . "Session persistence and crash recovery. Extracted from session-lifecycle for testability."))
  (runtime/session-index
   (parent . "runtime/session-index.rkt")
   (sub-modules . (schema query mutations))
   (budget . 400)
   (convention . "Session tree operations. Parent kept for consumer compatibility."))
  (runtime/context-assembly (parent . "runtime/context-assembly.rkt")
                            (sub-modules . (budgeting selection serialization config))
                            (budget . 250)
                            (convention .
                                        "Context budget, message selection, serialization, config."))
  ;; v0.80.4: Logical runtime sub-packages (not yet physical sub-dirs)
  ;; These document the intended grouping. Physical move deferred to v0.82+.
  (runtime/session-logical
   (convention
    .
    "Session lifecycle, persistence, migration, types, config, compaction, FSM, controls, events, mutations, index")
   (files
    . "session-store*, session-index*, session-persistence, session-migration, session-types, session-config, session-compaction, session-controls, session-events, session-mutation, session-fsm, session-lifecycle*, session-switch")
   (status . "logical-only"))
  (runtime/goal-logical
   (convention
    . "Goal system: runner, state, types, checks, evidence, evaluator, codec, agent-evaluator")
   (files
    .
    "goal-runner, goal-state, goal-types, goal-checks, goal-evidence, goal-evaluator, goal-codec, goal-agent-evaluator")
   (status . "logical-only"))
  (runtime/compaction-logical
   (convention . "Context compaction: compactor, prompts, hooks, LLM bridge")
   (files
    .
    "compactor, compactor-llm-bridge, compaction-hooks, context-summary, incremental-summarizer, branch-summarizer")
   (status . "logical-only"))
  (runtime/credential-logical
   (convention . "Credential backends: auth-store, credential-backend, oauth, credentials/ sub-dir")
   (files . "auth-store, credential-backend, oauth, oauth-callback, credentials/*")
   (status . "partial — credentials/ sub-dir exists; top-level facades remain"))
  (extensions/gsd-planning (parent . "extensions/gsd-planning.rkt")
                           (sub-modules . (command-normalization execution-policy plan-diff))
                           (budget . 130)
                           (convention . "Pure logic extracted from GSD planning."))
  (extensions/gsd (parent . "extensions/gsd-planning.rkt")
                  (sub-modules . (command-handlers tool-handlers))
                  (budget . 350)
                  (convention . "GSD command/tool dispatch extracted from gsd-planning facade."))
  (extensions/github/handlers (parent . "extensions/github/tool-handlers.rkt")
                              (sub-modules . (issue-ops pr-ops milestone-ops))
                              (budget . 425)
                              (convention . "GitHub tool handler decomposition."))
  (extensions/racket-tooling (parent . "extensions/racket-tooling-handlers.rkt")
                             (sub-modules . (analysis formatting rewrite))
                             (budget . 420)
                             (convention . "Racket tooling: check, edit, codemod handlers."))
  (agent/event-structs
   (parent . "agent/event-structs.rkt")
   (sub-modules . (base message-events provider-events session-events tool-events turn-events))
   (budget . 500)
   (convention . "Event struct definitions by domain.")))
 ;; Composition roots — modules with high fan-out (>25) that wire dependencies
 ;; from multiple layers. These are expected to have large require lists.
 ;; Adding new composition roots requires justification (e.g., new subsystem wiring).
 ;; v1.01.04: `agent/loop.rkt` is retained below only as a historical fan-out metric
 ;; entry; its source header declares a stable turn API, not a composition root.
 ;; Canonical composition-root descriptions live in docs/architecture/overview.md.
 (composition-roots
  .
  (("runtime/agent-session.rkt"
    (fan-out . 33)
    (rationale . "Central session orchestration — wires runtime, tools, extensions, LLM, events"))
   ("tui/tui-render-loop.rkt"
    (fan-out . 29)
    (rationale . "TUI render loop — wires terminal, VDOM, state, layout, streaming"))
   ("agent/loop.rkt" (fan-out . 27)
                     (rationale
                      . "Historical fan-out entry only; source header declares a stable turn API, not a composition root"))
   ("runtime/session/session-lifecycle.rkt"
    (fan-out . 26)
    (rationale . "Session lifecycle — wires persistence, config, events, compaction"))
   ("agent/iteration/main-loop.rkt"
    (fan-out . 25)
    (rationale . "Iteration loop — wires step interpreter, FSM, tool bridge, streaming"))
   ("runtime/turn-orchestrator.rkt"
    (fan-out . 22)
    (rationale
     .
     "Turn orchestration — wires context assembly, LLM streaming, tool execution, memory injection"))))
 ;; R-18: Pure modules — must not gain I/O imports
 ;; Format: ((module-path . allowed-current-impurities) ...)
 (pure-modules (decision . ("runtime/iteration/decision.rkt" . ()))
               (evidence-repair-format . ("extensions/gsd/evidence-repair-format.rkt" . ()))
               (event-payloads . ("util/event/event-payloads.rkt" . ()))
               (event-codec . ("util/event/event-codec.rkt" . ()))
               (prompt-preparation . ("runtime/session/session-prompt-preparation.rkt" . ()))
               (context-boundary . ("runtime/session/session-context-boundary.rkt" . ())))
 ;; R-19: Parser modules — must not require I/O modules
 ;; Format: (module-path ...)
 (parser-modules ("extensions/gsd/command-parser.rkt" "tui/command-parse.rkt" "cli/args.rkt"))
 ;; R-20: Provide surface budget
 ;; Alert when public API of a single module exceeds this count.
 (provide-surface-budget (max-per-module . 150) (alert-threshold . 100))
 ;; R-21: Hotspot budget policy
 ;; Files with hotspot score > warn-threshold should have a risk-note entry.
 ;; Files with score > block-threshold without a risk-note will fail CI.
 ;; Format of risk-notes: ((file-path (risk . "description") (owner . "team")) ...)
 (hotspot-budget
  (warn-threshold . 15000)
  (block-threshold . 20000)
  (risk-notes
   . (("runtime/agent-session.rkt"
       (risk . "Central session orchestration; high fan-in, hard to decompose further")
       (owner . "runtime"))
      ;; ARC-METRIC-R2 (#10129): the blocking threshold applies to every
      ;; scanned file, not only the top-ten heuristic window. These existing
      ;; high-score files are explicitly acknowledged rather than refactored
      ;; for a metric.
      ("runtime/working-set.rkt"
       (risk . "Working-set construction and convergence policy; dense coordination surface")
       (owner . "runtime"))
      ("agent/blackboard-reducer.rkt"
       (risk . "Blackboard wave reducer; dense state transition and ownership logic")
       (owner . "agent"))
      ("llm/token-budget.rkt"
       (risk . "Provider token accounting across streaming and retry paths")
       (owner . "llm"))
      ("tools/scheduler-execution.rkt"
       (risk . "Tool execution scheduler; timeout, cancellation and result ordering boundary")
       (owner . "tools"))
      ("tools/scratch.rkt"
       (risk . "Scratch-space tool with embedded policy and rendering logic")
       (owner . "tools"))
      ("tui/cell-buffer.rkt"
       (risk . "Terminal cell buffer; rendering state and diff bookkeeping")
       (owner . "tui"))
      ("tui/char-width.rkt"
       (risk . "Unicode width tables and grapheme handling")
       (owner . "tui"))
      ("tui/keymap.rkt"
       (risk . "Key sequence resolution and binding precedence tables")
       (owner . "tui"))
      ("tui/tree-view.rkt"
       (risk . "Tree view layout and interactive traversal state")
       (owner . "tui"))
      ("interfaces/rpc-mode.rkt"
       (risk . "JSON-RPC session lifecycle and method dispatch surface")
       (owner . "interfaces"))
      ("interfaces/sdk-core.rkt"
       (risk . "SDK session facade with compatibility and lifecycle adapters")
       (owner . "interfaces"))
      ("extensions/quarantine.rkt"
       (risk . "Extension quarantine verification and trust-boundary checks")
       (owner . "extensions"))
      ("runtime/settings.rkt"
       (risk
        . "Central settings with 221 provides — provider schemas, credential helpers, model defaults; high surface by design")
       (owner . "runtime"))
      ("runtime/session/session-lifecycle.rkt" (risk . "Session lifecycle FSM; high state complexity")
                                               (owner . "runtime"))
      ("scripts/run-tests/classify.rkt"
       (risk
        . "Single discovery/classification implementation for local and CI: metadata parsing, suite predicates, lane exclusions, ownership maps and inventory gates; merged from three modules so it stays the only vocabulary")
       (owner . "tools"))
      ("scripts/run-tests/runner.rkt"
       (risk
        . "Bounded parallel/queue execution with process-group ownership, per-file timeouts, result-multiset validation and telemetry; a false green here hides every downstream failure")
       (owner . "tools"))
      ("scripts/run-tests/reporting.rkt"
       (risk
        . "Shared result parsing and evidence rendering for every local, CI-sharded and aggregate run; repeatedly changed during the testing-framework campaigns, so a false green here hides downstream verdicts")
       (owner . "tools"))
      ("scripts/run-tests.rkt"
       (risk
        . "Parallel test runner with subprocess orchestration, output parsing, and suite management")
       (owner . "tools"))
      ("llm/openai-compatible.rkt"
       (risk
        . "OpenAI-compatible provider adapter: request building, SSE parsing, phase-aware timeouts, reasoning_content round-trip; grew with provider hardening (v0.99.78)")
       (owner . "llm"))
      ("llm/http-helpers.rkt"
       (risk
        . "Shared provider HTTP request boundary: URL parsing, status checking, structured failure context with redacted header retention, Retry-After parsing (delta-seconds + HTTP-date), connect/TTFB-bounded sendrecv, and close-once response-port lifecycle; grew with request-lifecycle ownership (v1.00.13 W3/W4)")
       (owner . "llm"))
      ("sandbox/subprocess.rkt"
       (risk
        . "Shell subprocess execution with resource limits, timeout handling, and output capture; security-sensitive boundary")
       (owner . "hardening"))
      ("tui/tui-render-loop.rkt"
       (risk . "TUI render loop with streaming state, VDOM diffing, and layout; high visual-coupling")
       (owner . "tui"))
      ("tui/tui-init.rkt"
       (risk
        .
        "TUI composition root with session startup, extension wiring, and campaign command integration")
       (owner . "tui"))
      ("tui/state-events/core-handlers.rkt"
       (risk
        . "Central TUI event reducer dispatch with campaign, verification, and lifecycle integration")
       (owner . "tui"))
      ("runtime/session/session-store-tree.rkt"
       (cycle-resolved . "v0.74.1")
       (risk
        . "Session store tree operations; formerly circular with session-store.rkt via lazy-require; now uses parameter injection")
       (owner . "runtime"))
      ("extensions/gsd/core.rkt"
       (risk
        .
        "GSD planning core with wave execution, state machine dispatch, and high co-change coupling")
       (owner . "extensions"))
      ("extensions/gsd/delivery-coordinator.rkt"
       (risk
        . "Delivery orchestration has high dependency fan-in; retain authenticated proof/review boundaries and production-entry regression coverage when decomposing")
       (owner . "extensions"))
      ("extensions/gsd/wave-docs.rkt"
       (risk
        . "Wave document I/O and PLAN.md index management: parsing, dual-write status transitions, consistency and lint surfaces; crossed the block threshold with declared-arrow-path identity (BUG-0081)")
       (owner . "extensions"))
      ("tui/commands.rkt"
       (risk . "TUI command dispatch with slash command routing and mode-specific handling")
       (owner . "tui"))
      ("gui/main.rkt"
       (risk
        . "GUI composition root: window/frame wiring, editor and transcript views, event bridging; broad single-file surface by design")
       (owner . "gui"))
      ("tui/state-events.rkt"
       (risk . "TUI state event dispatch; large enum of UI event types with high change frequency")
       (owner . "tui"))
      ("tui/terminal-input.rkt"
       (risk . "Terminal input handling with mouse, key, and paste event parsing")
       (owner . "tui"))
      ("interfaces/sessions.rkt" (risk . "Session interface with SDK bindings, large provide surface")
                                 (owner . "interfaces"))
      ("llm/gemini.rkt" (risk .
                              "Gemini provider with streaming, tool calling, and multi-modal support")
                        (owner . "provider"))
      ("tools/scheduler.rkt"
       (risk . "Tool scheduler with parallel execution, timeout management, and coordination")
       (owner . "tools"))
      ("runtime/turn-orchestrator.rkt"
       (risk
        .
        "Composition root — turn orchestration wires context assembly, LLM, tools, memory; high complexity score 25051")
       (owner . "runtime"))
      ("runtime/tool-coordinator.rkt"
       (risk
        . "Tool execution coordinator with parallel dispatch, timeout, error classification, and retry; high complexity score 21408")
       (owner . "runtime"))
      ("llm/stream.rkt"
       (risk
        .
        "LLM streaming abstraction with SSE parsing, chunk accumulation, and provider-specific handling")
       (owner . "provider"))
      ("llm/anthropic.rkt"
       (risk . "Anthropic Claude provider with streaming, tool use, and extended thinking")
       (owner . "provider"))
      ("tui/terminal.rkt"
       (risk . "Terminal abstraction layer with platform-specific rendering and CSI sequences")
       (owner . "tui"))
      ("tui/state-ui.rkt" (risk . "TUI UI state management with overlay, selection, and widget state")
                          (owner . "tui"))
      ("wiring/run-modes.rkt"
       (risk
        .
        "Composition root — wires all subsystems (CLI, TUI, session, agent loop); high complexity score 44712")
       (owner . "core"))
      ("tools/builtins/spawn-subagent.rkt"
       (risk
        .
        "Subagent spawning tool with capability filtering, role loading, and serialization; score 33978")
       (owner . "tools"))
      ("runtime/context-assembly/state-aware-builder.rkt"
       (risk
        . "State-aware context builder with blackboard integration and memory injection; score 28032")
       (owner . "runtime"))
      ("extensions/gsd/state-machine.rkt"
       (risk . "GSD state machine with wave/phase transitions and event dispatch; score 21096")
       (owner . "extensions"))
      ("runtime/settings-query.rkt"
       (risk
        .
        "Settings query module with 226 provides — accessors for all config keys; high surface by design; score 61380")
       (owner . "runtime"))
      ("tui/state-types.rkt"
       (risk
        .
        "TUI state type definitions with 358 provides — all UI state accessors and predicates; score 49868")
       (owner . "tui"))
      ("runtime/auto-retry.rkt"
       (risk
        . "Retry engine: exponential backoff, per-type budgets, cumulative ceiling, circuit breakers, partial-recovery unwrap, and cancellation-aware sleep (v0.99.93 #9280)")
       (owner . "runtime"))
      ("extensions/gsd/command-handlers.rkt"
       (risk
        . "GSD command dispatch + wave prompt builder; grew via delivery-verifier fixes #9382/#9386/#9390; high change frequency")
       (owner . "extensions"))
      ("llm/conn-pool.rkt"
       (risk
        . "Connection pool with keep-alive reuse, stale-connection detection and transparent retry (#9517 W1B), and health-check gating; grew with v1.00.17 executor hardening; score 80682")
       (owner . "llm"))
      ("extensions/gsd/go-orchestrator.rkt"
       (risk
        . "GSD /go campaign orchestrator: wave sequencing, failure-context steering and auto-retry wiring (#9513/#9515), role re-anchoring (#9514), worktree isolation toggling (#9512); v1.00.17 executor hardening; score 24400")
       (owner . "extensions"))
      ("extensions/gsd/delivery-verifier.rkt"
       (risk
        . "Registered Verify execution and frozen-command expansion: owned-proof capture and fail-fast multiline integration raise score to 20311. Pure command grammar is extracted into verify-command-format; keep execution boundary narrow. Behavioral early-failure/sentinel and exact-proof binding regressions guard changes.")
       (owner . "extensions"))
      ("extensions/gsd/responsibility-inventory.rkt"
       (risk
        . "Canonical GSD effect/dependency inventory: automatic review adds fresh-session, checkpoint, usage and receipt-worktree classifications; score 20490. Keep behavior in bounded modules; inventory drift gates cover every registered module.")
       (owner . "extensions"))
      ("extensions/gsd/wave-executor.rkt"
       (risk
        . "GSD wave executor: prompt assembly with inlined reference material (BUG-0023), checkpoint-commit contract + dirty-state hand-off capture (BUG-0030); score 20780")
       (owner . "extensions"))
      ("extensions/loader.rkt"
       (risk
        . "Extension discovery/reload with wide compiled/ purge + in-process fresh-namespace reload (BUG-0047, v1.00.22 W3); grew with bytecode-recovery seam; score 59920")
       (owner . "extensions"))
      ("scripts/run-tests/inventory.rkt"
       (risk
        . "Fast-lane file inventory with ownership matrix reconciliation and tier semantics; grew with the v1.00.28 workload census and grouped-lane governance; score ~21192")
       (owner . "tools"))
      ("scripts/ci/cohort-report.rkt"
       (risk
        . "Test cohort measurement report builder (census/final-cohort aggregation, per-row verdict binding); grew with the v1.00.28 measurement campaign; score ~20888")
       (owner . "tools"))
      ("ci/prepared-environment/compiled-root.rkt"
       (risk
        . "Trusted compiled-root producer/consumer: launch-root verification, per-load digest table, install-map enumeration/build with round-3 loud enumeration/walk diagnostics; grew across the W1a C-lane repair rounds (#9876-#9888) by authorized scoped rounds; score ~22010")
       (owner . "ci"))
      ("info.rkt"
       (risk
        . "Package metadata (package definition, compile-omit-paths) — not decomposable; the score is churn-driven, not size or complexity: touched by nearly every release/version-bump commit (713) against 30 LOC; score ~21390")
       (owner . "core"))))))

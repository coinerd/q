## v1.03.13 — 2027-01-02

Released 2027-01-02.

**Release candidate for milestone #930.** The date above records RC preparation.
Tagging and publication require separate authorization.

### User-Visible Changes

- Controlled evaluations now compare policy-aware tool advertisement (E3) on four workload
  families: multi-file changes, debugging, partial recovery and tool discovery with approval
  safeguards. The schedule identifies the treatment, not the order of execution. Projection
  changes what the model sees, never what it may execute.
- The campaign ledger records each physical request once. Admission checks the serialized
  request and reserved output against both arm and campaign limits. Reservations and cumulative
  settlement checkpoints are not additional usage. Subscription-only reporting skips pricing,
  including on failure. Cumulative rejection blocks further sends even if a smaller request fits.
- Terminal evidence is sized, sealed, written and checked on reload as the same immutable record.
  Bounded diagnostics retain the primary failure separately from later storage faults. A failed
  directory sync or reload does not imply that a completed rename was rolled back.
- Reports now show chronological tool surfaces for each pair and distinguish recovery success,
  failure, unavailable evidence and inapplicable tasks. Separate elapsed phases measure setup,
  permissions, tools, request preparation, admission, verification and persistence. These phases
  do not replace the model-time budget or execution deadline.

### Verification and Limitations

- **Limited experiment, not a general savings claim.** Only two of eight scheduled r17 pairs
  completed, both multi-file. In each, first-request input fell from 6,391 tokens with E3 OFF
  to 1,805 ON. Across those pairs, total input fell from 87,780 to 15,950 tokens and requests
  from 13 to 8. All five fewer requests came from one pair whose OFF arm had three approval
  denials. Both treatments passed both tasks. These observations do not establish causality,
  general effectiveness, latency savings or a reason to enable E3.
- r16 and r17 each stopped early and remain **ABSTAIN**. Both single-use allocations are spent.
  r17 stopped during terminal persistence. The corrections address reproducible defects, but
  the exact historical initiating exceptions remain unknown. Dedicated recovery and approval
  workloads were not reached in r17, and trusted completion verification was not exercised.

### Breaking / Behavior Changes

- No default behavior or permission changes. Evaluation consumers should read treatment from
  the manifest and use sealed arm records. Missing terminal evidence is not a failed task or a
  zero measurement. Independent oracle passes are not trusted verification calls.

### Migration Notes

- No configuration, session or historical ledger rewrite is needed. Keep historical records
  unchanged; the new recovery and timing measurements cannot be inferred retroactively.

### Testing

- The accepted implementation passed a 16-arm offline loopback rehearsal, interruption and
  persistence fault controls, protected CI and fresh isolated Racket 9.3 qualification.
  Simulated outcomes are not additional experimental observations.

### Operational / Release

- Local qualification now requires a successful preflight process **and** exactly one explicit
  seven-gate pass with no skips. A zero exit alone is insufficient.
- **Not activated:** E3 and trusted completion verification remain opt-in and OFF by default.
  No capability promotion, permission expansion or release-policy change. Issue closure records
  delivery of research and offline tooling, not approval to run another campaign or publish.

---

## v1.03.12 — 2026-12-25

Released 2026-12-25.

> **Autonomous coding efficiency and practical reliability** (milestone #929, preparation only).
> This release adds local CPU/allocation improvements to tool-schema serialization, direct bounded
> completion-gate telemetry for offline measurement, an OFF-by-default policy-aware tool-schema
> projection prototype, and corrected ON-only research metric semantics. **Not demonstrated**:
> real-model input/request reduction, incremental effectiveness, statistical significance, or any
> activation recommendation. Policy-aware projection remains OFF by default and trusted completion
> verification remains opt-in and OFF by default. G1–G34, ADR-0015 `#:opaque`, #10270, W17 ABSTAIN,
> sandbox/approval boundaries, frozen thresholds, historical r1–r9 and r8/r9 sealed evidence, and
> all `v1.activation.*` defaults are unchanged.
>
> **Activated**: generation-keyed serialized tool-schema cache (local CPU/allocation only) and
> persisted bounded gate telemetry in the controlled offline campaign driver. **Not activated**:
> policy-aware tool-schema projection (default OFF), any `v1.activation.*` default, default gate
> enablement, capability promotion, live campaign, marker consumption, publication or tag.

### User-Visible Changes

- **Serialized tool-schema cache.** A generation-keyed weak cache invalidated on registry
  mutations eliminates repeated schema serialization per turn (1000-serialization offline CPU
  29–30 → 1–2 ms, allocated bytes 48,495,168 → ~2,476,080). Output is byte-identical; **0 token
  effect**.
- **Direct bounded gate telemetry and corrected metric semantics.** Allowlisted enum/counter/boolean
  events are persisted through the controlled campaign driver, `campaign.json` and
  `pair-report.json` for ON arms only. Refused completion is distinguished from proven premature
  claims; runs with zero gate verification exercise are distinguished from runs containing
  ordinary non-completion tool batches and verified independently per run. Verification attempts
  and elapsed verification time are aggregated across all applicable evidence events/batches
  while preserving the final verification result. OFF arms are reported `"not-applicable"` and
  ON-only aggregates never mix OFF arms. Historical r1–r9 records without telemetry remain
  `"unavailable"`.
- **Policy-aware tool-schema projection prototype (default OFF).** When explicitly enabled in an
  offline or controlled configuration, only tools conclusively unavailable under a strict deny-all
  approval policy are omitted from the provider-facing schema list. Approval-requiring tools,
  auto-approved tools and tool-owned-approval `spawn-*` tools are preserved; the registry,
  extension semantics, dynamic capability checks and execution-time authorization are unchanged.
  Interactive/permissive policies project nothing. Measured offline projection: 36 → 7 tools,
  26,819 → 7,094 serialized per-tool schema bytes (26,856 → 7,102 bytes for the serialized
  `tools` array; 19,754 fewer bytes on an identical complete request), 4,931 estimated tokens
  saved per request (bytes/4 estimate, **not** realized provider usage).

### Verification and Limitations

- No live provider campaign was executed. Offline loopback rehearsals run the 18 paired runs
  through the production controlled provider, streaming adapter and ledger. At the receiving
  loopback HTTP endpoint, after production adapter serialization, projection OFF/ON was verified
  for exact tool identities, serialized schema sizes and complete request sizes on every request.
- ≥25% input reduction is promising only in offline estimated projected-surface terms
  (≈690,340 estimated tokens across 140 r9 requests, ~73.2% of measured input) and **unmeasured on
  a real model**. ≥15% request reduction (≥21/140) remains **not demonstrated**. CPU savings,
  serialized-byte reductions, estimated tokens and realized provider usage are reported separately.
- W17's ABSTAIN conclusion, the nine paired ties, immutable r8/r9 records and the corrected W17
  evaluation JSON are preserved; no r8/r9 record was relaunched, edited or reinterpreted.

### Breaking / Behavior Changes

- None. Session JSONL remains append-only; tool contracts, CLI/TUI/RPC surfaces, sandbox/approval
  boundaries, Typed Racket boundaries, frozen thresholds and activation defaults are unchanged.
  Feature-off telemetry and projection paths are byte-identical to v1.03.11.

### Migration Notes

- None. Existing deployments keep v1.03.11 behavior with no session rewrite, configuration
  migration or ledger rewrite. Policy-aware projection is a runtime parameter defaulting to OFF.

### Testing

- Failing-first regressions and focused/impact tests for gate telemetry, ON/OFF metric semantics,
  schema projection, loopback rehearsal, admission accounting, offline evaluation and streaming
  compatibility passed locally. Exact-head independent reviews were APPROVED and protected CI on
  the implementation PRs was green. `./qt quick` and local focused runs are reproduction/impact
  feedback only; protected CI remains authoritative.

### Operational / Release

- Milestone #929 workstream issues are closed with merge-SHA evidence; the milestone itself
  remains open pending separate owner authorization for publication. Closure of workstream issues
  is administrative, not an effectiveness finding.
- No live provider request, campaign authorization, marker consumption, activation, default or
  permission expansion, capability promotion, publication, tag or release-policy change was made
  by this release candidate. Verify installation with `bin/q --version`.

---

---

## v1.03.11 — 2026-12-24

Released 2026-12-24.

> **Trusted execution evidence and verified task completion** (milestone #928). This release makes
> the existing opt-in completion-verification path operational with runtime-owned trusted evidence,
> adds indexed multi-tool streaming compatibility, and hardens campaign accounting, diagnostics and
> resilience. A single controlled real-model D2 evaluation was executed and reconciled with 18/18
> verified tasks and nine complete paired ties; the outcome is ABSTAIN. **Not demonstrated**:
> incremental effectiveness, statistical significance, productivity improvement, or any activation
> recommendation. Trusted completion verification remains opt-in and OFF by default. G1–G34,
> ADR-0015 `#:opaque`, #10270, sandbox/approval boundaries, frozen thresholds, historical verdicts
> and all `v1.activation.*` defaults are unchanged.
>
> **Activated**: runtime-owned trusted evidence and opt-in completion verification (still OFF by
> default), indexed multi-tool streaming compatibility, revised campaign accounting/admission and
> ceilings, redacted diagnostics and the offline corrected evaluation artifact. **Not activated**:
> any capability-effectiveness claim, any `v1.activation.*` default, default gate enablement, new
> live campaign, marker consumption, evidence pooling, publication or tag.

### User-Visible Changes

- **Trusted runtime execution evidence and opt-in completion verification.** A single verification
  authority, content-based workspace revision identity, immutable exec-context metadata and a
  runtime-owned evidence producer now feed the completion gate. Evidence is appended to the existing
  session record; no new persistence format is introduced. The gate remains OFF by default, fails
  closed when enabled but unavailable, and never accepts model-written tool arguments as proof of
  completion. No second verifier, no LLM verifier and no capability promotion was added.
- **Indexed multi-tool streaming compatibility.** Multi-tool stream identity is preserved through
  indexed compatibility handling without weakening the existing retry-classification contract.
- **Improved campaign accounting, admission and resilience.** Physical requests, completed streams,
  measured usage and encumbered reservations are separated; local rejections are explicit; strict
  assembly accounting is preserved. Revised per-run and cumulative ceilings keep the independent
  per-send output cap at `3333`, mark serialized-byte admission as authoritative, and distinguish
  continuable per-run budget exhaustion from fail-closed cumulative exhaustion. Typed transport
  diagnostics permit bounded continuation only for isolated transport failures with conclusive
  accounting and intact identity/isolation.
- **Redacted diagnostics and offline measurement correction.** A passive tool-outcome observer,
  scheduler operation-stage notes and bounded economy fields make campaign failures diagnosable
  without retaining raw arguments, payloads, messages, paths or rationales. A separate offline
  corrected evaluation repairs five W16 measurement interpretations without editing immutable
  campaign records. Gate exercise, gate attempts, verification overhead and premature claims are
  reported as unavailable rather than fabricated; the underlying measured quantities retain honest
  names.

### Verification and Limitations

- The D2 r9 campaign was consumed once under `single_use` and completed with `accounting-integrity
  #t`, 18/18 verified tasks and 9/9 paired oracle-verified ties. r8 remains fail-closed incomplete
  evidence and was never relaunched; no r8/r9 record was edited, regenerated or reinterpreted as a
  new measurement.
- The primary outcome is saturated and the retained evidence does not include a durable trusted
  gate-verification record, so neither ADOPT nor REJECT is supportable. No statistical significance
  is claimed and no default activation follows. Details are in
  `.planning/v10311-campaign/W17-FINAL-EVALUATION.md`.
- Results are specific to the qualified model/backend and workload set. The 39 denials observed in
  12 arms are non-interactive approval safeguards; mistake versus friction attribution is
  unavailable from redacted evidence.

### Breaking / Behavior Changes

- None. Session JSONL remains append-only; tool contracts, CLI/TUI/RPC surfaces, sandbox/approval
  boundaries, Typed Racket boundaries, frozen thresholds and activation defaults are unchanged.

### Migration Notes

- None. Existing deployments keep v1.03.10 behavior with no session rewrite, configuration
  migration or ledger rewrite. Completion verification only affects callers that explicitly enable
  it, and no production caller enables it by default.

### Testing

- Focused and impact-selected suites for trusted evidence, completion verification, streaming
  compatibility, admission accounting, transport diagnostics, budget exhaustion, evidence
  diagnostics and offline evaluation passed during W11–W17. Protected CI on the implementation PRs
  was green with zero failed checks; exact-head and final-report independent reviews were
  APPROVED. `./qt quick` was used only as local reproduction; protected CI remains authoritative.
- Release-candidate generated surfaces, regression qualification, protected CI and merge evidence
  are recorded in `.planning/V1.03.11-RC-REPORT.md`.

### Operational / Release

- All 18 milestone #928 issues are closed with merge or disposition evidence; milestone #928 itself
  remains open pending separate owner authorization for publication. Closure of closeout issues is
  administrative, not an effectiveness finding.
- No live provider request, additional allocation, relaunch, replacement, probe, fallback, model
  substitution, publication, tag, capability promotion, default change or release-policy change was
  made by the release candidate. Verify installation with `bin/q --version`.

## v1.03.10 — 2026-12-22

Released 2026-12-22.

> **Autonomous coding and task completion** (milestone #927). This release adds advisory native-tool
> discovery guidance, extends the existing deterministic coding evaluation to seven multi-file
> workloads with strengthened behavioral oracles, and adds an opt-in completion-verification gate
> that is disabled by default. Shadow-only recovery assessment is hardened without changing
> production steering. Frozen runtime performance thresholds are preserved and re-measured; no live
> provider campaign, capability activation, default promotion or release-policy change was made.
> **Activated**: improved advisory native-tool descriptions, additive offline coding-eval workloads,
> an opt-in completion-verification gate that remains off by default, and shadow-only recovery
> assessment. **Not activated**: any capability-effectiveness claim, live provider experiment,
> completion gate in production, `v1.activation.*` default, marker consumption or evidence pooling.
> **Not demonstrated**: real-model effectiveness, productivity improvement, or operational completion
> verification. G1–G34, ADR-0015 `#:opaque` boundaries, #10270, ABSTAIN dispositions, frozen metrics,
> sandbox/approval boundaries, `combine-with-original=false` and all `v1.activation.*` defaults
> remain unchanged.

### User-Visible Changes

- **Improved native-tool discovery guidance.** The existing `grep`, `find` and `ls` descriptions now
  give clearer advisory guidance for preferring native discovery tools over shell equivalents and
  for recursive/structured searches. This is prompt guidance only: no new tool, index, schema,
  permission, allowlist or approval path was added, and no model-adoption result is claimed.
- **Seven deterministic coding workloads with strengthened behavioral verification.** The existing
  `benchmarks/eval` harness now exposes `bug-fix`, `feature`, `refactor`, `diagnose`,
  `interface-change`, `test-fix` and `partial-recovery`. New work is additive: independent
  behavioral oracles, negative controls and per-subgoal economy evidence. A follow-up closed two
  oracle gaps with trusted config-variation and byte-identical original-test checks. All seven
  tasks pass offline with `verified-completion? = #t`; this proves the measurement surface only,
  not model effectiveness.
- **Opt-in completion verification.** `set-task-state` can require independent verification evidence
  from trusted exec-context session metadata. The gate is **disabled by default**, has a bounded
  three-attempt budget, and rejects malformed, negative or invalid metadata as
  `verification-unavailable`. Model-written tool arguments are never proof of completion. With no
  production evidence producer wired yet, enabling the gate today fails closed until a separately
  authorized milestone adds that producer.
- **Shadow-only recovery assessment.** `runtime/iteration/shadow-recovery.rkt` distinguishes
  unchanged-argument repetition from legitimate changed-condition retries, resolves exact ties by a
  deterministic lexicographic pair key, and exposes alternative-approach hints only through a
  shadow accessor. Existing production steering, cooldown and exploration-loop detection are
  unchanged.
- **Preserved runtime performance thresholds.** Re-measured p50 gates remain within the frozen
  ceilings (`q-no-prev(200)` 3,098.4 ms ≤ 3,327 ms; `q-no-prev(400)` 7,015.9 ms ≤ 7,298 ms;
  `turn-gap(400)` 31.4 ms ≤ 34.4 ms). The 200-turn errortrace-free profile reports
  `any-wrap/traverse` self 42 ms ≤ 78 ms. These are regression results, not new performance claims.

### Breaking / Behavior Changes

- None. Session JSONL remains append-only; tool contracts, CLI/TUI/RPC surfaces, sandbox/approval
  boundaries, Typed Racket boundaries and activation defaults are unchanged.

### Migration Notes

- None. Existing deployments keep v1.03.09 behavior; no session rewrite, configuration migration or
  ledger rewrite is required. The completion-verification gate only affects callers that explicitly
  enable it, and no production caller currently does.

### Testing

- Focused suites for core-tool guidance (9), coding evaluation (35), behavioral oracle (7), economy
  (2), completion verification (18), shadow recovery (11), retry policy (16), task-state inference
  (30), native-tool guidance (11), native-tools eval (19), arch parameters (12), subsystem maps
  (11) and milestone gate (83) pass. `./qt quick --changed HEAD` passed 24 files / 243 tests.
- Protected CI on implementation PRs #10362 (18/18) and #10363 (19/19) was green with zero failed
  checks. Exact-head independent reviews were APPROVED. Generated README metrics, parameter
  inventory, subsystem manifest and the current-tree tier ownership matrix were synchronized by
  their canonical generators.

### Operational / Release

- Milestone #927 tracks W1–W5; its five issues were closed with merge evidence before publication.
  Closure is administrative, not an effectiveness finding. No live provider campaign, controlled
  real-model evidence, marker consumption, capability promotion, default activation or evidence
  pooling was created. `controlled real-model = missing, never a pass` remains the honest status.
- Verify installation with `bin/q --version`.

## v1.03.09 — 2026-12-21

Released 2026-12-21.

> **Runtime efficiency and reproducible verification** (milestone #926). This
> release implements the authorized v1.03.09 W1–W5 work on top of published
> v1.03.08. It delivers authoritative interleaved benchmarks, an evidence-backed
> optimization abstention, self-contained Stage A regression fixtures,
> reproducible clean-checkout verification, fail-closed protected-CI selection,
> and reliable decorated milestone-title resolution. It makes **no new runtime
> performance claim** and changes no activation default, capability, release
> policy or published evidence.
> **Not activated**: any capability-effectiveness claim, any activation default,
> any live provider experiment, any marker consumption or any reinterpretation
> of historical evidence. G1–G34, ADR-0015, #10270, ABSTAIN dispositions, frozen
> metrics and `combine-with-original=false` are preserved.

### User-Visible Changes

- **Self-contained regression fixtures.** The six v10307 Stage A records that
  previously lived only in repo-external `.planning/` were added under
  `tests/fixtures/v10307-stage-a/` with pinned digests. The live and
  harness-correction suites now resolve fixtures inside the checkout and no
  longer walk upward into `.planning/`; fail-closed authentication, tamper and
  expiry negative controls, ABSTAIN verdicts, and `controlled-real-model =
  missing, never a pass` are retained.
- **Reproducible clean-checkout verification.** From a clean clone of the exact
  implementation commit with no `.planning/` ancestry, the affected suites and
  derived-artifact preflight pass (7/7). The reviewed tree is byte-identical to
  the merged tree.
- **Reliable protected-CI selection.** Milestone-gate protected-CI evidence is
  now selected from `ci.yml` push runs on `main` at the current HEAD. Missing,
  stale or incomplete evidence fails closed, and `ci_stale` is a blocking
  verdict; required-job checks are unchanged.
- **Reliable milestone-title handling.** Decorated titles such as
  `v1.03.08 — …` resolve to their version through a shared `pregexp` matcher,
  avoiding the plain-`regexp` `\s` pitfall while still rejecting suffix
  collisions and `#f`.
- **Evidence-backed optimization abstention.** Authoritative three-round
  interleaved benchmarks and the Typed Racket boundary audit found no material
  narrow production bottleneck that justifies code changes under the safety
  constraints. ADR-0015 `#:opaque` boundaries remain, and no production runtime
  source was changed for W1/W2.

### Verification and Limitations

- No new runtime performance claim is made. W1 measured the qualified baseline
  (p50 wall 288.8 / 1365.3 / 2841.0 / 5978.8 / 13084.4 ms at 10/50/100/200/400
  turns) and attributed residual 100→400 growth to harness bounded-preview
  serialization plus proportional production context/message state. Thresholds
  are frozen in `.planning/v10309-research/BASELINE-V1.03.09.md`.
- The release gate's `--json` mode and missing-tag traceability path now fail
  closed instead of crashing; verdict symbols are serialized as strings and a
  malformed tag object cannot raise a contract violation.
- Protected CI is authoritative for comprehensive regression claims. Local
  focused runs, `lint-all` and clean-checkout checks are necessary but not
  sufficient; no live provider campaign, controlled-real-model evidence or
  capability-effectiveness finding was produced.

### Breaking / Behavior Changes

- None. No session format, CLI/TUI/RPC contract, sandbox/approval boundary,
  activation default, Typed Racket boundary or release policy changed.

### Migration Notes

- None. Existing deployments continue with v1.03.08 behavior; no session
  rewrite, configuration migration or ledger rewrite is required.

### Testing

- Focused suites: `test-v10307-live` (16), `test-v10307-harness-correction` (7),
  `test-milestone-gate` (83), `test-gsd-milestone-truth` (26),
  `test-milestone-close-gate` (35), `test-gate-evidence-hardening` (10),
  `test-milestone-lifecycle` (11) passed. `lint-all` reported 24 passed, 0
  failed, 2 non-blocking warnings; derived regeneration and
  `preflight-derived --check` reported 7/7.
- Independent exact-head review APPROVED at `e317f0241`; PR #10355 had 19/19
  green checks and merged at `bd7fa120…` with a tree identical to the reviewed
  tree. Post-merge main had 18/18 completed checks, 0 failed.

### Operational / Release

- Milestone #926 tracks W1–W5 and is closed only after publication of this
  release. All five issues are administratively closed with their recorded
  dispositions; that is not an effectiveness or adoption finding.
- No provider campaign, capability promotion, default activation, marker reuse,
  release-policy change or evidence pooling was performed.

---

## v1.03.08 — 2026-12-20

Released 2026-12-20.

> **Offline long-session scaling, revision invalidation and development-tooling
> consolidation** (milestone #925). This release implements the authorized
> v1.03.08 W1–W6 work on top of published v1.03.07. It delivers measured offline
> context/iteration hot-path improvements, SHA-256 working-set revision
> invalidation, one fail-closed v103 feature guard, canonical derived-artifact
> regeneration and release-closeout tooling, and a Typed Racket message-boundary
> optimization. It is **not** activated capability evidence: no provider
campaign, capability promotion, `v1.activation.*` default change, retention
activation, release-policy change or productivity/token-savings claim is made.
> G1–G34, #10270, sandbox/approval boundaries, ABSTAIN verdicts, historical
dispositions, frozen metrics and `combine-with-original=false` are preserved.
> **Not activated**: any capability-effectiveness claim, any activation default,
> any live provider experiment or any reinterpretation of historical evidence.

### User-Visible Changes

- **Measured offline 200-turn scaling improvement.** W6 profiled the qualified
  v1.03.07 tree before changing code and identified Typed Racket chaperoning of
  message lists typed as `Any` as the dominant production cost. Narrow opaque
  `Message` predicates at immutable, exported message-list boundaries, together
  with set-to-hash membership and redundant-work elimination in context assembly,
  reduced the matched, interleaved offline 200-turn `q-local-excl-preview` median
  from 43,901.7 ms to 3,085.5 ms (**14.23× faster**). This is an offline
  measurement only; it is not a real-model productivity or token-saving result.
- **Scaling reported without conflating two denominators.** From 100 to 200
  turns, total offline `q-local-excl-preview` runtime grows **2.21×**
  (1,395.9 → 3,085.5 ms), while the median *turn-gap* grows only **1.07×**
  (25.3 → 27.1 ms) in interleaved opt runs. Both figures are reported as
  measured; neither is generalized beyond the offline benchmark.
- **Working-set revision invalidation.** W3 added SHA-256 revision invalidation
  through a weak side table, preserving the five-field `ws-entry` SDK shape,
  the 16-entry / 8,000-token ceiling and feature-off behavior. Provider payload
  bytes, pinned messages, compaction semantics and tool-call relationships are
  unchanged.
- **Architectural simplification and tooling.** W4 consolidated v103 feature
  gating into one fail-closed guard with an explicit task-ledger override,
  removed the test-only migration module with coverage preserved, added a single
  canonical derived-regeneration script and an environment-preflight report, and
  corrected decorated milestone-title lookup without changing release policy.
- **Benchmark attribution and hot-path repairs.** W1 corrected preview
  attribution and recorded an authoritative three-round baseline. W2 removed
  avoidable per-turn context/iteration work, with differential output pins for
  event payloads, provider bytes and message ordering.
- **Differential correctness gates and a reviewed boundary exception.** W6
  added a differential correctness suite before reordering/partitioning work and
  refined ADR-0015: callbacks remain mandatory for opaque services and nested
  opaque values, while a shallow opaque predicate is allowed for immutable
  exported records when `(Listof Any)` causes measured deep-wrap cost.

### Verification and Limitations

- Each wave had an independent exact-head review and protected CI; W3/W4/W6
  were re-reviewed at non-destructively merged exact heads. Merge trees equalled
  reviewed trees. The W6 exact head `2c3a9915d81902e9b0cf490d21724c7c083f9d7c`
  was APPROVED and protected CI was green; the integrated implementation head
  `f678da0a12bc75633031b54e2a744b0b4463c253` had green push CI.
- Frozen W2 thresholds pass: 200-turn `q-local-excl-preview` p50 is below
  15,452.85 ms and 100→200 turn-gap growth is below 2×; 10-turn ceilings are
  unchanged. Findings are offline-only and do not support a real-model
  effectiveness, adoption or savings conclusion.
- Iteration state, budget, context-fit and provider-hash differential tests,
  37 focused files / 440 assertions, lint suites, canonical derived regeneration
  and `preflight-derived --check` 7/7 were verified locally. Protected CI is
  authoritative for comprehensive regression claims.
- No controlled-real-model campaign was run. ABSTAIN, 0/4 valid paired
  controlled evidence and isolated recovery evidence remain as recorded.

### Breaking / Behavior Changes

- None. No session format, CLI/TUI/RPC contract, sandbox/approval boundary,
  activation default or release policy changed. G1–G34 and all frozen
  historical verdicts and metrics are preserved.

### Migration Notes

- None. No configuration migration, required setup change, session rewrite or
  ledger rewrite. Existing deployments continue with v1.03.07 behavior.

### Testing

- Independent exact-head reviews APPROVED for W1–W6; protected CI green on the
  reviewed heads and on the integrated implementation head (infrastructure-only
  network failures were rerun without source change).
- Focused Racket 9.3 suites: 37 files / 440 tests passed; `module+ main` tests
  for loop-state and step-interpreter run directly; `lint-tests`,
  `lint-format`, metrics lint and canonical derived preflight passed.
- Differential suites pin context assembly events, provider bytes, message
  ordering, tool-call cleanup and provider-hash cache stability. Frozen scaling
  thresholds are verified against matched, interleaved, three-round offline
  benchmarks.

### Operational / Release

- Milestone #925 tracks W1–W6 and is closed only after publication of this
  release. All six issues are administratively closed with their recorded
  dispositions; that is not an effectiveness or adoption finding.
- No provider campaign, capability promotion, default activation, retention
  activation, marker reuse, release-policy change or evidence pooling was
  performed. Verify with `bin/q --version` after installation.

## v1.03.07 — 2026-12-19

Released 2026-12-19.

> **Controlled Agent Effectiveness & Capability Activation — evidence and
> qualification infrastructure only** (milestone #924). This release delivers
> evaluation seams, durable accounting, streaming compatibility, credential and
> execution-path qualification, isolated recovery support, and integrity-register
> regeneration. It does **not** deliver capability effectiveness, productivity,
> adoption, or activation evidence. All `v1.activation.*` defaults remain `#f`;
> G1–G34, sandbox/approval boundaries, historical dispositions and frozen metrics
> are unchanged. **Not activated**: any capability effectiveness claim, any
> `v1.activation.*` default, any provider campaign, experimental repetition,
> tagging, or release-policy change.

### User-Visible Changes

- **Evaluation and qualification infrastructure delivered.** PR #10318 and
  #10319 added deterministic evaluation seams, workload matrices and offline
  fixtures. PR #10328 repaired streaming compatibility for the qualified
  backend, and PR #10329–#10332 corrected credential resolution, authority-root
  preflight, the full execution path and idempotent campaign provisioning.
  These are harness and qualification improvements, not capability results.
- **Durable accounting and authorization isolation delivered.** PR #10326,
  #10327 and #10334 repaired per-run accounting, authorization isolation and
  JSON key handling. The historical ledger (8 unresolved rows / 888,192
  encumbered tokens), the failed final allocation row (97,471 reserved), the
  qualified 23 requests / 25,122 measured tokens and the isolated recovery
  5 requests / 4,957 measured tokens are preserved separately. All five
  single-use markers remain consumed and are never reused.
- **Recovery support delivered, evidence kept isolated.** PR #10333 added a
  single-arm recovery driver; the completed recovery run is reported only with
  `combine-with-original=false`. It is not pooled with original observations and
  does not change the verdict.
- **Offline evidence evaluation completed.** Independent evaluation, W4 decision
  and W5 qualification records were produced and reviewed. W3 controlled
  comparisons remain deferred (0/4 valid paired controlled-real-model evidence),
  W4 remains `ABSTAIN`, and all activation defaults stay `#f`. The closeout
  issues are administratively closed with board Status `Done`; that is not an
  effectiveness, adoption, or release-authorization claim.
- **Derived integrity artifacts regenerated.** PR #10335 restored canonical
  tier-ownership and SHA256SUMS artifacts through generators only, with no
  source, default, protocol, accounting or release-policy change.

### Verification and Limitations

- Independent exact-head review `APPROVED` for the closeout and derived-artifact
  repair; protected CI clean at the exact head with `release-readiness` skipped.
- The isolated Racket 9.3 qualification environment resolves `raco fmt`;
  `preflight-derived --check` passes 7/7 there. Local `./qt default` and the
  final full lint run were not completed and are not claimed as passes; protected
  CI is authoritative for comprehensive regression claims.
- No controlled-real-model effectiveness claim is made. No capability is
  promoted, no default is activated, and no new live campaign is authorized by
  this release.

### Breaking / Behavior Changes

- None. No `v1.activation.*` default, sandbox/approval boundary, CLI/TUI/RPC
  contract, session format or release policy changed. G1–G34 and all frozen
  historical verdicts and metrics are preserved.

### Migration Notes

- None. No configuration migration, required setup change, session rewrite or
  ledger rewrite. Existing deployments continue with v1.03.06 behavior.

### Testing

- Independent exact-head review `APPROVED` for the closeout and derived-artifact
  repair; protected CI clean at the exact head with `release-readiness` skipped.
- Focused integrity register suites passed: artifact provenance (26 tests),
  wave-delivery register (10 tests) and adversarial injection (8 tests).
  `release-prep --verify-derived` OK and `preflight-derived --check` 7/7 under
  the isolated Racket 9.3 qualification environment.
- Local `./qt default` and the final full lint were not completed and are not
  claimed as passes; protected CI is authoritative for comprehensive claims.

### Operational / Release

- This is an evidence/qualification release only. Verdict remains `ABSTAIN`;
  W3 controlled comparisons are deferred and recovered evidence stays isolated.
  No provider campaign, capability promotion, default activation, tag or
  publication was performed by the implementation scope.

## v1.03.06 — 2026-12-17

Released 2026-12-17.

> **Practical Tool Intelligence & Context Economy** (milestone #923). Offline
> compound-command recognition, opt-in revision-aware working-set continuity,
> a capability-resolution observability probe, and one recognition-only
> executor-prompt guidance line. **Not activated**: any `v1.activation.*`
> default (all remain `#f`), any production working-set retention change, any
> new native tool, any forced tool selection or command rewriting, any
> capability promotion, live evaluation campaign, or release-policy change.

### User-Visible Changes

- **Compound-command recognition is not execution authority.** A new offline
  classifier (`benchmarks/eval/compound-commands.rkt`) splits shell command
  strings quote-aware, abstains fail-closed on unbalanced quotes, command
  substitution, control blocks, privileged/indirect wrappers and background or
  find `-exec` forms, and emits only bounded family/shape/coverage enums and
  counts — never raw command text or paths. Canonical aggregate over the
  hash-pinned corpus: 717 bash commands → 34 abstained → 683 analyzed → 530
  cd-leading compounds across 25 sessions, byte-identical on re-run. Top-level
  counts match the research analyzer; per-command composition differs
  (multi-line continuations) and the Racket classifier is declared canonical.
  It makes **no** permission, semantic-equivalence or rewriting decision,
  executes no historical command, and does not bypass any sandbox boundary.
- **Dormant revision-aware continuity is not active retention.** Opt-in
  `file-revision` (FNV-1a over file bytes) and revision-aware
  snapshot/restore kwargs were added to
  `runtime/task-memory/working-set-continuity.rkt`; every new kwarg defaults
  to `#f` and there is no production caller. A deterministic economy harness
  records the 8,000-token / 16-entry ceiling, a 2,500-token 5-file working
  set and a 25,000-token estimated 50-file re-derivation (evidence class
  `deterministic-fixture`). Production working-set retention is unchanged;
  changing it still requires the standing controlled-real-model evidence bar.
  No realized model-token savings are claimed from this fixture.
- **Capability resolution is not demonstrated effectiveness.** A bounded probe
  (`benchmarks/eval/activation-probe.rkt`) resolves C1–C9 through the real
  `v103-session-flag` and records six distinct capability states (configured /
  resolved / reached / exercised / observable / benefit), including hash and
  `session-config`-struct explicit-key resolution and C6 installer abstention
  (`reached=#f`, `observable=none-reachable`). The historical A3 reachability
  defect is reconstructed offline without re-interpreting any verdict or
  frozen metric. This is observability over resolution, **not** evidence that
  a capability produced user benefit.
- **Native-tool guidance overhead is measured; the benefit is not.** Exactly
  one recognition-only line was added to `planning-implement-prompt` via
  prompt pins (335 characters / 48 words ≈ 84 estimated tokens). It states
  that an equivalent native read/grep call is merely *recognized*, that
  per-instance flag/pipe judgment and tool choice stay with the model, and
  that productive compound edit/test/verify sequences are unaffected. No new
  native tool was introduced; new tools are explicitly **ABSTAIN**ed. The
  token delta is bounded and recorded; any productivity or token benefit is
  **unmeasured** and no `controlled-real-model` claim is made.

### Internal / Maintenance

- W1–W4 were batched into PR #10311 and merged as `7b3ca485`; the reviewed
  head `ec7c85d8a` tree is byte-identical to the merged tree. The first head
  `354ded641` failed review and protected CI on stale derived artifacts;
  canonical regeneration fixed it before review approval.
- Derived surfaces regenerated canonically: README metrics, parameter
  inventory, tier ownership, subsystem manifest and prompt pins;
  `scripts/preflight-derived.rkt --check` is 7/7. Genuine wave-integrity
  provenance is committed under `artifacts/wave-delivery-integrity/v1.03.06-w{0,5,6}/`
  with the W6 injection rehearsal verdict **PERMANENT** (F1–F13 all refused).
- Evidence classes stay disjoint: `historical-measured` / `deterministic-fixture`
  / `observational` / `replay-fixture` / `controlled-real-model` (missing,
  never a pass). Held-out replay was **deferred** (still read-only and
  post-freeze) and remains unavailable; no live provider campaign was run.

### Breaking / Behavior Changes

- No breaking production behavior change. The only model-visible delta is the
  single recognition-only guidance line in `planning-implement-prompt`; it does
  not force tool selection, rewrite commands, or suppress productive compound
  edit/test/verify sequences.
- The new `#:include-revisions?`, `#:revision-aware?` and `#:workspace-root`
  kwargs on the working-set snapshot/restore path are optional and default to
  `#f`; existing callers are unaffected. No activation default changed: every
  `v1.activation.*` flag remains `#f`.
- Five v1.03.06 test files no longer hard-code the current release version
  (version-expectation lint). The W4 prompt pin is version-agnostic while still pinning the
  full prompt line; the production prompt string in
  `extensions/gsd/prompts.rkt` is unchanged.

### Migration Notes

No settings, schema or session migration is required. Revision-aware
invalidation is opt-in and has no production caller; enabling it later still
requires the standing controlled-real-model evidence bar before any change to
production working-set retention. Held-out replay remains deferred (read-only
and post-freeze) and unavailable; `replay-fixture` and `deterministic-fixture`
evidence classes stay disjoint.

### Testing

Red-first tests were written before each implementation: W1 compound-command
classifier 15/15, W2 revision-aware invalidation 8/8 and economy harness 2/2,
W3 activation probe 6/6. Prompt-pin owners are green (retry characterization,
ergonomics prompt 9/9, planning, prompts). Working-set regression owners
(continuity 14, working set 13, budget 11, factory 19, checkpoint replay 10,
iteration working set 9) are green. Local qualification at the implementation
head: `preflight-derived.rkt --check` 7/7, `lint-all.rkt` 23 passed / 0 failed
with three non-blocking warnings, `check-version-expectations.rkt` PASSED, and
`./qt quick --changed HEAD` green. Reviewed head `ec7c85d8a` passed protected
CI 18/18; post-merge main run 50031449802 succeeded.

### Operational / Release

Evidence classes remain disjoint: `historical-measured`,
`deterministic-fixture`, `observational`, `replay-fixture`, and
`controlled-real-model` (missing, never a pass). No realized productivity or
token savings are claimed from replay or synthetic fixtures. No live provider
campaign, capability promotion, new production feature, default promotion or
release-policy change was performed. G1–G34, the #9911 REJECT disposition and
#10270 restrictions are preserved. Publication requires the separately
authorized Phase 6 workflow: exact-commit qualification, protected CI,
annotated tag, protected release run with deployment approval and draft-identity
safeguard, artifact verification, and milestone #923 closure.

## v1.03.05 — 2026-12-16

Released 2026-12-16.

> **Evidence-Gated Effectiveness: Replay Evaluation, Context Continuity &
> Consolidation** (milestone #922). Offline replay-fixture infrastructure for
> historical decision sequences, the C3 compaction seam completed across the
> durable `/compact` path, verified dead code removed, and the opt-in
> activation seams made reachable from real session configs. **Not activated**:
> any `v1.activation.*` default (all remain `#f`), any suppression/retry/
> advisory or threshold change from repeated-operation detection, any live
> evaluation campaign, and any publication (separate authorization).

### User-Visible Changes

- Replay evidence infrastructure (`benchmarks/eval/replay-fixture.rkt`,
  `replay-run.rkt`, `scripts/extract-replay-fixtures.rkt`): bounded, redacted,
  deterministic replay-fixture envelopes of historical decision sequences,
  scored through the existing mission/evaluation harnesses with stubbed tool
  effects. Held-out sessions stay excluded by default; raw session data never
  leaves the extractor (fail-closed clean scan); the `replay-fixture` evidence
  class stays disjoint from `deterministic-fixture` aggregates. No historical
  command is ever executed.
- The opt-in activation seams (C1–C6) are now reachable from real sessions:
  `v103-session-flag` resolves explicit session-config keys and the settings
  path through the dict generic, so `session-config` structs (gen:dict) work
  exactly like hash fixtures. Hash inputs behave byte-identically to before;
  all defaults remain `#f`.
- Durable `/compact` honors the compaction-entity-preservation seam: the
  existing C3 flag now threads through `compact-and-persist!` so durable
  summaries preserve dropped owned-path/definition entities when opted in.
  Flag off (the default): call form and byte behavior unchanged.

### Internal / Maintenance

- Verified dead code removed with recorded abstentions: the
  `runtime/iteration/decision.rkt` compat shim (reintroduction guarded by
  test-arch-boundaries), `runtime/adaptive-retry.rkt` (folded into
  `runtime/provider-retry.rkt`, byte-identical), the dormant
  `compaction/{branch-summarizer,incremental-summarizer,ctx-compact}.rkt`
  LLM-summary paths, test-only `runtime/context-assembly/provenance.rkt`, and
  the R-9-deprecated legacy `build-assembled-context` keyword API (callers
  use `build-assembled-context/v2`). Retained by recorded abstention:
  `session-index/bookmarks.rkt` (persisted schema), `task-memory/gsd-adapter.rkt`,
  `task-memory/working-set-continuity.rkt`, `memory/project-migration.rkt`.
- The C7 wiring record is corrected in `runtime/iteration/retry-policy.rkt`:
  the mid-turn subset (mid-turn token estimation, mid-turn compaction,
  exploration-loop detection) IS production-wired; only the overflow-recovery
  and budget-check entry points remain test-only.
- Derived surfaces regenerated canonically (parameter inventory without the
  removed modules' parameters, dependency-policy decision entry pointing at
  `util/iteration/decision.rkt`, subsystem manifest, metrics, tier ownership).

### Breaking / Behavior Changes

- A draft-release body edit through the release tooling now GET-verifies the
  release identity (tag_name, target_commitish, draft, name) after the PATCH
  and fails closed on any drift — the v1.03.04 draft-PATCH tag-binding reset
  can no longer recur silently (workspace release tooling; the repository
  itself has no release-PATCH code path).
- Non-test source files must not require the `util/message/protocol-types.rkt`
  facade; the source-migration test polices this and the new replay scorer
  uses the canonical `util/message/message.rkt` +
  `util/content/content-parts.rkt` modules.

### Migration Notes

No settings migration is required. Every `v1.activation.*` default remains
`#f`; the seams now also resolve from `session-config` structs (gen:dict),
which is strictly additive — hash-based fixtures and explicit keys behave
exactly as before. The replay-fixture evidence class is new and disjoint:
replay-derived results are never merged into `deterministic-fixture`
aggregates.

### Testing

Red-first: `tests/test-compaction-durable-entities.rkt` 4/4 (confirmed RED
pre-fix). New: `tests/test-replay-fixture.rkt` 7/7 (fail-closed redaction
negative control, schema, held-out rule pin, byte-identical determinism,
family counts, production-compaction retention). Focused owners green:
arch-boundaries 15, session-index 45, compactor 38, adaptive/auto-retry,
iteration wiring/retry-policy, 8 ported selection suites, golden flows,
mid-turn compaction, SDK, compaction families, activation-surface.
`./qt quick --changed 093813c3dd..HEAD` 24 files / 243 tests green;
protected CI 18/18 on the implementation PR after the CI-caught facade fix.
`scripts/preflight-derived.rkt --check` 7/7; `lint-all` 24 passed / 0 failed;
`release-prep --verify-derived` OK; version-expectations 0 hard-coded
version literals in tests; wave-integrity injection rehearsal PERMANENT,
13/13 refused.

### Operational / Release

The evidence bottleneck for agent-effectiveness decisions remains session
availability: zero post-release sessions exist locally (store maximum
2026-12-04; remote evidence host unreachable), so all four standing economy
candidates re-recorded INSUFFICIENT-DATA verdicts with the corrected
measurement methods (stale baselines rejected as decision inputs). The W1
replay infrastructure now allows immediate re-decision when sessions exist.
The v103-session-flag dict resolution fix makes the opt-in seams reachable
from real sessions for the first time — still all off by default. Draft
PATCHes through the release tooling fail closed on identity drift (#10301,
offline fixtures 7/7). Publication requires separate explicit owner
authorization.

## v1.03.04 — 2026-12-15

Released 2026-12-15.

> **Reliable Qualification & Development Cycle Efficiency** (milestone #921).
> Qualification and reliability: the local qualification wrapper completes
> end-to-end (dependency-store layout assertion, invoking-user execution,
> deterministic UTF-8 gate locale), the last undiagnosed full-regression
> flake (delivery-recovery's git-maintenance lock race) is fixed from
> captured CI evidence, and stale prompt-text pins now fail the local
> preflight before review/CI. **Not activated**: any suppression, retry,
> advisory or threshold change from repeated-operation detection, any
> default promotion, and any live evaluation campaign.

### User-Visible Changes

- `scripts/ci/qualify-local.sh` now completes end-to-end: the locked
  dependency store is staged under the version segment of the isolated
  `PLTADDONDIR` with a fail-closed layout assertion (no silent network
  degradation), gates run as the invoking user recorded before `sudo`
  (root execution is refused), and the gate context pins
  `LANG`/`LC_ALL=C.UTF-8` so path rendering matches CI. One wrapper
  invocation qualifies all four mandatory suites with recorded evidence.
- `tests/test-gsd-delivery-recovery.rkt` no longer races git's background
  maintenance: the fixture snapshot excludes `.git`-internal transient
  `*.lock` files from both compared trees. Every journal, record and
  handoff byte is still compared; no assertion was weakened and no retry
  was added. This removes the last undiagnosed member of the rotating
  one-file-per-shard `full-regression` reds.
- `racket scripts/preflight-derived.rkt --check` now also runs the three
  prompt-owning test suites (`prompt-pins` check) and selects them when
  `extensions/gsd/prompts.rkt` or the owners change, so a stale verbatim
  prompt pin fails the local preflight instead of protected CI. The
  characterization suite now declares `module+ test`, so local
  `raco test` executes the same 13 tests the release lane runs.

### Breaking / Behavior Changes

- A locked dependency store without the staged version layout now fails the
  qualification wrapper closed instead of silently degrading to a network
  install. Operators staging a store with the previous wrapper version must
  re-point `Q_QUALIFY_LOCKED_STORE` at either an add-on root (containing
  `9.3/`) or the version directory itself — both are accepted; the staged
  result is asserted before any install.
- The qualification wrapper refuses root gate execution outright. Launch the
  wrapper as the invoking user; the invoking uid/gid are recorded before
  `sudo` and forwarded through the namespace boundary.

### Migration Notes

No settings migration is required. The wrapper's external knobs are
unchanged; `Q_QUALIFY_LOCKED_STORE` accepts both documented store layouts
and the layout is asserted at staging. CI-defined environments are
unaffected: the gate context now pins `LANG`/`LC_ALL=C.UTF-8` explicitly
instead of inheriting an undefined locale.

### Testing

Focused owners: qualification wrapper canaries 16/16 (three new: UTF-8
locale pin, root-execution refusal, store-layout fail-closed across
root/flat/empty/missing stores); delivery-recovery 18/18 with a new
deterministic control for the snapshot exclusion; preflight-derived 10/10
with prompt-pin selection coverage; retry-characterization now declares
`module+ test`, so local `raco test` executes the same 13 tests the
release lane runs. `./qt quick --changed` 24 files / 243 tests green;
protected CI 19/19 on the implementation PR.

### Operational / Release

The full-regression workflow's rotating one-file-per-shard reds are fully
diagnosed and fixed at their roots: the two deterministic members were the
budget-admission fail-open (v1.03.03); the remaining delivery-recovery
ENVIRONMENT_MISSING was the fixture snapshot racing git background
maintenance's transient lock file (fixed here from the captured CI record;
no assertion weakened, no retry added). Stale prompt-text pins now fail
the local preflight instead of protected CI. The W4 economy measurement
recorded insufficient-data abstentions on all four candidates. No measured
productivity improvement or saved development time is claimed. The
persistent Racket worker (#9911) stays REJECTED; the quick-maintenance
release contract stays a proposal. Phase 6 publication NOT RUN — separate
owner authorization required.

## v1.03.03 — 2026-12-15

Released 2026-12-15.

> **Reliable Execution & Productive Agent Workflows** (milestone #920).
> Activated for development reliability: a completed local qualification
> wrapper, a corrected durable budget-pause admission gate, and prompt/steering
> accuracy corrections grounded in recorded session evidence. **Not activated**:
> any new model-facing advisory mechanism, any suppression or retry driven by
> repeated-operation detection, and any live evaluation campaign.

### User-Visible Changes

- The local qualification wrapper (`scripts/ci/qualify-local.sh`) now runs its
  gate context in a clean environment: the inner namespace pass's namespace
  markers no longer leak into gate processes, so both namespace canaries pass
  inside namespace lanes. The workflows gate uses the unsharded suite spelling
  (`full --suite workflows`), so all four mandatory release suites produce
  complete recorded gate evidence; the evidence contract is unchanged —
  evidence comes only from complete single-shard runs.
- The durable campaign budget-pause admission gate no longer silently clears
  an operator pause when ceilings are unset. Clearance is provable only when
  the pause kind's ceiling is configured and recorded usage does not cross
  it; with an unset ceiling the pause stays durable and the campaign's own
  refusal paths answer with their typed reasons. A raised ceiling still
  resumes the campaign exactly as documented.
- The executor prompt no longer promises a tool that the author-phase policy
  denies (`planning-read`); rule 3 now states that both planning tools stay
  denied in author phases and that the coordinator owns STATE and VALIDATION.

### Breaking / Behavior Changes

- A paused campaign with unset ceilings no longer resumes automatically. This
  closes a fail-open where the admission gate erased the pause and dispatched
  model turns with no ceiling at all. Campaigns paused by a crossed ceiling,
  and campaigns resumed after a genuine ceiling raise, behave exactly as
  documented.

### Migration Notes

No settings migration is required. Operators resuming a paused campaign with
unset ceilings should configure the campaign ceilings (gsd.campaign.max-cost /
gsd.campaign.max-tokens) or clear the pause deliberately.

### Testing

The two full-regression refusal-contract owners that deterministically failed
across five commit heads pass again with their original assertions intact.
The qualification wrapper canaries cover the namespace-variable leak and the
workflows evidence spelling. The exploration-loop shadow event carries a
redacted argument-aware classification; the steering message now describes
its actual escalation (a forced context distillation).

### Operational / Release

The full-regression workflow's recurring failures were resolved at their root:
the two deterministic failures were the budget-admission fail-open; the one
non-deterministic failure (delivery-recovery environment missing) passes
standalone and in the unsharded local lanes and stays recorded as an
unresolved environmental disposition. No measured productivity improvement or
saved development time is claimed. The persistent Racket worker (#9911) stays
REJECTED; the quick-maintenance release contract stays a proposal.

## v1.03.02 — 2026-12-14

Released 2026-12-14.

> **Practical Autonomous Development & Workflow Efficiency** (milestone #919).
> Activated for local development and release preparation: a reproducible
> qualification wrapper, a canonical derived-artifact preparation entry point,
> documented process conventions, and argument-aware repeated-operation
> detection wired in a **shadow-only** advisory path. **Not activated**: any
> detection-driven suppression, retry or threshold behavior, the
> quick-maintenance release contract (proposal only), and any live provider
> work.

### User-Visible Changes

- `scripts/ci/qualify-local.sh` reproduces the local release-qualification
  environment: read-only `preflight` verifies the chosen Racket identity,
  records the host identity, checks the exact detached clean worktree and
  refuses shard parameterization; namespace-gated `qualify` builds an
  isolated Racket 9.3 environment in a private mount namespace, verifies the
  locked dependency digest before and after setup, purges stale workspace
  bytecode and runs the four unsharded canonical gate suites. It fails closed
  when the namespace is unavailable and never falls back to the host runtime.
- `scripts/preflight-derived.rkt` is the single preparation entry point for
  version-derived artifacts: read-only `--check` (six canonical verifiers,
  also used by hosted CI), input-driven surface selection via `--check
  --base`, and `--regenerate` using only the canonical generators. Hosted CI
  never rewrites derived artifacts.
- Development-process conventions are documented: workflow watch verdicts are
  advisory until reconciled with live REST state, local gates are front-loaded
  before review, and a labelled workflow index distinguishes current lanes
  from historical records. No workflow was deleted or changed.

### Breaking / Behavior Changes

- None. Existing feature defaults, tool behavior and release gates are
  unchanged. The repeated-operation detector is reachable only in a shadow
  advisory path: emitted events carry tool names and argument digests only,
  raw arguments, paths and results are redacted, and nothing is suppressed,
  retried or blocked by the detector.

### Migration Notes

No settings migration is required. Operators running local release gates can
adopt `scripts/ci/qualify-local.sh` and `scripts/preflight-derived.rkt` at
their convenience; the previous manual procedures remain valid.

### Testing

Deterministic tests cover the qualification wrapper's identity, isolation,
refusal and provenance records, the derived-surface preparation checks and
idempotent regeneration, and the argument-aware counter branch (different
arguments, equivalent repeats, intervening workspace changes, failed repeats,
legitimate retries and event redaction).

### Operational / Release

W4 adoption remains deferred: the shadow signal is a diagnostic, not a proven
gain, and no prospective shadow data has been collected. Conditional
candidates were deliberately not implemented: the persistent Racket worker
(#9911) stays REJECTED on the retained CL3 evidence, native-tool gaps remain
admission/guidance candidates, and the quick-maintenance ("il") release
contract is documented as a proposal requiring explicit owner approval in its
own reviewed PR. No measured productivity improvement or saved development
time is claimed for this release; historical process evidence motivates the
reliability targets only.

## v1.03.01 — 2026-12-13

Released 2026-12-13.

> **Measurement Integrity & Evaluation Reliability** (milestone #918).
> Activated for offline evaluation: independent behavioral checks, bounded
> accounting and a deterministic restart workload. **Not activated**: live
> campaigns, new scheduler policies or any feature default.

### User-Visible Changes

- Coding evaluations check behavior rather than matching one implementation.
  The runner tests fresh snapshots independently, including parser behavior
  after restart and integration with a numbered renderer. Alternative valid
  solutions can pass; stale results and placeholders cannot stand in for tests.
- Evaluation records distinguish requests, retries, tool operations, changed
  products and verified milestones. A tool start is not progress, and a
  repeated operation alone is not proof of waste.
- The bounded C1 fixture closes and reopens the same SDK session in separate
  baseline and treatment workspaces. Both retain ordinary history. Only the
  treatment delivers the task-ledger checkpoint. This tests delivery, not
  whether a real model uses it.

### Breaking / Behavior Changes

- The historical campaign entry point remains closed. Strict offline streams
  preserve requested and native provider identity separately. Missing or
  conflicting evidence stops the attempt instead of assuming a match.
- The loopback workload reserves capacity durably before a direct HTTP send.
  Uncertain usage keeps the reservation outstanding. Physical attempts are
  not subscription credits, and reference prices are not account charges.

### Migration Notes

No settings migration is required. Existing feature defaults are unchanged.
Keep previous results separate from the corrected evaluations; do not rescore
historical runs or reuse their authorizations.

### Testing

Deterministic tests exercise the production streaming adapter with a local
peer, interruption and replay refusal, restricted product writes, protected
file denials and independent sandbox checks. See the [offline qualification
report](https://github.com/coinerd/q/blob/v1.03.01/docs/reports/offline-qualification-v1.03.01.md).

### Operational / Release

W3 **NOT RUN**: zero live campaign calls and zero campaign expenditure.
Z.ai authorization for q and account-specific quota and billing bounds remain
unverified. There is no new real-model effectiveness or efficiency evidence.
Live enforcement and broader worker and workload qualification are deferred
to #10270. The earlier $6.82329 conservative exposure and $1.82329 potential
excess remain unresolved, not confirmed overbilling. G1–G34 and prior
evidence dispositions are unchanged.

## v1.03.00 — 2026-12-13

Released 2026-12-13.

> v1.03.00: tracked as release milestone #917. **Activated** in this release:
> the documented `v1.activation.*` configuration surface, the C1–C4 production
> call sites behind off-by-default flags, the opt-in C6 contribution-acceptance
> seam, and the identity-pinned controlled-evaluation harness. These are
> integration and observability surfaces; no capability default is turned on.
> **Not activated**: the integrated A3 experimental configuration as a
> production default; any `v1.activation.*` key set to `#t` in production; C7
> retry recovery (still unwired); expansion of the narrow v1.02.10
> `git-inspect` author-phase admission; any change to G1–G30 (G4 remains NOT
> MET and G30 remains PASS with its controlled-evidence gap); and any
> retroactive change to frozen G31–G34 thresholds or W3/W4 dispositions.

### User-Visible Changes

- Activation evidence and configuration (W0/W2, #10253/#10255): the C1–C9
  capability/evidence register records production call sites, evidence classes
  and defaults. Five documented `v1.activation.*` settings keys are added with
  `#f` defaults; explicit session-config values take precedence. C1–C4 gates
  are wired to their existing call sites, the C6 contribution acceptor is an
  opt-in seam, and C7 is deliberately left unwired pending live retry-path
  integration evidence.
- Controlled-evaluation readiness (W1, #10254): a real-provider producer and a
  provider-factory seam reuse the existing mission/eval infrastructure. The
  default path remains byte-identical to the scripted benchmark; controlled
  runs require explicit authorization, exact provider/model identity, frozen
  cumulative ceilings, redaction and class-separated envelopes.
- Bounded controlled campaign (W3, #10256): a frozen authorization preceded
  any provider call. Six runs were retained (two smoke, four pilot) under the
  configured identity `openai-compatible` / `glm-5.3-flash` /
  `default-no-override`, with zero infra-failures, zero authorization
  refusals and no ceiling breach. The frozen effectiveness bar was not met:
  A3 tokens per completed task were 94,547 versus A1 43,948 (2.15×, threshold
  ≤ 1.25×) with one paired round (threshold ≥ 2). The proposal verdict is
  `not-supported`.
- Final qualification (W4, #10257): the owner accepted `not-supported` and
  directed no promotion of A3. Production defaults remain unchanged, C1–C4
  remain individually configurable, C6 stays an opt-in seam, C7 stays unwired,
  C8 retains only the narrow v1.02.10 admission, and C5/C9 are unchanged. The
  eight unused authorized W3 runs remain unused; no new campaign was run.
- Process efficiency (W5, #10258): `metadata-classification` is mandatory in
  both `scripts/lint-all.rkt` and pre-commit fast checks, and
  `scripts/preflight-derived.rkt --check` verifies derived artifacts read-only
  while canonical regeneration remains a separate operation.

### Features

- No new end-user capability, tool, schema or execution authority is added by
  this release. The added surface is configuration, evaluation infrastructure
  and derived-artifact verification, all behind `#f` defaults or opt-in seams.

### Bug Fixes

- Controlled real-model completion is decided by independent file checks, so a
  scripted final-text/status mismatch cannot be reported as a capability
  failure when checks pass; conversely, missing evidence stays `missing`.
- The real-provider producer separates the credential alias from the runtime
  provider identity, and JSON envelopes normalize symbols/paths so retained
  records serialize without leaking credential-shaped values.
- Result independence of the default provider-factory path is pinned by a
  characterization test; derived artifacts are regenerated only by canonical
  generators and verified idempotently.

### Breaking / Behavior Changes

- None. Existing tool contracts, schemas, capabilities, classification and
  sandbox restrictions are unchanged; feature-off behavior remains
  byte-identical. Previously configured sessions keep their settings and no
  migration of session JSONL is required.

### Migration Notes

- No user action is required. Version surfaces are synchronized to
  v1.03.00 by the canonical version and derived-surface scripts. To exercise
  any new capability, an operator must explicitly set the relevant
  `v1.activation.*` key; no promotion occurs by installing this release.

### Testing

- Focused deterministic qualification: 20 real-provider tests, 8 controlled
  campaign tests, 9 activation-surface tests, 7 derived-preflight tests, plus
  parameter-inventory and subsystem-map suites; all green at the merged code
  baseline (`6738dac31`).
- Protected CI was 18/18 complete with 0 failed and mergeable `clean` for PR
  #10259 (implementation, merged as `734ce092`) and PR #10260 (campaign,
  merged as `6738dac31`); each exact head was independently reviewed APPROVED.
- Release candidate gates: `scripts/preflight-derived.rkt --check` 3/3 PASS,
  `scripts/metrics.rkt --lint README.md` 5/5,
  `scripts/release-prep.rkt --verify-derived` OK,
  `scripts/check-lint-alignment.rkt` PASS, and canonical wave/provenance
  register verification. Comprehensive regression remains owned by protected
  CI, not by targeted local runs.

### Operational / Release

- Evidence classes are disjoint: `historical-measured`,
  `deterministic-fixture`, `observational` and `controlled real-model`.
  Absence is `missing`, never `pass`. Historical/A0 runs were not reconstructed
  or rerun.
- The controlled pilot's 2.15× figure uses one verified completion per arm;
  the all-run pilot expenditure ratio (A3 136,542 vs A1 103,307 tokens,
  ≈1.32×) is a distinct metric and includes failed `feature` runs. The 2.15×
  is traced to more provider calls, tools, verification attempts and abandoned
  work in one A3 run, not to a proven context-size penalty or any individual
  flag. Full prompts and per-turn context deltas were not retained, so
  repeated-context growth is insufficient evidence; no delegation event was
  retained, so no C6 overhead or benefit can be attributed.
- G31–G34 are recorded without threshold changes: G31 satisfied as a
  disposition (owner decision on record, no activation); G32 satisfied by
  six identity-pinned class-separated records; G33 satisfied by no W4 source
  change and the default provider-factory characterization; G34 satisfied by
  read-only derived verification.
- No default activation, protected release policy change, workflow change,
  tag or release asset was created before the release candidate. V1.02.10
  remains the previous release; v1.03.00 publication is performed only from
  the exact qualified tree after all final gates pass.

## v1.02.10 — 2026-12-12

Released 2026-12-12.

> v1.02.10: tracked as release milestone #916. **Activated** in this release:
> the existing read-only `git-inspect` tool is admitted in GSD author-phase
> tool allowlists and named in the corresponding denial diagnostic. This is a
> correction to an existing policy surface: no new tool, new execution
> authority, new routing authority, new tool schema or new capability is
> added, and zero additional provider-context tool schemas/tokens are
> introduced. The sandbox, capability restrictions, path authorization,
> bounded output/timeout and refusal decisions remain exactly as released.
> **Not activated**: any forced native-tool selection, refused-command
> transformation or auto-execution; managed-job execution or other speculative
> capability; any change to G1–G30; G31+ candidate gates (prospective and
> unfrozen); post-release observational adoption data (unavailable locally);
> and a controlled real-model effectiveness comparison (no authorized run or
> budget — recorded as `missing`, never a pass).

### User-Visible Changes

- Independent held-out analysis (W0, #10246): the v1.02.09 analyzer was reused
  unchanged on a recomputed held-out corpus of 194 sessions / 393 files
  (716 decoded entries, 0 corrupt lines, 0 extra or missing session IDs) before
  any production recommender was touched. The corpus provides
  `historical-measured` evidence only: 26 author-hook policy refusals, 0
  sandbox refusals, 0 repeated attempts and 0 successful native alternatives.
  Recommendation accuracy, adoption rate and continuation after refusal were
  not measurable from these logs; no historical command was executed and no
  sensitive log content is published.
- Author-phase diagnostic and allowlist correction (W1, #10247): `git-inspect`
  is now permitted in author phases (read-only subcommands only) and listed in
  the `permitted tools` denial message. A RED→GREEN focused test records the
  change. Tool contracts, schemas, capabilities, classification, derived lists
  and the worker sandbox are byte-identical to the baseline.
- Ranking and evaluation disposition (W2/W3, #10248/#10249): remaining blocked
  operations were ranked but no speculative capability was added; the
  deterministic native-tools fixtures and negative controls were retained.
  Real-model effectiveness and post-release observational evidence remain
  `missing`/`unavailable`, never passes.
- Qualification (W4, #10250): prospective criteria were fixed before
  qualification; G1–G30 dispositions are preserved (G4 NOT MET, G26–G29 PASS,
  G30 PASS with the controlled run `missing`); G31+ remain prospective and
  unfrozen. At the qualified implementation head, focused tests and the
  full local suite (200/200 files) were green; worker-security was 51/51 and
  metadata lint clean. At the release candidate, release-prep derived-surface
  verification, release-smoke (17/17 files, 196/196 tests) and the register,
  provenance and release-notes gates were green. The single batched PR #10251
  had protected CI 18/18 (0 failed, mergeable clean) and was squash-merged as
  `24ed8514` with the reviewed tree identity preserved.

### Features

- No new tool, capability or execution authority is introduced. The only
  behavioral change is the correction below to an existing policy surface.

### Bug Fixes

- GSD author phases previously omitted `git-inspect` from the permitted-tool
  set and from the `permitted tools` denial diagnostic even though the tool is
  read-only and auto-approved. Both are corrected with a RED→GREEN focused
  test; no command transformation or auto-execution was added.

### Breaking / Behavior Changes

- None. Existing tool contracts, schemas, capabilities, classification,
  derived lists and sandbox/worker restrictions are unchanged. Previously
  refused commands remain refused; `rm` and process-kill denials still emit
  no native-alternative recommendation. Existing author phases now accept an
  explicitly authorized read-only `git-inspect` call.

### Migration Notes

- No user action is required. Version surfaces move from 1.02.09 to 1.02.10;
  derived artifacts are regenerated and verified by `release-prep`. Existing
  sessions, settings and extension contracts remain compatible.

### Testing

- RED→GREEN author-guard regression; focused/impact set green; 51/51
  worker-security tests; frozen security/fast overlap unchanged; registry,
  native-guidance and git-inspect tests green.
- Qualified head: full local suite 200/200 files, `raco make`, metadata lint,
  `release-prep --verify-derived` and metrics lint green; protected PR CI
  18/18; post-merge main CI 18/18 (run 48968203434).
- Release candidate: release-smoke 17/17 files / 196/196 tests;
  `test-wave-delivery-integrity-register`, `test-artifact-provenance`,
  `test-release-prep`, `test-check-version-expectations`,
  `test-release-entry-current`, `test-cl5-b1-admitted-shadow` and
  `test-release-dry-run` green; canonical provenance lint and release-prep
  verify green. Comprehensive regression is owned by protected CI.

### Operational / Release

- Release provenance reuses the frozen F1–F13 campaign register by the
  contract's byte-identical copy-forward disposition; version-specific
  provenance records only the genuine v1.02.10 characterization,
  implementation, review, qualification and merge evidence. The W5 matrix and
  W6 injection rehearsal are regenerated with the committed generators on the
  qualified tree (verdict PERMANENT, 13/13 injections refused).
- Evidence-class discipline is preserved: held-out findings are
  `historical-measured`, deterministic fixtures remain fixtures, and
  controlled real-model effectiveness and post-release observational data are
  `missing`/`unavailable`, never passes. G1–G30 dispositions are preserved;
  G31+ remain prospective and unfrozen.

## v1.02.09 — 2026-12-12

Released 2026-12-12.

> v1.02.09: tracked as release milestone #915. **Activated** in this release:
> one new default-on read-only native tool (`git-inspect`), improved discovery
> for seven existing native tools, and advisory native-tool recommendations on
> Bash refusal diagnostics. All are available by default; no feature gate was
> added and v1.02.08's default-off gates remain default-off. **Not activated**:
> controlled real-model productivity evaluation (no authorized run; recorded as
> `missing`, never a pass), G31+ candidate gates (prospective and unfrozen),
> any new mutating capability, and any change to G1–G30. All new measurements
> are `deterministic-fixture`; real-model effectiveness remains unmeasured.

### User-Visible Changes

- A model can call `git-inspect` for read-only `status`, `log`, `diff`, `show`
  and `rev-parse` inspection and receive a bounded, structured result instead
  of assembling a shell command. It is the 36th built-in tool, capability
  `read-only` and classification `auto-approved`.
- Descriptions and prompt guidelines for `read`, `grep`, `find`, `ls`, `edit`,
  `write` and `delete-lines` now name their shell equivalents and structured
  alternatives, reducing wrong-tool selection; schemas and handlers are unchanged.
- When Bash refuses a command, the diagnostic may now append a text
  `Native alternative:` recommendation (write/edit for output capture, native
  read family, or `git-inspect` for read-only git). The denial itself and all
  authorization decisions are unchanged; a new explicit authorized tool call
  is always required.

### Features

- W2 (#10240): `tools/builtins/git-inspect.rkt` — fixed five-subcommand enum,
  per-subcommand flag allowlist, argument-vector subprocess with no shell,
  safe path authority, output bounded to 64 KiB (256 KiB max) and timeout 30 s
  (60 s max). No mutating git verb and no arbitrary flag is reachable.
- W3 (#10241): a pure recommendation helper appended after existing denials in
  both direct and worker planes through shared diagnostics. No command
  transformation, auto-execution or fallback to a less restricted plane.
- W1 (#10239): documentation/discovery-only registry improvements; no schema
  growth, no new authority.

### Bug Fixes

- Addresses the only evidence-qualified sandbox friction: 19 output-capture
  redirection refusals. Existing generic scratch guidance is now paired with
  explicit tool-specific advice; this is advisory only and does not change the
  sandbox decision. The other 95 refusals are intentional authority and remain
  blocked by design.

### Breaking / Behavior Changes

- None. Refusal predicates, capability classes, provider payloads, identity,
  correlation, cancellation and append-only session JSONL semantics are
  unchanged. Advisory text is additive and does not authorize an operation.

### Migration Notes

- No migration is required. Existing sessions, checkpoints and tool schemas
  remain valid. `git-inspect` is available by default and needs no opt-in.

### Testing

- W0: 1,204 session files discovered, 809 analyzed, 194 held out, 6 corrupt
  lines skipped; 114 refusals classified, of which only 19 are qualified
  legitimate friction. No historical command was executed.
- W4: deterministic-fixture harness with the real production recommender:
  19/19 = 1.000 advisory coverage, 0/8 negative-control classes newly
  permitted, 180 estimated schema tokens for one added tool. Controlled
  real-model run: `missing`.
- Focused/impact tests: 274 passed; new owners 49; worker security 51;
  metadata lint exit 0 / invalid=0; lint 23 passed / 2 non-blocking warnings.
  Protected PR CI and post-merge main CI each 18/18 green.

### Operational / Release

- Exact-head independent review APPROVED before merge at five heads; the three
  CI repair categories (invalid metadata tag, stale derived surfaces, frozen
  overlap-scope drift) were each fixed, re-reviewed and re-verified. Derived
  surfaces regenerated canonically and idempotently before tagging.
- G1–G30 preserved verbatim, including G4 NOT MET and G30's recorded missing
  controlled real-model run. G31+ remain prospective/unfrozen; no threshold
  was frozen retroactively and missing evidence is not a pass.

## v1.02.08 — 2026-12-11

Released 2026-12-11.

> v1.02.08: tracked as release milestone #914. **Activated** in this release:
> the durable per-session task ledger wired into the active-task checkpoint
> across restart/fork (W1), the single live context-selection authority with
> gated cache invalidation (W2), and gated compaction entity preservation plus
> task-aware memory-staleness filtering (W3). All three are **default-off**:
> feature-off provider payloads, summaries and checkpoint bytes are unchanged.
> **Not activated**: controlled real-model productivity evaluation (no
> authorized run; retained as missing evidence), G31+ candidate gates (still
> prospective and unfrozen), and any change to G1–G30 dispositions. All
> correctness evidence in this release is `deterministic-fixture`; real-model
> effectiveness is unmeasured. The evaluation schema's 20-key record set and
> the corrected W0 baseline are preserved; no historical audit is reopened.

### User-Visible Changes

- After a restart, an unfinished task can surface a bounded, typed checkpoint
  projected from durable ledger events, instead of relying only on
  conversational history. Forks copy the parent ledger verbatim.
- When enabled, one existing context-selection authority owns the checkpoint
  decision; assembly cache invalidation additionally considers task-state,
  conclusions and history length. No second selector and no new token budget.
- When enabled, compaction summaries retain owned paths/definitions already
  identified by the existing extractor, and stale, sensitive, expired or
  superseded memory items are excluded before context selection.
- Default-off behavior is byte-identical to v1.02.07 for provider payloads,
  ordering, summaries and checkpoints.

### Features

- W1 (#10218): append-only `<session-dir>/task-ledger.jsonl` over the frozen
  codec; typed outcomes captured at the tool-coordinator boundary.
- W2 (#10219): feature-gated live authority bridge and additive decision
  trace; authority-owned checkpoint message.
- W3 (#10220): feature-gated entity-preservation appendix and staleness
  filter; no new persistence format, event kind or injection policy.

### Bug Fixes

- Addresses the W0-demonstrated defect: repository-resident task facts were
  never surfaced into provider context (file channel lost in 1/3 and 1/4
  workload shapes across all 5 baseline rounds). W1–W3 provide the gated
  authoritative path; their effectiveness on real models is not measured.

### Breaking / Behavior Changes

- None when the new gates are off (the default). When enabled, provider
  context may include a bounded projected checkpoint and a preserved-entity
  appendix; provider message order, budgets, identity, correlation, evidence
  authority, cancellation and append-only JSONL semantics are unchanged.

### Migration Notes

- No migration is required. Existing sessions and checkpoints remain valid.
  The new gates (`task-ledger-enabled?`,
  `context-selection-authority-enabled?`,
  `compaction-entity-preservation-enabled?`, `memory-staleness-filter-enabled?`)
  are opt-in and default to off.

### Testing

- W0 corrected baseline: 5 rounds × 8 workloads, 0 red rounds, frozen 20-key
  schema. W1: failing-first RED then 5 × 9 all-green, 8 originals byte-identical.
- W2/W3: exact-head review APPROVED after disposition, protected CI 18/18 each;
  focused W3 set 203 tests passed, lint 23 passed / 2 warnings.
- W4: 9 continuity workloads × 5 rounds = 45 records with 0 red rounds; 6
  representative mission workloads × 3 rounds = 18 records all `ok`. All
  deterministic fixtures; no controlled real-model run was performed.
- Derived surfaces regenerate byte-identically; SHA256SUMS, subsystem
  manifest, README metrics and wave-integrity registers verified.

### Operational / Release

- Protected CI owns the merge verdict for every wave; exact-head independent
  review was APPROVED before each merge.
- G1–G30 are preserved verbatim, including G4 NOT MET and G30's recorded
  missing controlled real-model run. G31+ remain prospective/unfrozen; no
  numerical threshold was frozen retroactively and missing evidence is not a
  pass. Phase 6 publication is executed under explicit owner authorization
  on the qualified release commit only.
## v1.02.07 — 2026-12-10

Released 2026-12-10.

> v1.02.07: tracked as release milestone #913. **Activated** in this release: the
> minimal task-scoped delegation handoff (W1), supervisor routing to registered
> executor/verifier roles with registry role pins and auditable role-source/model
> terminal fields (W2), and the runtime contribution acceptance authority with
> correlation-bound append-only ledger events (W3). **Not activated**: controlled
> real-model productivity evaluation (no authorized run; recorded as missing
> evidence, never claimed), automatic decomposition, dynamic model routing and
> scheduling heuristics (conditional candidates without demonstrated necessity). Productive multi-agent
> collaboration on the existing supervisor, registry, spawn, blackboard,
> capability and session infrastructure. The collaboration evaluation schema
> and exact acceptance predicates (P1-P8) were frozen before baseline
> execution (SCHEMA-V1.02.07.md). W1 activates a minimal task-scoped
> delegation handoff (bounded correlation + objective block). W2 activates
> supervisor routing to registered executor/verifier roles, registry role
> pins in spawn planning (stable per session), auditable role-source/model
> terminal fields, and SDK-path default agent registration. W3 adds the
> runtime contribution acceptance authority (terminal classification,
> acceptance evaluation, conflict-resolution validity, fallback authority)
> with append-only correlation-bound ledger events. Deterministic evidence
> (scripted-deterministic) and controlled real-model evidence remain separate
> artifact families; no real-model productivity claim is made from fixtures.

### User-Visible Changes

- Delegated subagent work is now attributable: every child role prompt
  carries a bounded delegation handoff (correlation id + objective), and
  terminal outcomes record model and role binding source.
- A spawn request naming a registered role (executor, verifier, planner,
  tool-gateway) resolves that role's pinned system prompt for the whole
  worker session; role binding is auditable via subagent.terminal events.
- Embedded/SDK runtimes now register the default agent roles (previously
  CLI-only), making registry role pins resolvable outside the CLI.
- Delegated-work acceptance is decided by the runtime contribution authority:
  a child success claim alone is never accepted — independent verification,
  owned artifact presence, correlation match and no stale-guard rejection are
  required — and unavailable evidence (404/429/cancelled review) defaults to
  reject-unverified, never approval, never silent retry.
- Acceptance decisions are recorded as append-only task-ledger events with
  correlation ids and content digests using the canonical verification
  event kinds.

### Breaking / Behavior Changes

- Delegated subagent terminal events now carry model-digest and role-source;
  consumers reading subagent.terminal payloads see the new keys (raw model
  strings are never included, by design). Registry role pins change the
  resolved role prompt for spawn requests that name a registered role;
  requests using literal prompts or skills are unchanged.
- Embedded/SDK runtimes now register the default agent roles; CLI behavior is
  unchanged.

### Migration Notes

- No migration is required. Session stores, ledgers and checkpoints remain
  valid; spawn contracts are backward compatible (role strings that are not
  registered resolve as before). Acceptance ledger events use the existing
  canonical verification event kinds, so ledger replay is unchanged.

### Testing

- W0: collaboration baseline 5 rounds x 11 scenarios = 95 delegation records;
  55 accepted, 10 duplicates accounted, 40 discarded by cause, 0 human
  interventions, 95/95 typed terminal outcomes and clean retirements;
  collaboration-eval suite 24/24.
- W1+W2: delegation suite 10/10 (handoff bounds, registry pin stability,
  supervisor routing, capability guards); supervisor sub-role contract
  3 -> 4 with registry-integration coverage.
- W3: contribution suite 10/10 (terminal classification, acceptance
  conjunction, ledger round-trip integrity); task-memory projection
  regression green.
- Integrated W4 qualification: retained evidence classes re-qualified
  (coding 4/4 verified, validity 0 invalid successes, recovery 0 progress
  lost, provider failures 0 red), milestone-gate 75/75; wave-integrity
  permanence rehearsal verdict PERMANENT (13/13 refused) on this tree.

### Operational / Release

- Version surfaces, README status/metrics, tier-ownership matrix and
  wave-delivery-integrity registers are synchronized to v1.02.07.
  Controlled real-model productivity evaluation was not executed (recorded
  as missing evidence; no productivity claim is made from fixtures).
  Automatic decomposition, dynamic model routing and scheduling heuristics
  remain conditional candidates and were not activated. Release publication
  is a separately authorized phase and has not run.

### Evaluation

- New deterministic collaboration harness (benchmarks/eval/collaboration*.rkt):
  11 scenarios x N rounds with delegation records (ownership, correlation,
  terminal outcome, verification status, model identity, role pin, budget,
  supervisor overhead) and aggregates. Baseline: 5 rounds, 95 delegation
  records, 55 accepted, 10 duplicates accounted, 40 discarded by cause,
  0 human interventions, 95/95 typed terminal outcomes and clean retirements.
- Retained evidence classes re-qualified on the release candidate: coding
  (4 tasks verified), goal-validity (0 invalid successes), recovery (0
  progress lost), provider failures (deterministic terminal outcomes).

## v1.02.06 — 2026-12-10

Released 2026-12-10.

> v1.02.06: tracked as release milestone #912. Integrated qualification of the
> deterministic coding-agent evaluation substrate on the v1.02.05 baseline
> `b8ad4f313`. The W0 evaluation harnesses are activated for deterministic
> coding, goal-validity, recovery and provider-failure characterization. The
> W1 stale-evidence goal-success guard is activated after its paired red/green
> gates passed. W2 recovery and W3 provider-failure characterization adopted
> no production change because no red scenario was demonstrated, so those
> conditional production changes are not activated. G1–G20 dispositions,
> including G4 NOT MET, remain unchanged; G21–G25 are frozen from retained
> baselines only; all derived docs are synchronized to v1.02.06.

### User-Visible Changes

- Goal loops no longer report success from stale verification evidence. When
  the working tree moved since evidence capture and no deterministic check ran
  in the turn, an optimistic evaluator verdict is downgraded to not achieved
  with a stable re-verification reason, so the loop keeps working instead of
  terminating on outdated proof. Fresh check evidence captured in the same
  turn keeps the success valid; token and model accounting are unchanged
  (W1 paired evidence: stale-scenario invalid successes 5/5 pre-guard, 0/5
  post-guard).
- New deterministic evaluation harnesses under `benchmarks/eval/` (coding,
  goal validity, recovery, provider failures) run interleaved rounds with
  prospective, unfrozen gate metadata and no numeric timing thresholds, and
  retain raw JSON records. They are characterization and release-qualification
  tools and do not change agent behavior.

### Features

- `benchmarks/eval/run.rkt`: four coding workloads × interleaved rounds with
  verified-completion accounting and additive effectiveness metrics (W0,
  PR #10222).
- `benchmarks/eval/validity-run.rkt`: 12 goal-validity scenarios including
  stale-evidence, bare-claim and fresh-check controls (W1, PR #10223).
- `benchmarks/eval/recovery-run.rkt`: four interruption/resume/resource
  scenarios with progress-loss, duplicate-work and spawn accounting (W2,
  PR #10224).
- `benchmarks/eval/provider-failures-run.rkt`: five compound provider-failure
  scenarios with replay-after-cancel, identity and request-byte stability
  checks (W3, PR #10225).

### Implementation

- `runtime/goal/goal-runner.rkt`: the W1 stale-evidence success guard. A
  re-verify instruction plus no deterministic check in the turn downgrades an
  optimistic evaluator success with the stable `stale-success-downgrade-reason`
  string; evaluation ordering, the verifier default (`#f`) and evaluator
  capabilities are unchanged.
- `benchmarks/eval/`: the four deterministic harness modules and their
  scenario/record schemas; `benchmarks/mission/provider-failures.rkt` gained
  the compound-failure extension used for the legacy boundary regression.

### Bug Fixes

- None. The W1 guard closes a qualification gap (false success on stale
  evidence) demonstrated by the new validity harness; no regression in
  shipped behavior was fixed.

### Breaking / Behavior Changes

- None for ordinary operation. The guard fires only when stale verification
  evidence was injected and no deterministic check ran in the same turn; the
  verifier default stays `#f`. Characterization harnesses are
  test/benchmark-only and do not alter sessions, retries, cancellation or
  persistence.

### Migration Notes

- No migration is required. Sessions, checkpoints and goal records remain
  valid; the guard only affects in-turn success verdicts under the stated
  stale-evidence condition.

### Testing

- W0: 4 coding workloads × 5 rounds = 20/20 `ok`, all
  `verified-completion?=true`; prospective gate metadata with empty
  thresholds; focused harness suite 17 tests.
- W1: paired red/green — stale scenario 5/5 invalid successes pre-guard,
  0/5 post-guard with 5/5 `failed`; fresh-check companion 5/5 `achieved`;
  integrated rerun 60/60 terminated with the post-guard status map.
- W2: characterization only — 4 scenarios × 5 rounds = 20/20 green in the
  baseline, post-decision and integrated runs; no production change adopted.
- W3: characterization only — 5 scenarios × 5 rounds = 25/25 green in the
  baseline, post-decision and integrated runs; the legacy provider-failure
  boundary regression is structurally identical; no production change
  adopted.
- Integrated W4 qualification reruns all four harnesses at the release
  candidate head; the independent exact-head reviewer APPROVED the
  qualification head; protected CI remains the authoritative gate.
  `release-prep` regeneration is idempotent.

### Operational / Release

- Version surfaces, README status/metrics, workflow pins, quick-admission
  hashes, tier-ownership matrix and wave-integrity registers are synchronized
  to v1.02.06. W2 and W3 conditional production changes were deliberately
  not activated because no failure was demonstrated; release publication is a
  separately authorized phase and has not run.

## v1.02.05 — 2026-12-09

Released 2026-12-09.

> v1.02.05: tracked as release milestone #911. Long-mission critical-path and
> resume-resilience campaign on the v1.02.04 baseline `b452255cf`. The W0
> profiling harness is activated for deterministic scaling and provider-failure
> characterization. W1 bounded incremental tail extraction is activated after
> its frozen paired gates passed. Checkpoint/resume restoration and provider
> resilience production changes are **not activated**: no demonstrated failure
> exists in either area. G1–G15 dispositions, including G4 NOT MET, remain
> unchanged; all derived docs are synchronized to v1.02.05.

### User-Visible Changes

- Long and growing contexts do less q-local work per turn. In the paired
  5-round mission benchmark, `turns-100` q-local overhead drops from 12,755.1 ms
  to 7,313.8 ms (0.573×), `turns-200` from 106,983.4 ms to 56,336.0 ms (0.527×),
  and the corrected 400-turn baseline from 903,954.5 ms to 459,687.0 ms (0.509×).
  Median `turns-100` turn gap at index 98 drops from 347.9 ms to 197.6 ms.
- Short missions, resume, subagents, cancellation, repository edits and two
  concurrent sessions remain within their no-regression gates in a contention-free
  10-round recheck (maximum wall ratio 1.082×).
- Provider payload/order, dynamic tiers, working set, GSD pins, reflection and
  fresh operational checkpoint semantics are unchanged.

### Implementation

- `runtime/context-assembly/state-aware-helpers.rkt`: keep a bounded oldest-first
  queue of the last assistant/user messages and materialize text only for that
  tail; preserve exact selection, join order, 200-character truncation and `#f`
  for `n=0`.
- `benchmarks/mission/`: deterministic request-addressed provider responses,
  200/400-turn workloads, a mission-benchmark consecutive-tool cap raised to
  1000 so long probes can complete, and a bounded provider-failure
  characterization harness.

### Bug Fixes

- None. The W1 fix removes history-proportional text materialization from the
  incremental cache-hit path without changing the exact assembled output.

### Breaking / Behavior Changes

- None. The newest-first tail order, `". "` separator, 200-character truncation,
  `#f` for `n=0` and negative-`n` guard are byte-exact against the prior
  implementation. Provider payloads, message order, dynamic tiers, working set,
  GSD pins, reflection, checkpoints and final outcomes are unchanged.

### Migration Notes

- No migration is required. Existing sessions and checkpoints remain valid; the
  change is internal to incremental context assembly and falls back to the
  unchanged full path on every invalidation.

### Testing

- W0: corrected 13-workload × 5-round baseline and deterministic provider-failure
  characterization; all benchmark rounds `ok`.
- W1: failing-first work-bound and byte-exact differential tests, 129/129 focused
  tests, paired 5-round mission benchmark, and a contention-free short-workload
  recheck (maximum wall ratio 1.082×).
- Independent exact-head reviewer APPROVED all three final heads after a first
  round caught and corrected a newest-first ordering regression.
- `racket scripts/release-prep.rkt --verify-derived` is green and idempotent.
  Mandatory protected CI is the final merge gate.

### Operational / Release

- Version surfaces, README status/metrics, workflow pins, quick-admission hashes,
  tier-ownership matrix and wave-integrity registers are synchronized to
  v1.02.05. Resume-restoration and provider-resilience production changes were
  deliberately not activated because no failure was demonstrated.

## v1.02.04 — 2026-12-08

Released 2026-12-08.

> v1.02.04: tracked as release milestone #910. Delivers measured agent
> execution and orchestration efficiency for complete autonomous coding
> missions. A reproducible in-repo mission harness established the frozen
> baseline and attributed the dominant integrated cost to repeated full-history
> context assembly. W1 per-message derived-fact memoization was rejected by its
> own paired evidence; W2 incremental context assembly reuses unchanged history
> prefixes through a session-scoped bounded cache and falls back to the exact
> full path on every fork, compaction, configuration, working-set, hook or
> reflection change. G4's historical absolute targets remain unmet and are
> reported unchanged.

### User-Visible Changes

- Long autonomous missions do substantially less q-local work per turn. In the
  frozen 5-round paired mission benchmark, `turns-100` q-local overhead drops
  from 28224.9 ms to 13034.7 ms (0.462×) and wall time from 28299.5 ms to
  13115.1 ms (0.463×); `turns-50` q-local drops from 4003.1 ms to 2346.0 ms
  (0.586×).
- Growing-context missions improve from 1502.7 ms to 1055.8 ms wall (0.703×)
  and from 1353.1 ms to 900.7 ms q-local (0.666×). Provider wait, tool results,
  mission outcomes and terminal-state semantics are unchanged.
- Short missions, tool batches, subagents, resume, cancellation, repository
  edits and two concurrent sessions stay within their frozen no-regression
  gates; the incremental path is deliberately bypassed for histories shorter
  than eight messages.

### Features

- `q/benchmarks/mission/`: deterministic scripted-provider mission harness with
  13 representative workloads, provider-wait/tool-coverage/q-local accounting,
  CPU/GC/VmHWM measurement, deterministic outcome checks and a `--compare`
  ratio CLI. This is the reproducible evidence source for the frozen gates.
- `runtime/context-assembly/turn-context.rkt`: session-scoped weak assembly
  cache keyed by a stable configuration/working-set fingerprint and history
  prefixes compared by stable message id. Prefix hits reuse the tiered context
  and checkpoint coordinate state and assemble only the new tail.
- `runtime/context-assembly/context-floor.rkt`: exact tail extension that keeps
  working-set records in the regular pool, rebuilds dynamic tier counts and
  provider ordering over the assembled history, and deduplicates GSD pins to
  match the full builder exactly.
- `runtime/context-assembly/state-aware-builder.rkt`: reports the state-adjusted
  working set so cached and fresh paths use the same effective working set.

### Bug Fixes

- None. This release is a measured performance delivery with no behavior change.

### Breaking / Behavior Changes

- None. Assembled message lists, provider request counts and ordering, tool
  results, session persistence bytes, event ordering and final outcomes are
  exact-equivalent to v1.02.03 for equivalent missions. Every cache invalidation
  case falls back to the unchanged full assembly path.

### Migration Notes

- No migration is required. Existing sessions and checkpoints remain valid; the
  new assembly cache is derived state keyed to the live session and is discarded
  on any unsafe change.

### Testing

- W0: 13/13 mission workloads pass in every baseline round; independent review
  APPROVED at exact heads; protected CI 18/18 before merge.
- W1: focused tests passed but paired runs were 1.06×–1.20× slower than the
  immediate baseline; the code was rejected and is not released.
- W2: 11 incremental exactness/regression tests, 101-test focused impact set,
  243-test `./qt quick --changed HEAD` impact run, independent review APPROVED
  after two REQUEST_CHANGES cycles, protected CI 18/18 on the exact reviewed
  content. Official paired evidence and resource bounds are recorded in
  `results/w2-evidence.md`.
- Frozen gates G11–G15 are mapped in `.planning/VALIDATION-V1.02.04.md`;
  G1–G10 and the coverage manifest are unchanged.

### Operational / Release

- Version-derived artifacts are synchronized to v1.02.04 with the one-operation
  `release-prep --regenerate-derived` / `--verify-derived` workflow; the
  changelog, README metrics, docs version references, tier matrix, quick
  admission pins and wave-integrity registers are regenerated and verified.
- Comprehensive verification remains activated as the authoritative policy;
  production selective verification, D5 adoption and CL5 research workflows
  remain not activated. No scheduler state was activated by this release.
- Release workflow, asset digests, provenance and milestone closure are
  verified from GitHub state after publication.

## v1.02.03 — 2026-12-08

Released 2026-12-08.

> v1.02.03: tracked as release milestone #909. Delivers the incremental
> session persistence and development-efficiency improvements selected by the
> completed v1.02.03 research: single-pass JSONL decode with validated
> checkpoint-based incremental session resume (safe fallback, exact results,
> byte-identical sidecars), a bounded per-message token memo on the estimate
> miss path qualified by the growing-context probe, and one-operation
> regeneration and verification of the version-derived release artifacts.
> The measured selective-eviction proposal was rejected by its own evidence
> bar (the >= 10% integrated-benefit threshold does not clear in any measured
> cell), so the bounded wholesale-reset cache is retained. The frozen G4
> absolute targets remain unmet and are reported honestly: the 120 ms
> from-messages-8000 objective is provably unreachable without also cutting
> save-index! (composite save+fold floor 267.7 ms at 8000 entries).

### User-Visible Changes

- Session resume is substantially faster and decodes the durable log once:
  session load at 8000 entries drops from 863 ms to 500 ms, full index
  rebuild from 1130 ms to 490 ms, and index load from 702 ms to 386 ms
  (paired r0 baselines, same harness and host).
- Unchanged and small-tail resumes restore from a validated checkpoint
  instead of a full rebuild: 484 ms unchanged and 628 ms for a +10-entry
  tail at 8000 entries, against a 614 ms full rebuild, with byte-identical
  sidecars and exact index equality; truncated, replaced, corrupt,
  version-mismatched or deleted checkpoints fall back to the exact full path.
- Repeated token estimation over an unchanged history prefix returns the
  memoized per-message totals on the estimate miss path (measured warm p50
  0.10–0.11 ms across the growing-context probe cells); token totals and
  invalidation semantics are exact-equivalent to v1.02.02.
- Release preparation is now one operation: `racket
  scripts/release-prep.rkt --regenerate-derived` regenerates the
  version-derived artifacts (tier-ownership matrix, quick-admission pins,
  wave-integrity register SHA256SUMS, README metrics, docs version refs)
  and `--verify-derived` detects stale artifacts with a file list before the
  release workflow does.

### Features

- `runtime/session/session-checkpoint.rkt`: atomic checkpoint write, validated
  incremental resume (`session-checkpoint-resume` returning `source` of
  `'checkpoint` or `'full`), and `session-checkpoint-invalidate!`; the
  durable log's hash chain remains the integrity authority and the checkpoint
  is derived cache state only.
- `util/jsonl.rkt`: `jsonl-read-from-port` parses each line exactly once
  (failed parses count as corrupted lines with identical warning behavior).
- `scripts/release-prep.rkt` with `--regenerate-derived` / `--verify-derived`,
  wired into `scripts/sync-version.rkt` and `scripts/bump-version.rkt`, with
  the contract suite `tests/test-release-prep.rkt` (idempotence,
  determinism, stale detection on a synthetic tree).

### Breaking / Behavior Changes

- None. Provider output, token totals, index contents, sidecar bytes and
  fallback results are exact-equivalent to v1.02.02; checkpoints are derived
  cache state and every validation failure falls back to the unchanged
  full-rebuild path.

### Migration Notes

- No migration is required. Sessions written by v1.02.02 resume unchanged;
  checkpoints are written at session close and ignored (then rebuilt) when
  invalid.

### Testing

- W1 equivalence: 8/8 checks (checkpoint write->resume equality, sidecar
  byte-identity, tail scenarios, wired build-index equality, fallback
  scenarios) plus 17/17, 5/5 and 6/6 verify-script passes; G7/G8 gate cells
  met at their frozen targets (load-8000 500 ms <= 600, rebuild-8000
  490 ms <= 850, load-8000 386 ms <= 500, unchanged-resume 484 ms <= 650,
  +10-tail 628 ms <= 700).
- W2 probe asserts: zero anomalies and zero token mismatches across all
  growing-context cells; the eviction proposal is recorded as rejected by
  its >= 10% evidence bar rather than silently dropped.
- Protected CI passed 18/18 required checks on each wave's final reviewed
  head (W1 `ff90e5bb`, W2 `719b5c72`, W3 `4be78b1c`).

### Operational / Release

- Version surfaces, README metrics, tier-ownership matrices and subsystem
  manifest are synchronized to v1.02.03. The frozen CL5 coverage manifest
  remains byte-identical because release governance binds its digest.
- Release publication uses the annotated `v1.02.03` tag and the protected
  workflow; provenance and milestone closure are verified from GitHub state.
- Activation states in this release: comprehensive verification remains
  activated as the authoritative policy; production selective verification,
  D5 adoption and CL5 research workflows remain not activated. No scheduler
  state was activated by this release.

## v1.02.02 — 2026-12-07

Released 2026-12-07.

> v1.02.02: tracked as release milestone #908. Delivers measured
> autonomous-coding performance improvements selected by the completed
> v1.02.02 research: compile the GSD progress regex once, reuse exact
> whole-history token estimates under a bounded session-safe cache, and
> build/load session indexes in linear folds with streaming sidecar writes.
> Sequential and incremental work was optimized before any reuse; no new
> native parallelism was introduced. Frozen G4 absolute targets for
> 8000-entry parent-less rebuild/load were not met with realistic payloads
> and are reported honestly in the validation artifacts.

### User-Visible Changes

- Large context assembly is faster: the 262144-character gate cell drops
  from 28 ms to 7 ms and the 8192-character cell to 0 ms, with provider
  message order and tiers unchanged.
- Repeated token estimation over an unchanged message history is exact and
  effectively free in the measured gate cells (131072 and 262144 characters
  at p50 0 ms), while append/replace/reorder/compact and explicit clear
  invalidate correctly.
- Session index construction from decoded messages drops from 332 ms to
  280 ms at 8000 entries; parent-less rebuild drops from 1362 ms to
  1252 ms. `load-index` and full JSONL rebuild remain decode-bound and do
  not meet their frozen absolute targets.

### Features

- `clear-context-token-cache!` and `context-token-cache-stats` expose the
  explicit invalidation and bounded reuse surface for token estimation.
- `save-index!` streams through a same-directory temporary file and renames
  on success, preserving byte-identical sidecars and leaving the previous
  sidecar untouched on serialization failure.

### Breaking / Behavior Changes

- None. Token totals, provider output order, index contents, sidecar bytes
  and tool results are exact-equivalent to v1.02.01. Out-of-band mutation of
  cached message payloads requires `clear-context-token-cache!`.

### Migration Notes

- No migration is required. Callers that mutate message objects after
  estimating a history should call `clear-context-token-cache!` as part of
  the mutation boundary; normal immutable-message flows are automatic.

### Testing

- Exact-equivalence harnesses compare provider output, token totals, index
  contents and sidecar bytes against the v1.02.01 baseline; all 32 checks
  across W1/W2/W3 pass.
- Focused Racket tests, changed-file quick lanes and all three required CI
  test shards pass on the final wave heads. `./qt default` was attempted
  locally but interrupted after extended runtime; protected CI owns the
  exhaustive and cross-version verdict.

### Operational / Release

- Version surfaces, README metrics, tier-ownership matrices and subsystem
  manifest are synchronized to v1.02.02. The frozen CL5 coverage manifest
  remains byte-identical because release governance binds its digest.
- Release publication uses the annotated `v1.02.02` tag and the protected
  workflow; provenance and milestone closure are verified from GitHub state.
- Activation states in this release: comprehensive verification remains
  activated as the authoritative policy; production selective verification,
  D5 adoption and CL5 research workflows remain not activated. No scheduler
  state was activated by this release.

## v1.02.01 — 2026-12-07

Released 2026-12-07.

> v1.02.01: tracked as release milestone #907. Delivers the measured
> runtime and verification-throughput improvements selected by the
> completed v1.02.01 research (metadata-classifier regex hoisting,
> decode-once session recall with bounded native-parallel decode, and
> structured errno network-error classification). Deferred proposals
> (arch-report parallel analysis, metadata parallel residual) and the
> rejected generic-parallel-framework direction remain out of the
> milestone.

### User-Visible Changes

- Test-metadata classification (inventory/lint gates) is ~15–28× faster:
  the per-line regex compilation in the classifier is hoisted to module
  load, cutting a cold classification pass from ~24–51 s to ~2–3 s and
  the CI classification steps proportionally.
- Session resume on an unindexed log decodes the durable session file
  once instead of twice (~1.7–1.9× on that path), and long sessions
  (≥512 entries) additionally decode on bounded native parallel threads
  with result-identical output and sequential fallback.
- Network failures that carry a structured errno are classified from the
  errno on Racket 9.1+ (terse messages like "timeout" no longer
  mis-classify); on Racket 8.10 classification is byte-identical to the
  previous message-regex behavior.

### Features

- `build-index-from-messages!`: session-index construction from
  already-decoded messages, enabling decode-once recall
  (runtime/session/session-index.rkt).
- `runtime/session/session-recall-parallel.rkt`: bounded parallel recall
  behind `futures-enabled?` with `min(processor-count, 4)` workers,
  deterministic in-order aggregation, per-chunk exception capture with
  sequential re-decode on failure, a ≤512-entry sequential threshold,
  and no nested pools (`parallel-recall-in-flight?`).
- `exn-classify-errno`-based network-error refinement in
  `util/error/error-classify.rkt` with dynamic availability resolution
  (8.10 fallback).

### Breaking / Behavior Changes

- None. Public contracts, session-store write authority, the sequential
  hash chain, request-policy authority, prepared-environment identity,
  and protected CI topology are unchanged.

### Migration Notes

- No migration is required: the release contains no contract or surface
  changes. Callers of the new `build-index-from-messages!` and
  `load-session-log/parallel` entry points get load-session-log-identical
  results; the parallel path falls back to the sequential decode below
  512 entries, without native parallelism, or on worker failure.
- Extensions that add test files should re-run the version-derived
  artifact generators they bind (`--metadata-inventory-json`, tier
  ownership matrix, subsystem manifest) exactly as previous releases
  required.

### Testing

- Focused owners cover the classifier matcher semantics (characterization
  pins written pre-change), decode-reuse equivalence (index content and
  sidecar byte-identity), parallel-recall equivalence/fallback/ordering,
  and structured errno classification on both runtimes. Version,
  documentation-freshness, release-note, expectation, lint-alignment,
  metrics, tier-ownership, subsystem-manifest, and release dry-run gates
  were run against this surface.
- Benchmark evidence (threshold sweep, worker counts, equivalence rows)
  is bound as the milestone's W5 provenance artifacts; the comprehensive
  sharded CI remains the authoritative broad regression gate.

### Operational / Release

- The classifier speedup reduces every CI run's metadata steps by roughly
  45–95 s of CPU on a 4-core host class; no workflow topology changed.
- The parallel recall path is inert on single-core hosts and Racket
  builds without parallel support; operators can force the sequential
  path with `current-parallel-recall-override` if needed.
- No scheduler state was activated by this release: comprehensive
  verification remains activated as the authoritative policy, while
  production selective verification, reduced verification, D5 adoption
  and CL5 research workflows remain not activated.

### Performance (measured, Racket 9.3 CS, 4-core host)

- `classify.rkt --metadata-inventory-json`: 25.51 s → 1.87–1.96 s;
  `classify.rkt --lint-metadata`: 50.96 s → 3.08–3.29 s; byte-identical
  inventory output.
- Unindexed-session first-prompt pattern: ~155 ms → ~83 ms (1000
  entries), ~647 ms → ~388 ms (4000 entries).
- Parallel recall (4000 entries): decode-only 0.82×, integrated
  decode+index 0.86× of sequential; equivalence and fallbacks pinned by
  tests. Raw benchmark evidence retained in the repository planning
  records (`.planning/v10201-research/results/`).

## v1.02.00 — 2026-12-05

Released 2026-12-05.

> v1.02.00: tracked as release milestone #906. Racket 9.3 CS becomes the
> primary runtime with the native `http-conn` networking path, while the Racket
> 8.10 compatibility lane and its reviewed package lock are retained. The
> release carries the three network/runtime waves on `main` plus the version
> and release-surface preparation for this tag.

### User-Visible Changes

- Connections are pooled with the built-in `http-conn`, and pooled responses
  no longer silently replay an automatic retry after a connection failure.
- A silent response head is bounded by a single deadline; a cancelled head
  worker retires instead of leaving a pooled connection pending.
- Plain-pipe EOF after partial data retains the peer-close parity behavior
  established with the 9.3 baseline.

### Features

- Racket 9.3 CS is the primary runtime target; Racket 8.10 remains a
  reviewed compatibility lane with its own lock entry and lock digest.
- The prepared-environment identity includes selected-entry lock digests and
  the exact installer SHA-256, so differing runtime selections cannot share
  one cache identity.

### Bug Fixes

- Removed runtime entries are no longer promoted from another entry's package
  table: a request for a version absent from the lock is rejected with the
  available entries named.
- The lock verifier uses the active Racket executable rather than an
  unrelated executable found on `PATH`, preventing compiled-artifact
  mismatches between runtime lanes.

### Breaking / Behavior Changes

- The package lock retains two reviewed runtime entries (8.10 and 9.3); the
  former 8.11 entry is gone. Requests for 8.11 now fail closed.
- Pooled `http-conn` clients have automatic reconnect disabled and surface a
  failed request instead of replaying it implicitly.

### Migration Notes

- Use Racket 9.3 CS for the primary development and CI lane; use the
  retained 8.10 entry only for compatibility checks. Callers relying on an
  8.11 lock entry must select a reviewed runtime.
- Code that relied on implicit pooled retries must handle the failed
  response and issue an explicit retry if one is wanted.

### Testing

- Focused owner tests cover peer-close parity, pooled `http-conn` behavior,
  head-deadline cancellation, lock selection, and prepared-environment
  identity. Version, documentation-freshness, release-note, expectation,
  lint-alignment, and release dry-run gates were run against this surface.
- The comprehensive sharded CI remains the authoritative broad regression
  gate; local focused runs are not presented as full PR verification.

### Operational / Release

- This wave refreshes the canonical version, package metadata, README
  version surfaces, synced documentation, compatibility matrix, quick
  admission record, and release notes. No release tag was created by this
  preparation.
- `docs/compatibility-matrix.md` records 8.10 as the minimum Racket version
  and 8.10 plus 9.3 CS as tested versions; the generated release manifest
  keeps `compatibility.min-racket` at 8.10.
- No scheduler state was activated by this preparation: comprehensive
  verification remains activated as the authoritative policy, while production
  selective verification, reduced verification, D5 adoption and CL5 research
  workflows remain not activated.

## v1.01.04 — 2026-12-04

Released 2026-12-04.

> v1.01.04: bounded follow-up to v1.01.03 (milestone #904), tracked as release
> milestone #905 / issue #10136, from exact baseline
> `dfc248609a0f0ab16b4e741c8e7793dd0126074f`. Six adjudicated obligations were
> resolved with real-path discriminating fixtures, minimal owner-local fixes,
> and an independent exact-head review. All previously closed and disproven
> findings remain unchanged.

### User-Visible Changes

- A zero-argument stop of a blackboard subscriber now drains every registration
  it owns, including entries inherited from shared or forked sessions, while a
  bus-targeted stop remains owner-bounded. Owner-local teardown still uses the
  scoped API (`RKT-F2-R1`).
- The blackboard container box and semaphore are no longer public exports;
  read-only snapshots and owner-scoped cleanup are the supported access paths
  (`RKT-F2-R2`).
- Composition-root and architecture reports share one read-based require
  extractor and enforce every compound require target, so nested `begin` and
  `module` forms can no longer hide a boundary violation (`ARC-F02-F03-R1`,
  `ARC-F02-F03-R2`).
- The hotspot gate scores every scanned file against the declared threshold and
  no longer masks an over-threshold file by ranking it outside the top ten
  (`ARC-F02-F03-R3`).
- Canonical architecture documentation and selected dependency-policy sections
  are checked for missing module paths, catching stale `.rkt`/`.rktd` references
  before release (`ARC-F02-F03-R4`).

### Breaking / Behavior Changes

- `stop-blackboard-subscriber!` with no bus argument now stops all registrations
  owned by that subscriber, not only entries created directly by it. Callers
  that need bus-specific behavior must pass the bus explicitly.
- Direct imports of `blackboard-container-box` and `blackboard-container-semaphore`
  from `agent/blackboard.rkt` are no longer supported. Use the read-only snapshot
  and owner-scoped cleanup APIs.
- Architecture and documentation gates now fail on previously tolerated hidden
  compound require targets, unranked over-threshold hotspots, and stale canonical
  module paths.

### Migration Notes

- No configuration schema or CLI flag migration is required. Extension authors
  using blackboard teardown should prefer `stop-blackboard-session-subscription!`
  for owner-local cleanup and pass a bus only when a targeted stop is intended.
- Local scripts that imported the removed blackboard container bindings must use
  the supported snapshot accessors. No session-log or event-contract format changed.

### Testing

- Each obligation carried a deterministic red-first fixture against the real
  production path, a minimal correction, and green discriminating controls.
  Focused suites, `./qt quick --changed`, the architecture lane, and the
  contract/import/protocol/metrics checks passed at the reviewed head.
- Required sharded CI passed on exact implementation head
  `2e4aaf73ecea52412ecec8c6e5214e2943b45c32` before merge. Local broad rehearsals
  were not presented as complete PR verification.

### Operational / Release

- The implementation wave landed on `main` as squash commit
  `a53b4dc5f975aa6eb4a97add6a0c7aa5808d1389`; full per-ID reconciliation evidence
  was published before release preparation.
- This release only refreshes version surfaces, derived ownership/admission gates,
  and release notes. The carried `FLOW-F2-R1` contract-only disposition, excluded
  audit items, CL5 activation state, and historical `docs/reports/*` stay untouched.
- No scheduler state was activated by this follow-up: comprehensive verification
  remains activated as the authoritative policy, while production selective
  verification, reduced verification, D5 adoption and CL5 research workflows remain
  not activated.

## v1.01.03 — 2026-12-04

Released 2026-12-04.

> v1.01.03: Residual differential-audit reconciliation (milestone #904) from
> exact baseline `982d578ad0e2ecb610bd83d17f54f653deca8842` (v1.01.02). Ten
> remediation issues (#10123–#10132) landed with deterministic red-first
> fixtures, minimal owner-local corrections, discriminating controls and an
> independent exact-head review. The carried FLOW-F2-R1 contract-only
> disposition remains unchanged; closed milestones #902/#903 and CL5 state
> were untouched.

### User-Visible Changes

- Shared-blackboard sessions now own their registrations: secondary and forked
  sessions no longer unregister the CLI owner, and close detaches only the
  closing session's entry (#10123). The raw mutable subscription box is no
  longer exported; read-only snapshots and owner-scoped cleanup APIs replace
  direct test and consumer mutation (#10131).
- Test metadata with repeated `@requires` is validated and consumed on every
  declaration, so the lint/recognition path and the run-tests consumer agree
  regardless of declaration order (#10124). Explicitly empty `--only` lint
  selectors are rejected before any checker runs (#10125).
- Architecture gates share one read-based require extractor that understands
  nested `begin`/`module` forms and qualified require specs, includes nested
  modules in cycle and boundary scans, and fails closed on unreadable sources
  (#10126, #10127). The Agent→LLM boundary now enforces an owner-approved
  narrow contract allowlist rather than a broad layer waiver (#10128).
  Hotspot blocking uses the declared 20,000-score predicate on every scanned
  file with explicit risk notes for pre-existing hotspots (#10129).
- Release bundles bind hosted producer identity: the release workflow exports
  the trusted `github.run_id` and run URL to every step, and manifest
  generation/verification record and require that identity end to end while
  keeping explicit `local`/`dry-run` recovery sentinels (#10130).

### Breaking / Behavior Changes

- Direct consumers of the blackboard subscription registry can no longer use
  the raw mutable `current-subscription` box. Use `blackboard-subscription-entries`
  for read-only snapshots and `stop-blackboard-session-subscription!` for
  owner-scoped teardown.
- `run-rpc` accepts canonical `session-config` values by normalizing them into
  a fresh mutable hash view; no caller-owned config is mutated.
- Empty or repeated `--only` selectors fail closed before checker dispatch.
- Broad `agent` imports from `llm/` now fail the architecture gate unless they
  use the approved stable contracts or the narrowly allowed `llm/stream.rkt`
  `only-in` helper.

### Migration Notes

- No configuration schema or CLI flag migration is required. Operators should
  continue passing the hosted release workflow identity through the top-level
  workflow environment; local bundle recovery keeps `local`/`dry-run`
  provenance semantics.
- Test fixtures and extensions that mutated the blackboard registry directly
  must switch to the read-only inventory accessors and owner-scoped APIs.

### Testing

- Every remediation issue carried a deterministic red-first fixture against the
  real production path, a minimal correction, green discriminating controls and
  focused component gates. Architecture and release fixtures drive the real
  `scripts/arch-report.rkt`, release workflow and bundle scripts.
- Local focused and impact-selected lanes passed at the integration head;
  comprehensive regression verification remains CI-owned.

### Operational / Release

- Release preparation refreshes the version surfaces, canonical doc markers,
  README metrics/status, ownership matrix, quick-admission record and CL5
  dormant-shadow pins together; CL5 remains unactivated.
- Publication uses the annotated `v1.01.03` tag and the hosted release workflow.
  The generator and verifier require the hosted producer run id and URL from
  top-level workflow env; local/dry-run bundles keep explicit sentinels.
- Activation states in this release: comprehensive verification remains
  activated as the authoritative policy; production selective verification,
  reduced verification, D5 adoption and all CL5 research workflows remain
  **not activated**. No scheduler state was activated by the audit follow-ups.

## v1.01.02 — 2026-12-03

Released 2026-12-03.

> v1.01.02: Differential Audit-Fixture follow-up (milestone #903) to v1.01.01.
> Resolves the remaining original audit obligations and 17 adjacent
source-backed findings from the 2026-12-03 differential audit at commit
> `96562a889dd114ed97b28a5126def9828bfe77ac`. Every follow-up shipped with a
> deterministic red-first fixture, a minimal owner-local correction, green
> discriminating controls and an independent exact-head review.

### User-Visible Changes

- Verification evidence is stronger: L4 now derives pass verdicts from the
  outcomes they attest (#10095), enforces exact six-shard partition coverage
  and global path uniqueness (#10104), binds release bundles to trusted run
  lineage with explicit local provenance (#10111), aligns the metadata CLI
  selected-root and repeated-enum semantics (#10105), and rejects duplicate
  lint selectors before running checks (#10112).
- Session ownership is exact across shared buses: late compaction can no
  longer write after closure (#10096), blackboard and event-handler teardown
  detach only the closing session's subscriptions (#10097, #10098), and dedup
  progress advances only after acknowledged persistence (#10107).
- GSD authority and accounting are durable: persisted cancellation is
  normalized before worker effects (#10099), budget admission rechecks fresh
  state before and after lease acquisition with both ceilings enforced
  (#10100), and legacy timeout retries accumulate usage correctly (#10101).
- Provider and tool lifecycle hardening: abnormal pooled responses are
  discarded by reacquisition and ambiguous Content-Length framing is rejected
  (#10102), revoked dispatch workers retire in bounded time with no late
  effects and every input ID is answered (#10103), Azure model policy is
  consistent between eager and streaming paths (#10108), and configured
  Browser screenshot cap and vision settings reach their consumers (#10106).
- Architecture and telemetry scope is documented explicitly: live gate
  predicates, partial FSM observation and ARC-F01 breadth are characterized
  with reproducible fixtures (#10109, #10110); no policy or dispatch authority
  was widened and closed milestone #902 remains untouched.

### Breaking / Behavior Changes

- L4 aggregation now derives a pass verdict from the record's own outcomes;
  sum-consistent failure counts or failing per-file evidence can no longer be
  reported as a passing lane. Profile skips and timeout precedence are
  unchanged.
- Release bundle verification now requires explicit trusted-producer run
  lineage; locally generated and dry-run bundles must declare their explicit
  `local` / `dry-run` provenance sentinel.
- Duplicate `--only` lint selectors are rejected before any checker runs.

### Migration Notes

- No configuration, CLI flag, schema or public API migration is required.
  Operators publishing bundles should pass `Q_RELEASE_WORKFLOW_RUN_ID` and
  `Q_RELEASE_WORKFLOW_RUN_URL` from the release workflow; local recovery
  bundles keep the existing sentinel behavior.

### Testing

- Every follow-up carried a deterministic red-first fixture on the real
  production path, green discriminating controls and affected component
  suites; mandatory CI was green on the final head (18/18 checks, including
  three full-test shards and the platform lane).
- Full regression evidence remains a CI-owned gate; local runs used focused
  tests plus `./qt quick --changed` as impact feedback only.

### Operational / Release

- Publish only after annotated tag `v1.01.02`, CI-strict `release_preflight`
  (including recorded gate evidence), the protected release workflow and its
  approvals. Verify tag/source identity, artifacts and manifest before closing
  the plan and milestone.
- Activation states in this release: comprehensive verification remains
  activated as the authoritative policy; production selective verification,
  reduced verification, D5 adoption and all CL5 research workflows remain
  **not activated**. No scheduler state was activated by the audit follow-ups.

## v1.01.01 — 2026-12-02

Released 2026-12-02.

> v1.01.01: Audit-Fixture remediation (milestone #902) — close ten verified
> audit defects and five characterization-first P2 findings across
> verification gates, terminal authority, provider reliability, and
> architectural ownership, with red-first evidence and exact-head review for
> every fix.

### User-Visible Changes

- Verification gates are enforceable: the metadata-lint CLI publishes its
  verdict as a real exit code (#10061), architecture cycle detection reads
  nested require forms correctly (#10066), the lint-all entrypoint fails
  closed on unknown or missing mandatory scripts (#10075), and L4 regression
  evidence is identity-bound to the run that produced it (#10074).
- Terminal authority: tool-dispatch start-vs-timeout arbitration can no longer
  both dispatch and answer synthetically (#10062); /go campaign budget refusal
  is terminal for the whole downstream sequence (#10063); a durable pause
  vetoes the legacy timeout retry (#10071).
- Provider reliability: peer-closed stream errors wrap with full retryable
  metadata on OpenAI-compatible/anthropic paths (#10065); connection-pool
  reuse re-earns validity only after the declared body is fully drained
  (#10064); anthropic/azure propagate the same request/TTFB budget policy
  fields as the other adapters (#10070).
- Architectural ownership: dependency extraction fails closed on unreadable
  source and reads `prefix-in` module paths correctly, and the dependency
  policy's browser layer is enforced with the browser→runtime coupling
  removed (#10067). Iteration FSM observation is invocation-scoped
  telemetry (#10068). Session closure defers destructive cleanup until
  writer ownership releases — exactly once, including exceptional unwind —
  and can no longer be orphaned by a release racing the ownership timeout
  (#10069). Mid-session conclusion dedup is session-owned and synchronized
  across publisher threads (#10072). Blackboard subscriptions are explicitly
  owned — no orphaned registrations across multiple buses (#10073).

### Breaking / Behavior Changes

- No public API or authority-model breaking change. `load-browser-settings`
  now accepts the merged settings hash instead of a `q-settings` struct
  (browser layer may not import runtime; the single production caller
  unwraps the struct) and `stop-blackboard-subscriber!` tears down every
  registration the subscriber created rather than only the latest — both
  are the documented-intent behaviors, with the single-runtime contract
  preserved (#10067, #10073).
- A deferred session close (ownership timeout or same-thread close) now
  returns before destructive cleanup and completes it at ownership release;
  this replaces the previous fall-through that could emit `session.closed`
  while a prompt or compaction writer still owned the session (#10069).
- The tier-ownership matrix artifact is version-scoped:
  `artifacts/tier-ownership/v1.01.01-w0/` is added for this release while
  all historical pinned artifacts remain available.

### Migration Notes

- No data migration is required. Existing sessions, campaigns, checkpoints,
  receipts and staged journals remain readable; session-close deferral is
  internal to the runtime lifecycle and invisible to callers (the
  `close-session!` signature and idle-close behavior are unchanged).
- Callers of `load-browser-settings` outside the runtime must pass the
  merged settings hash (`q-settings-merged`); in-tree callers are updated.
- Comprehensive verification remains the authoritative policy for PR
  decisions; nothing in this release changes verification or admission
  policy.

### Testing

- Each remediation wave landed with a deterministic red-first fixture
  (5–6 cases per wave incl. controls), pinned neighboring suites, the
  governance battery (milestone gate, arch parameters, deterministic clock,
  subsystem maps, tier-ownership artifact identity), `./qt quick`, and
  lint 22–23 passed with only non-blocking advisories.
- Exact-head required CI was green (18/18 checks) on every reviewed merge;
  independent read-only reviews at exact heads gated each merge, including
  one demonstrated race fix (#10069 review F1) and one missed-caller fix
  (#10067).
- Comprehensive regression, platform, security, workflow, TUI, smoke and
  release-publish verification remain authoritative CI gates; no local
  targeted result is presented as a complete regression verdict.

### Operational / Release

- Accepted safeguards: fail-closed selection and admission, exact-head CI
  on reviewed heads, independent reviews, pinned evidence, preserved failed
  runs, no post-hoc threshold changes, and rollback to comprehensive
  verification.
- Milestone #902 records this release and carries no required-fix
  obligations (registry and milestone agree there is nothing to gate for
  v1.01.01).
- Activation states in this release: comprehensive verification remains
  activated as the authoritative policy; production selective verification,
  reduced verification, D5 adoption and all CL5 research workflows remain
  **not activated**. No scheduler state was activated by this release.

## v1.01.00 — 2026-11-30

Released 2026-11-30.

> v1.01.00: Agent-Oriented Architecture — ship canonical ownership and semantic
> navigation, pure GSD decisions and behavioral contracts, plus a complete,
> transparent CL5 evaluation whose negative results are accepted rather than
> converted into production policy changes.

### User-Visible Changes

- Canonical subsystem maps and explicit responsibility ownership are available
  as derived developer context (#9978, PR #9984). Ownership, capability and
  subsystem manifests are generated artifacts, not hand-maintained parallel
  inventories, and remain advisory to authoritative verification.
- The semantic developer navigator and focused task-context tooling are
  available for local exploration (#9979, PR #9985). CL5 measured the primary
  owner-location endpoint at 0→0 on four executed tasks; no cognitive-load
  reduction is claimed.
- GSD capability boundaries now include pure decision owners for supplemental
  disposition, delivery outcome, delivery-stop and retry authorization
  (#9981/CL4 and CL5 PRs #9957, #9969, #9981, #10033, #10037). Effectful Git,
  persistence, process and authorization boundaries remain in thin adapters.
- Behavioral provider/consumer contracts cover the delivery retry decision and
  its production consumers. Contract-coverage diagnosis, escalation tooling and
  scoped admission were qualified at the real consumer boundary (#10032,
  #10033, #10040, #10043, #10046, #10052).
- Retry-authorization semantics were corrected: absent or explicit `#f` identity
  fields block with `stale-identity`; whitespace-only findings inside lists
  block with `missing-findings`; the durable validator shares the normalized
  owner with the decision layer (#10043). Legacy compatibility and refusal
  ordering are preserved.
- Coordinator-checkpoint effect-boundary coverage pins semantic-limit cases for
  fabricated snapshots and seeded-journal effect controls for `'ok` and
  `'review-infra-retry`; journal, stage, campaign and counter assertions are
  unchanged, and no second decision implementation was added (#10041, #10044).
- Verification integrity was improved without relaxing any gate: observed
  production-CI environment capture is observational only (#10023); the GSD
  snapshot marker uses an eager q-owned PID binding to avoid a reentrant
  `delay-ffi-obj` failure (#10022); a timing assertion was made relative to its
  call window (#10034).
- Advisory contract-driven analysis is retained: cost diagnosis, P2-B/C/D/E
  calibration, P3 collection, selector-origin evaluation, real-selector shadows,
  A1 admission-gap analysis, B1 qualification, W3 mutant preparation and E1
  feasibility are documented with pinned evidence. None changes required CI,
  test selection, scheduling, admission authority or release policy.
- Other delivered changes since v1.00.32 include the `./qt` facade and single
  Racket execution engine, required-offline and lane-based verification,
  scheduler and startup repairs, test retiering and ownership/covers
  regeneration, setup/artifact integrity hardening, and macOS platform
  reliability fixes (#9913–#9975).

### Research Outcomes

- A — component-local contract verification: **REJECT** authoritative selective
  verification. Two bounded real-selector shadows measured `NO_SAVING`:
  `S=-1.1650134645562509` (14 selected / 9 comprehensive files) and
  `S=-0.31583203644758306` (7 selected / 9 comprehensive files). Advisory use
  and architectural improvements are retained.
- B — subsystem maps / semantic navigator: **REJECT as measured** under the
  pre-registered 20% rule. The primary relevance metric was 0 in every session
  in both arms; the measurement instrument requires revision and secondary
  observations remain exploratory.
- C — persistent evaluation worker: **REJECT**, re-confirmed from CL3.
- P3 — prospective efficiency population: **REJECT** for efficiency estimation;
  100 records yield 7 eligible cases (`S1 3`, `S2 0`, `S3 4`).
- W3 — confirmatory mutation evaluation: E1 **REJECT** bounded feasibility
  (0/12 qualified); E2 was not executed and E3 remains unevaluated and held.

No cognitive-load reduction, CI-time saving, generalized 40% improvement, or
selection-safety improvement has been demonstrated.

### Breaking / Behavior Changes

- No public API or authority-model breaking change. New CL5 scripts, workflows
  and reports are evaluation infrastructure and are not required checks.
- Retry-decision identity/findings validation is stricter for malformed or
  missing identity data; this corrects authorization semantics and preserves
  legacy load paths. It is a separate scoped correction, not a selection-policy
  change.
- The tier-ownership matrix artifact is version-scoped:
  `artifacts/tier-ownership/v1.01.00-w0/` is added for this release while all
  historical pinned artifacts remain available.

### Migration Notes

- No data migration is required. Existing campaigns, checkpoints, receipts and
  staged journals remain readable.
- Operators and agents should continue to use comprehensive verification for
  authoritative PR decisions. Advisory navigator output and shadow selection
  results must not be promoted into required checks without a separate
  evidence-backed policy decision.
- Direct `deepseek/deepseek-flash` was unavailable during CL5 trials; a
  pre-registered `openrouter` substitute was used identically in both arms for
  those research trials only. This is not a runtime provider change.
- Two `extensions/gsd/wave-docs.rkt` compatibility wrappers are retained
  intentionally for the existing export contract; expired TODO markers were
  replaced with explicit retention notes. No behavior changed.

### Testing

- Focused CL5 harness, contract, admission, shadow-result, relevance-path and
  trial-runner suites passed during development; exact-head required CI was
  green on each reviewed merge.
- Release preparation verifies version consistency, doc freshness, generated
  artifact drift, release notes, metrics/README pins, tar/bundle dry runs and
  the release-preparation test suites before publication.
- Comprehensive regression, platform, security, workflow, TUI, smoke and
  release-publish verification remain authoritative CI gates; no local targeted
  result is presented as a complete regression verdict.

### Operational / Release

- Accepted safeguards: fail-closed selection and admission, exact-head CI on
  reviewed heads, independent reviews, pinned evidence, preserved failed runs,
  no post-hoc threshold changes, and rollback to comprehensive verification.
- Still held: production selective verification, reduced verification, D5
  adoption, required-CI changes, authoritative policy changes, release-policy
  changes, additional contract-repair campaigns, new cognitive-load experiments,
  W3 E2/E3, and reopening rejected tracks.
- Formal CL5 closeout is recorded in PR #10058 and
  `docs/reports/CL5-FINAL-INITIATIVE-REPORT.md`; #9982 and #9976 are closed with
  accepted negative and partially achieved outcomes. Milestone #901 records this
  release and has no required-fix obligations.
- Activation states in this release: comprehensive verification remains activated
  as the authoritative policy; production selective verification, reduced
  verification, D5 adoption and all CL5 research workflows are **not activated**.
  No scheduler state was activated by this release.
- The release workflow records workflows-suite gate evidence from an unsharded
  full-suite invocation. This repairs the publication pipeline's evidence step
  without changing suite content, required checks or retry policy.

## v1.00.32 — 2026-11-11

Released 2026-11-11.

> v1.00.32: GSD autonomy robustness — fix the three engine defects the W2
> acceptance canary found (structured-RED probe wait, infra-retry routing,
> checkpoint location identity) with RED-first tests and full protected
> delivery, and ship the planning reconciliation deliverables.

### User-Visible Changes
- The GSD red-checkpoint's structured-RED probe wait is settings-derived:
  new key `gsd.structured-red-wait-seconds` (default 300 s, floor 60 s,
  invalid values fall back to the default with a warning). One derived
  value drives both the registry verification-wait and the job kill
  timeout — probes on slow hosts are no longer wave-failed on wall-clock
  alone (#9897).
- Infra/timeout retries that resume over already-committed work now route
  directly to GREEN verification instead of re-dispatching the
  implementation phase into completed work and terminally failing "phase
  made no progress" (#9898).
- RED checkpoint locations are namespaced by the campaign instance (the
  record's created-at): a recreated campaign lands on a fresh checkpoint
  namespace instead of inheriting a poisoned one (#9899).

### Breaking / Behavior Changes
- New settings key `gsd.structured-red-wait-seconds` (default 300, floor
  60). Operators who pinned checkpoint paths by the old formula must
  re-derive: new checkpoints for recreated campaigns write to a
  created-at-derived namespace; existing/legacy locations remain loadable
  and nothing is migrated.

### Migration Notes
- No data migration is required. Old RED checkpoints (pre-instance) remain
  readable; the instance-aware formula applies only to NEW checkpoints.
- The tier-ownership matrix artifact is version-scoped:
  `artifacts/tier-ownership/v1.00.32-w0/` replaces the v1.00.31-w0
  artifact for drift enforcement.

### Testing
- New suites: test-gsd-structured-red-wait (7/7),
  test-gsd-author-retry-satisfied (3/3; RED proven in both observed canary
  failure modes with a real-git fixture, a real structured-RED probe and a
  candidate GREEN probe), test-gsd-red-checkpoint-instance-key (5/5; legacy
  pin + distinct-instance + same-instance stability). Full fast suite green
  on each exact committed tree; milestone-gate 75/75 on the release
  artifact.
- Also ships the planning reconciliation deliverables:
  docs/reports/PLANNING-RECONCILIATION-2026-10-31.md and
  docs/reports/CONTRACT-CLAIMS-AUDIT-2026-11-09.md with content-contract
  tests (PR #9900, merge 562cce30).

### Operational / Release
- The three defects fixed here were found by the W2 acceptance canary and
  filed as issues #9897/#9898/#9899 (delivered by PRs #9904/#9905/#9906,
  merges 2058bda7/5dcb72f1/0f6239ea). Autonomous acceptance (the canary's
  item 3) remains NOT PROVEN; a canary re-run is a separate owner decision
  and is now engineering-unblocked by these fixes.
- Milestone #898. Activation states in this release, named explicitly:
  nothing in v1.00.32 is activated — the GSD autonomy fixes are dormant
  until a campaign runs, the compiled-root serving machinery remains merged
  but not activated (owner decision), and no scheduler state was activated.
  No release-gate or workflow-protection changes.
## v1.00.31 — 2026-09-25

Released 2026-09-25.

> v1.00.31: wave-delivery integrity — freeze the failure modes that let a wave
> look delivered when it was not, ship the guards that refuse them, prove the
> guards by injection, repair the one wave they caught, and release the result.

This campaign did not add agent features. It hardened the path by which a wave
is declared delivered, then used that hardened path to repair a wave the old
path had let through. W0 froze a 13-row failure-mode register (F1-F13,
sha256 `4ce067d6…`, artifacts/wave-delivery-integrity/v1.00.31-w0/failure-register.json)
with a red-first reproduction for the v1.00.30 W4 block. W1 enforced the
invocation contract; W2 made evidence identity digest-bound
(gsd-evidence-bind.rkt recomputes and compares at the exact head); W3 added
remote-backing preconditions; W4 corrected the delivery tool's API and approval
contract; W5 made artifact provenance deterministic; W6 rehearsed permanence by
injecting every registered failure mode.

The W6 rehearsal returns the exact verdict **PERMANENT** over 13 rows: all 13
injected defects refused, 0 failing, and the clean synthetic control accepted by
every guard (artifacts/wave-delivery-integrity/v1.00.31-w6/injection-matrix.json,
rehearsal head `50bdf7334…`, inputs digest `fb224a6f…`, 9 rehearsal inputs). The
permanence claim is bounded to that rehearsal: it is evidence that these 13
guards refuse these 13 defects, not a claim that no future defect can pass.

W7 then repaired the blocked v1.00.30 W4 wave through the hardened ladder and
delivered this release. The v1.00.30 W4 outcome is **DELIVERED**: implementation
squash-merged as `cc25b3663…` (PR #9752, 22/22 required checks green) after 12
independent review rounds (11 REQUEST_CHANGES, every finding fixed, final
APPROVED), evidence bound to the real merge SHA by binding publication
`5f4a80fcd…` (PR #9753, EMPTY_SHA publication diff, record-commit pure,
independent binding review APPROVED), and main run 36087264560 concluded
success so `governance` returned governed, `sync` returned synchronized and
`status` returned `delivered`; issue #9690 was closed as completed afterwards
(artifacts/wave-delivery-integrity/v1.00.31-w7/w4-recovery.json). The repair
also surfaced three post-squash defects in already-published state and one
main-CI teardown race, all fixed and proved by their own tests.

Six of the seven CI-strict release-preflight gates pass locally on the release
tree (artifacts/wave-delivery-integrity/v1.00.31-w7/release-preflight.json):
release notes, fmt canonicality, metrics lint, README status sync, the plain-tar
symlink audit and the bundle dry-run. The seventh, release readiness, is
**deferred, not passed** — it refuses to run on a campaign branch and requires
`.gate-evidence` records naming the release commit and version, so it runs on
clean main after this wave merges and before the tag. The annotated `v1.00.31`
tag is pushed only if all seven gates pass there, after a green main run, and
public assets, checksums and provenance are verified before the milestone closes.

Scheduler states for this release are explicit (milestone #896). Activated in
this release: the wave-delivery integrity guards and the delivery of the
repaired v1.00.30 W4 wave, and one runner fix with direct evidence impact — the
test runner now measures the tree it was launched from instead of silently
preferring a neighbouring `q/` checkout, so a local suite run can no longer
report a RUN-SUMMARY for a tree nobody asked about
(tests/test-runner-base-dir-resolution.rkt). Not activated in this release:
every CI scheduling and sharding lever — no shard-plan, queue, lane-promotion or
timeout change; the guarded compiled-root pilot stays scoped to the fast lanes
it was defined for; and no latency target is claimed, because none was measured
for this release.

### Wave-delivery integrity: PERMANENT over the frozen 13-row register; v1.00.30 W4 DELIVERED

### Fixes
- Test-runner base-dir resolution: a runner launched in any worktree of this
  monorepo silently resolved `base-dir` to the neighbouring `q/` clone instead
  of its own tree, so a local suite run collected and executed a different
  checkout and printed a RUN-SUMMARY naming that tree's version. The launch
  tree now wins; the `q`-shaped candidates remain only as a monorepo fallback
  (`scripts/run-tests/classify-metadata.rkt`,
  `tests/test-runner-base-dir-resolution.rkt`).
- A gate that could not fail: `tests/test-worker-security.rkt` ran its W2
  overlap-governance checks as module-body cases after the file's first
  `run-tests`, paired with a hand-rolled `current-check-handler` that was meant
  to exit non-zero. rackunit printed their FAILURE blocks, but the file exited 0
  and the runner — which treats a file as failed purely on a non-zero exit code
  — reported it PASSED. The W2 checks are now an ordinary `test-suite` run
  through `run-tests`, whose failure count drives the exit, and the W2 artifact
  paths are pinned to the frozen v1.00.29 campaign. Red-first proof that the
  gate can now fail:
  `artifacts/wave-delivery-integrity/v1.00.31-w7/raw/red-first-worker-security-w2.txt`.
- Version-coincidence defects surfaced by that fix, in both directions. A
  sweep pinned eight tests that derived FROZEN v1.00.29-campaign artifact paths
  from the live version; two further files, unchanged from main, had the mirror
  defect — a derived path/field that is really a frozen authoring identity (the
  shard-plan report's `wave`, which the committed example artifact pairs with
  its own `spec_reference`, and the v1.00.29 final-cohort directory, a frozen
  >=20-unique-head-SHA measurement this release did not reproduce). Both classes
  are correct on main only while the canonical version happens to be 1.00.29.

### Features
- Wave-delivery integrity register with a 13-row failure-mode freeze and a
  red-first reproduction of the blocked v1.00.30 W4 wave
  (artifacts/wave-delivery-integrity/v1.00.31-w0/).
- Invocation-contract enforcement over declared workflow/action commands
  (scripts/ci/invocation-contract.rkt), digest-bound evidence identity
  (scripts/gsd-evidence-bind.rkt), artifact-provenance determinism
  (scripts/ci/verify-artifact-provenance.rkt) and the corrected delivery-tool
  API/approval contract (scripts/gsd-delivery.py, extensions/gsd/).
- Adversarial permanence rehearsal: every registered failure mode is injected and
  must be refused, and a clean control must be accepted, so a guard cannot pass
  by refusing everything (artifacts/wave-delivery-integrity/v1.00.31-w6/).
- Delivery of the repaired v1.00.30 W4 guarded compiled-root activation through
  the full ladder, bound to its real merge SHA.

### Breaking / Behavior Changes
- None for users of the CLI or the library. Internal delivery governance is
  stricter: an evidence record whose digest, head binding, review artifact or
  operator authorization does not match the verified head is refused by type
  (`head-binding-mismatch`, `no-review-artifact`, `no-operator-authorization`)
  rather than being repaired automatically.

### Migration Notes
- No action required. Campaign maintainers get typed refusals instead of silent
  acceptance; release surfaces (version, README, metrics) are regenerated by the
  canonical generators only.

### Testing
- W6 rehearsal: 13/13 registered rows refused, 0 failing, clean synthetic control
  accepted (artifacts/wave-delivery-integrity/v1.00.31-w6/injection-matrix.json).
- W7 release bake: the declared verify chain on the release tree, plus six of the
  seven release-preflight gates (release notes, fmt canonicality, metrics lint,
  README status sync, tarball symlink audit, bundle dry-run). The seventh,
  release readiness, is deferred by design to clean main after the merge because
  it is branch-gated and consumes gate evidence that cannot exist before then
  (artifacts/wave-delivery-integrity/v1.00.31-w7/release-preflight.json).
- W4 repair: full local verify chain at the repaired head plus 22/22 required
  PR checks and a green main run before the governance gate
  (artifacts/ci-recovery/v1.00.30-w4/).

### Operational / Release
- Tag `v1.00.31` is annotated and pushed only after a green main CI run; public
  assets, checksums, manifest/provenance and the verify-public workflow are
  verified before milestone closure.
- The v1.00.30 W4 wave is closed as DELIVERED with its merge-SHA binding
  (artifacts/wave-delivery-integrity/v1.00.31-w7/w4-recovery.json); the
  coordinator-owned latency-regime fingerprint for the compiled-root pilot stays
  outstanding and is recorded as such rather than filled in.

## v1.00.29 — 2026-09-13

Released 2026-09-13.

> v1.00.29: proof-graph reduction — census the CI proof graph, remove only
> verified duplicate proof, and report the honest final verdict against the
> frozen contract.

The campaign instrumented the proof graph before touching it (W0 census with a
metric contract: artifacts/proof-graph/v1.00.29-w0/), then delivered verified
reductions behind fail-closed machinery: campaign-integrity hardening (W1),
delivery-verifier boundary extraction (W2), flake forensics (W3), systemic
prepared-env bytecode pinning (W4, BUG-0065), the provenance-safe proof-bundle
prototype (W5), prepared-environment expansion with nine-dimension identity at
restore (W6), selector governance with the bounded shadow design (W7), the
change-impact pilot CLOSED-SKIPPED with the governance gate honestly unmet (W8),
one exact-duplicate removed through fail-closed same-SHA reuse (W9, dup-01;
dup-04 disqualified as distinct_environment with both instances preserved), and
the final cohort with all 14 safety-gate rows decided (W10). The W10 decision
record (artifacts/ci-baseline/v1.00.29-final/decision.md) returned the exact
verdict **PARTIAL — SAFE REDUCTION DELIVERED**:

- duplicate proof ratio 2.49 % (477 s / 19,188 s frozen W0 window) against
  <= 10 % — pass; removal PROXY-labeled 1282.561 s
  (artifacts/ci-baseline/v1.00.29-final/decision.md)
- required PR CI p50 2558.0 s / p95 3023.0 s post-W4 against <= 360.0 s /
  <= 480.0 s — not achieved; the W4 prepared-env purge+identity expansion raised
  the CI wall by ~1623.0 s mean (+171.4 %), openly attributed
  (artifacts/ci-baseline/v1.00.29-final/decision.md)
- final cohort closed at 24 of 24 eligible unique PR head SHAs observed with zero
  exclusions and no failed runs (artifacts/ci-baseline/v1.00.29-final/cohort.json)
- prepared-env verified-restore window ratio pending-coordinator-fill at release
  time; carried prior-milestone baseline 24/24 = 100 %, mismatch path
  fail-closed test-verified (artifacts/ci-baseline/v1.00.29-final/decision.md)
- local L0/L1 latencies indicative-pass at sample sizes n=3/n=1 with p90 unknown
  (never 0); flake tax unknown with partial evidence (single retained run 0.00 %)
  (artifacts/ci-baseline/v1.00.29-final/decision.md)

All 14 safety-gate rows hold (artifacts/ci-baseline/v1.00.29-final/decision.md):
no distinct Racket-version, platform, strict-security, or release-specific proof
removed; proof reuse fail-closed with provenance and retention validation; the
selector never replaced a broad gate (W8 skipped-with-decision, W7 amendment
remains PROPOSED and unmerged); unknown metrics remain unknown.

Scheduler states for this release are explicit (milestone #894). Activated in
this release: prepared-environment verified restore with identity manifests
across six ci consumers (W4/W6), the q.proof-bundle/1 producer/consumer gate
behind the 15-step fail-closed validator (W5/W9), the duration-aware shard-plan
governance with starvation/tail checks (W10), and the selector governance doc
with the amendment left unmerged pending independent review (W7). Not activated:
any selector-based reduction of a required gate (W8 CLOSED-SKIPPED), nightly
suite execution when a same-SHA ci proof exists (W9 consumer ships fail-closed
with always-run fallback), and every performance lever still on the table per
the decision record (artifacts/ci-baseline/v1.00.29-final/decision.md).

### User-Visible Changes

- Prepared-environment restore is now verified at every ci lane that consumes it:
  a nine-dimension identity manifest is compared at restore time and any mismatch
  routes to a loud, counted cold rebuild — never silent acceptance
  (docs/reports/PREPARED-ENV-EXPANSION-v1.00.29.md).
- Nightly fast-suite runs skip re-execution only when a provenance-safe,
  same-SHA ci proof bundle validates at the consumer boundary; any invalid,
  stale, expired, or missing bundle falls back to running the suite, and every
  decision is recorded (docs/reports/DUPLICATE-PROOF-REDUCTION-v1.00.29.md).

### Features

- q.proof-bundle/1: canonical proof-bundle writer, a 15-step fail-closed
  consumer validator, and a CLI consumer gate with exit codes 0/3/4
  (scripts/proof-bundle/, docs/reports/PROOF-BUNDLE-PROTOTYPE-v1.00.29.md).
- Duration-aware shard-plan regeneration with starvation and tail-straddle
  checks plus a measurement mode (scripts/run-tests/shard-plan.rkt,
  docs/reports/PROOF-GRAPH-FINAL-v1.00.29.md).

### Bug Fixes

- BUG-0065: workspace bytecode is purged and verified on every CI path before
  tests run; prepared-env restore never trusts stale bytecode
  (docs/reports/PREPARED-ENV-BYTECODE-PINNING-v1.00.29.md).
- BUG-0064: campaign advance now requires bound merge-SHA evidence per wave;
  all eleven waves carry binding files
  (docs/reports/gsd-wave-evidence/6ae3ac5125fd82a7f22e5d7250c5fb25c506441ec928cbf148a85e1edb5c940f-w10.rktd).
- BUG-0066/BUG-0067/BUG-0068/BUG-0069/BUG-0070/BUG-0071/BUG-0072 fixed during
  this campaign (docs/reports/gsd-wave-evidence/v1.00.29-w1.rktd and the
  campaign's standalone bugfix PRs).

### Breaking / Behavior Changes

- None. No public API or CLI surface changed in this release.

### Migration Notes

- None required. CI lanes gain the purge and identity steps transparently;
  scheduled lanes keep their unconditional fallback paths.

### Testing

- Frozen fast chain green at the release tree (1190 files); cohort artifact
  guards extended to 143 checks; proof-bundle threat-model suite at the consumer
  boundary (corruption canaries force fallback, never a green skip)
  (docs/reports/gsd-wave-validation/v1.00.29-w10.rktd).

### Operational / Release

- The selector strategy amendment remains PROPOSED and unmerged by design; the
  W8 pilot was CLOSED-SKIPPED with the gate state recorded verbatim
  (docs/reports/SELECTOR-SHADOW-COHORT-v1.00.29.md).
- CI wall-time increase from the W4 integrity expansion is recorded as a
  known, attributed regression against the performance goals — not hidden
  (artifacts/ci-baseline/v1.00.29-final/cohort.json).

## v1.00.28 — 2026-09-09

Released 2026-09-09.

> v1.00.28: test workload reduction — measure the CI test workload, cut it, and
> report the honest final verdict against the fixed targets.

The campaign instrumented the workload before touching it: per-file census
(docs/reports/TEST-WORK-MASS-v1.00.28.md) with a drift guard plus per-suite
runner timings, shipped behind governance tests. The wait audit, the
fixture-amplification experiment, the fast-integration review, and the
consolidation program then cut real work. The W8 measured rows, each bound
to the decision record (artifacts/ci-baseline/v1.00.28-final/decision.md),
returned the exact verdict **PARTIAL WORKLOAD REDUCTION; FINAL TARGET NOT ACHIEVED**:

- fast p50 282.5 s / p95 294.95 s against <= 115.0 s / <= 135.0 s — not achieved (artifacts/ci-baseline/v1.00.28-final/decision.md)
- PR CI p50 820.5 s / p95 850.3 s against <= 588.0 s / <= 735.0 s — not achieved (artifacts/ci-baseline/v1.00.28-final/decision.md)
- security runner p50 709.0 s against <= 240.0 s — not achieved (artifacts/ci-baseline/v1.00.28-final/decision.md)
- workflows runner p50 715.5 s against <= 220.0 s — not achieved (artifacts/ci-baseline/v1.00.28-final/decision.md)
- Class A fast-suite work-mass delta -5.37 % W0→W7 — pass (artifacts/ci-baseline/v1.00.28-final/decision.md)
- prepared-env verified-restore rate 100.0 % against >= 95.0 % — pass (artifacts/ci-baseline/v1.00.28-final/decision.md)
- The W8 cohort (artifacts/ci-baseline/v1.00.28-final/decision.md) closed at
  8 of 20 eligible SHAs observed; the shortfall is recorded in the decision,
  not silently widened.

Scheduler savings are never reported as work-mass reduction
(artifacts/ci-baseline/v1.00.28-final/decision.md), and work-mass reduction is
never reported as hosted PR latency reduction without the hosted measurement
(artifacts/ci-baseline/v1.00.28-final/decision.md).

Scheduler states for this release are explicit (milestone #893). Activated in
this release: the grouped-lane production gate with fail-closed eligibility and
the census measurement tooling, both shipped behind governance tests
(scripts/run-tests/grouped-config.rkt, docs/reports/TEST-WORK-MASS-v1.00.28.md).
Not activated in this release: every sharding or scheduling lever named by the
decision — shard fan-out, prepared-env cache reuse, tail-shard rebalancing,
moving slow required gates off the mergeable critical path, and
security/workflows suite sharding — each requires a separate reviewed decision,
and a timing miss alone implies no queue rollback
(artifacts/ci-baseline/v1.00.28-final/decision.md).

### Test workload reduction: PARTIAL WORKLOAD REDUCTION; FINAL TARGET NOT ACHIEVED

### Features
- Two-part test-workload census (docs/reports/TEST-WORK-MASS-v1.00.28.md)
  with a drift guard and per-suite runner timings, pinned by governance tests.
- Grouped-lane production gating with fail-closed eligibility, parity proofs,
  and group-safe share reporting
  (docs/reports/GROUPED-PRODUCTION-CHARACTERIZATION-v1.00.28.md).
- Release-notes lint binds release entries to the recorded campaign verdict,
  per-claim artifact links, and fixed-contract thresholds
  (scripts/lint-release-notes.rkt, tests/test-lint-release-notes.rkt).

### Breaking / Behavior Changes
- None. Test infrastructure and measurement tooling changed; product and CLI
  behavior is unchanged.

### Migration Notes
- No action required. Test authors keep the existing inventory files; grouped
  eligibility decides fail-closed and names the blocking reason.

### Testing
- Wait audit, fixture-amplification experiment, fast-integration review,
  grouped characterization, consolidation adequacy, and local TDD latency
  review checksummed under docs/reports/
  (docs/reports/TEST-WAIT-AUDIT-v1.00.28.md,
  docs/reports/TEST-FIXTURE-AMPLIFICATION-v1.00.28.md,
  docs/reports/TEST-FAST-INTEGRATION-REVIEW-v1.00.28.md,
  docs/reports/GROUPED-PRODUCTION-CHARACTERIZATION-v1.00.28.md,
  docs/reports/TEST-CONSOLIDATION-v1.00.28.md,
  docs/reports/LOCAL-TDD-LATENCY-v1.00.28.md).
- The W8 cohort artifacts and per-row decision are checksummed at the observed
  values above (artifacts/ci-baseline/v1.00.28-final/decision.md).

### Operational / Release
- Series-completion record binds the W0–W8 artifacts, decisions, and the final
  verdict (docs/reports/SERIES-COMPLETION-v1.00.28.md).
- Integrated gates green at the release SHA; readiness (`--strict --context
  tag-publish`) runs post-merge at the merge SHA per the coordinator contract.

## v1.00.27 — 2026-09-08

Released 2026-09-08.

> v1.00.27: gate ownership and the honest final measurement — the series' last milestone.
The gate-ownership matrix was extended and audited: every test family carries the
eight-column ownership row with drift enforcement, and the W2 overlap review
classified all 80 `platform/fast` and `security/fast` intersect rows as
intentional overlap (kept with an explicit rationale; zero exact duplicates
found, zero rows removed), with the review artifact checksummed and pinned by
governance tests. The final-claim cohort then measured the series' speed levers
on 20 new SHAs and returned an honest per-row verdict: **target not achieved** —
six of the seven fixed §8 rows miss; the prepared-environment row passes. Fast
lane p50 267.5 s / p95 285.95 s against ≤ 115 s / ≤ 135 s; PR end-to-end
p50 1043.5 s / p95 1175.65 s against ≤ 588 s / ≤ 735 s; security-runner
p50 685.5 s against ≤ 240 s; workflows-runner p50 695.5 s against ≤ 220 s;
prepared-environment verified restores 24/24 (100.0 %) against ≥ 95 %. The 2×
claim is therefore **not published**; no target
was revised, no lever was activated (batch remains the default scheduler, and
main already is the rollback state), and the evidence is preserved and
checksummed. The full series record — all five milestone releases with their
tags and merge SHAs, lane states with rollback commands, re-tiering and
overlap-review evidence — lives in
`docs/reports/SERIES-COMPLETION-v1.00.23-v1.00.27.md`, bound to
`artifacts/ci-baseline/v1.00.27-c3/SHA256SUMS`. Milestone #892.

### Features

- Gate-ownership matrix extension (W0/W1): the generated ownership matrix now covers the full tier semantics with a naming-of-record section in `docs/TDD-TEST-STRATEGY-PLAN.md`; regeneration checks exit 0 with zero orphan behavior IDs, zero duplicates, and zero missing destinations.
- Overlap review with checksummed classification (W2): every `platform/fast` and `security/fast` intersect test (80 rows) was classified by module path, metadata contract, and execution context; verdict **80 kept / 0 removed** — no test is byte-identical across tiers (fast runs the prepared shard, platform and security run cold full-install contexts, security under `STRICT_TEST_RUNNER` with the required blocking gate). Bound by `artifacts/tier-ownership/v1.00.27-w2/overlap-review.json` + `SHA256SUMS` and pinned by the W2 governance suites (`tests/test-run-tests-profiles.rkt`, `tests/test-worker-security.rkt`).
- Final-claim cohort verdict (W5): `target not achieved` on six of seven fixed §8 rows measured on 20 new SHAs — fast p50 267.5 s / p95 285.95 s, PR end-to-end p50 1043.5 s / p95 1175.65 s, security-runner p50 685.5 s, workflows-runner p50 695.5 s, each above its fixed target — while prepared-env verified restores pass at 24/24 (100.0 %) — recorded in the W5 evidence record and bound to the C3 artifacts; queue, LPT, security-queue, and four-workers remain unactivated with the one-command per-lever rollback retained from the v1.00.23 foundation (`gh api -X DELETE repos/coinerd/q/actions/variables/TEST_RUNNER_SCHEDULER` pattern).
- Grouped-in-process explicit escalation (W5): characterization arms can run grouped in-process via the documented explicit escalation, deliberately bypassing per-area policy and pinned by the grouped-characterization suite.
- Series-completion record (W6): `docs/reports/SERIES-COMPLETION-v1.00.23-v1.00.27.md` — the roadmap §11 ledger binding all five milestones, lane states with rollback commands, re-tiered-destination and removed-overlap evidence, and the final not-achieved verdict.

### Breaking / Behavior Changes

- None for the product. No scheduling lever was activated anywhere in the series (batch stays the default), the required-check set is unchanged, and grouped mode remains opt-in characterization-only.

### Migration Notes

- No migration required. Operators auditing the series should consult the series-completion record for the per-lever rollback commands and the per-row miss numbers; CI consumers are unaffected.

### Operational / Release

- All series scheduling levers remain **not activated** on main: queue, within-shard LPT, security-queue, and four-workers were gated on the final-claim cohort and stay disabled; batch remains the default scheduler, so main already is the rollback state.
- The one-command per-lever rollback is retained unchanged from the v1.00.23 foundation (for example `gh api -X DELETE repos/coinerd/q/actions/variables/TEST_RUNNER_SCHEDULER`); the v1.00.26 CI-topology rollback rehearsal remains documented and checksummed in `docs/reports/CI-TOPOLOGY-v1.00.26.md`.
- The tag `v1.00.27` is placed at the exact squash-merge SHA of the delivery PR, the release ships from the tag-publish environment with the tarball SHA-256 manifest verified, and all cohort/guard evidence is bound by `artifacts/ci-baseline/v1.00.27-c3/SHA256SUMS` (`sha256sum -c` = 5/5 OK).
- The series record `docs/reports/SERIES-COMPLETION-v1.00.23-v1.00.27.md` binds all five milestones with their tags and merge SHAs.

### Testing

- Ownership and overlap: gate-ownership-map regeneration checks green across the series; the W2 overlap-review governance suites are green and the w2 artifact checksum verifies (`sha256sum -c artifacts/tier-ownership/v1.00.27-w2/SHA256SUMS` → OK); the C3 manifest verifies 5/5 at this bake.
- Final-claim honesty: the cohort verdict regenerates byte-for-byte from the C3 artifacts; per-wave evidence trios (`docs/reports/gsd-wave-{evidence,reviews,validation}/v1.00.27-w*.rktd`) bind every wave to its implementation SHA; the release-entry contract test (`tests/test-release-entry-current.rkt`) binds CHANGELOG, `util/version.rkt`, `info.rkt`, and the README badge to the canonical version.

## v1.00.26 — 2026-09-07

Released 2026-09-07.

> v1.00.26: CI critical-path topology — the required-check graph was restructured so
a PR's tests no longer wait on heavyweight governance work, while every scheduling
lever was measured and honestly held. W1 split `lint` into a lightweight
governance/YAML-only job that stays required plus a new required `lint-quality` job,
cutting the measured critical path by about 65 s at the same SHA. W2 moved the
prepared-environment `fast-env` setup to start after the lightweight lint and run
concurrently with `lint-quality`. W3 relocated the shard-plan report out of the
required mergeable path into post-workflow telemetry, measured 289 s earlier.
W4 measured the workflow-shard queue scheduler and held it (batch stays the default);
W5's four-worker scale-up stayed held behind its isolation proof; W6's end-to-end
C2 cohort recorded `target unachieved` with targets unrevised. Every required check
remained required throughout, the rehearsed rollback procedure is documented and
checksummed, and the full per-wave topology record lives in
`docs/reports/CI-TOPOLOGY-v1.00.26.md`. Milestone #891.

### Features

- Lightweight lint split (W1): `lint` is reduced to governance/YAML-only checks and stays required; the heavyweight `lint-quality` job is a new separate required check, introduced atomically in the workflow and `scripts/required-pr-checks.policy` with no fail-open window; all job-set pins across the repository were updated, and the fail-closed §7.1 contract suite (31 checks in `tests/test-ci-runtime-contract.rkt`) protects the split.
- Fast-environment concurrency edge (W2): the `fast-env` prepared-environment setup job now starts as soon as the lightweight `lint` completes and runs concurrently with `lint-quality` (`needs: [lint]`), with the DAG checkpoint pinning the explicit edge and the prepare/setup action digests.
- Shard-plan telemetry relocation (W3): the `shard-plan-report` job moved out of `ci.yml`'s required mergeable path into the new scheduled `shard-plan-telemetry.yml` workflow (`workflow_run` on CI completion, checkout pinned to the triggering run's head SHA), removing a 286 s job from the mergeable critical path (measured delta 289 s earlier).
- Required-check graph characterization (W0): a checksummed graph snapshot and same-SHA timing baseline at PR #9606 head, with fail-closed tests pinning the required-check set so any protection drift is a red CI run.
- End-to-end PR cohort tooling (W6): `pr-elapsed` mode in `scripts/run-tests/cohort-report.rkt` measures first-required-check-start to last-required-check-completion wall time per merged PR head SHA; the C2 cohort on 20 unique merged PR SHAs recorded p50 935 s / p95 957.5 s against the ≤ 588 s / ≤ 735 s targets — verdict `target unachieved`, recorded with full attempt honesty (exclusions 0, duplicates/re-runs recorded) and the named next lever (warm-cache at first-check start), with targets never revised.
- CI topology report (`docs/reports/CI-TOPOLOGY-v1.00.26.md`): the per-wave change record, DAG timing checkpoints, held items with observed numbers, and the rehearsed rollback procedure with checksummed dry-run evidence.

### Breaking / Behavior Changes

- None for the product. CI behavior changed only in scheduling structure: jobs were split and re-parented, but the required-check set was never narrowed (the new `lint-quality` requirement was added before or with every reduction), the product test suites and their commands are unchanged, and `TEST_RUNNER_SCHEDULER` remains unset everywhere (batch stays the default scheduler).

### Migration Notes

- No user migration is required. CI consumers and fork operators should note: `lint` now runs only governance/YAML checks, heavyweight lint work moved to the new required `lint-quality` job, and branch protection must require `lint-quality` exactly as `scripts/required-pr-checks.policy` pins it; the policy file is the machine-readable source of truth and the §7.1 tests fail closed on drift.

### Testing

- Fail-closed topology contracts: §7.1 suite (31 checks) pins the lint split, the required-check policy, and the fail-closed behavior on any mismatch; W2 pins the explicit `fast-env` edge and action digests; W3 pins the telemetry relocation and same-SHA checkout contract; W0 pins the required-check graph snapshot; the release-entry contract test (`tests/test-release-entry-current.rkt`) binds CHANGELOG, `util/version.rkt`, `info.rkt`, and the README badge to the canonical version.
- Measured decisions, not assumptions: the workflow-shard scheduler A/B compared batch (n=5 runs, p50 637 s / 610 s per shard) against queue (n=2, p50 692.5 s / 761.5 s) with the same-SHA local equivalence check (29 files, verdicts and JSON shape byte-equal) before holding; the C2 cohort regenerates byte-identically under `cohort-report.rkt --check` and its four artifacts are bound byte-for-byte by `artifacts/ci-topology/v1.00.26-c2/SHA256SUMS`.

### Operational / Release

- Held with observed numbers: workflow-shard queue scheduling is **not activated** — queue p50s exceeded batch p50s on both shards (+8.7% / +24.8%) with only n=2 queue samples from a single contention-confounded window and no reliable p95, so the measured `--jobs 2` sharding keeps batch (W4). The four-worker scale-up is **not activated** (W5 guarded hold: zero-contamination stress proof not cleared; workflows shards remain two workers on batch). End-to-end PR elapsed is **target unachieved** (p50 935 s vs ≤ 588 s; p95 957.5 s vs ≤ 735 s, on all 20 unique merged PR SHAs) — recorded honestly, no target revised, and the named next lever (mounting the verified warm-restore cache at first-check start) is queued for a separate reviewed decision in v1.00.27. No 2× or any speedup claim is made for the held levers; the only measured critical-path improvements claimed are the W1 lint split (~65 s at same SHA) and the W3 telemetry relocation (289 s earlier).
- Rollback rehearsal: the procedure to revert this topology is documented in the topology report — remove the newly added protection requirement first (`lint-quality`), restore the workflow/policy state second, with `lint` required throughout — and the rehearsal evidence is checksummed per wave (`artifacts/ci-topology/v1.00.26-w{0,1,2,3,4}/SHA256SUMS`) plus the integrated C2 binding (`artifacts/ci-topology/v1.00.26-c2/SHA256SUMS`).
- Release gating: baked from a clean clone at the merge SHA with `release-preflight` strict mode; the annotated release tag is created at the merge SHA, and every required check was verified still required after publication.

## v1.00.25 — 2026-09-06

Released 2026-09-06.

> v1.00.25: work-conserving activation — the milestone closes with every
scheduler lane explicitly reported. Cohort C1 closed at overall-verdict `hold`
(zero recorded shadow attempts on all three queue configurations), so the
fast-lane queue, fast-lane LPT ordering, and security-queue promotions were
**not activated**; W2–W4 each recorded the honest hold with guard tests that
pin the batch/fifo defaults. W5 integrated prepared-environment restore
evidence (15/15 verified restores, rate 1.0 ≥ 95%, zero fallbacks) with the
activation decision explicitly reserved. W6's post-promotion cohort C2 on
20 new SHAs returned **`target unachieved`** (p50 253.5 s vs ≤ 115 s; p95
276.0 s vs ≤ 135 s); a timing miss alone implies no queue rollback, and the
next lever is recorded for a separate reviewed decision. Milestone #890.
Per-lane activation states with every claim bound to checksummed evidence:
`docs/reports/TEST-SCHEDULER-ACTIVATION-v1.00.25.md`.

### Features

- Prepared-environment restore evidence integration (W5): the `prepared-env-report` job aggregates per-restore outcomes (verified | rebuilt | fallback with named causes), gates CI on the ≥ 95 % verified-restore rate, and records a warm observation window of 15/15 verified restores (rate 1.0, restore times 338–635 ms); fresh setup+execution remeasures (5 samples, 249.578–275.619 s) replace historical comparison figures, which are cited as history only.
- Post-promotion cohort C2 evidence (W6): 20 new eligible PR head SHAs measured on the required CI lane itself (no shadow duplication), full attempt honesty (20 attempts, 20 successes, 0 failures/cancellations/reruns, 8 named exclusions), machine-checked by the cohort-report post-promotion gate; verdict `target unachieved` is recorded with the named next lever, never a revised target.
- Cohort decision artifacts (W1): paired shadow cohort C1 closed at overall-verdict `hold` with the real fast/batch/fifo baseline (20 samples, p50 228.5815 s / p95 235.9965 s) and named tool-computed incompleteness reasons for all three queue lanes; no target was revised.
- New activation-states report (`docs/reports/TEST-SCHEDULER-ACTIVATION-v1.00.25.md`) stating, per lane, `activated (evidence link)` or `not activated (named reason)`, with every claim linked to its C1/C2/decision artifact by checksum.

### Breaking / Behavior Changes

- None. No scheduler or ordering lever changed in this milestone: `TEST_RUNNER_SCHEDULER` was never set (batch stays the required-lane default), `FAST_SHARD_ORDERING` was never added (fifo stays the default ordering), and the security lane keeps its pinned single `--suite security` run. Permission, isolation, and sandbox semantics are unchanged by construction.

### Migration Notes

- No migration is required. Nothing was activated, so there is no rollback to exercise: main already is the rollback state, and the one-command batch rollback contract (`gh api -X DELETE repos/coinerd/q/actions/TEST_RUNNER_SCHEDULER` style levers) remains documented for any future promoting decision. Prepared-environment reporting is observational and does not change any CLI surface.

### Testing

- Hold pins make any silent future activation a red CI run: W2 pins the required fast shard's strict command line verbatim and proves `parse-args` returns batch with the variable unset, set to queue, and set to batch; W3 adds eight pins covering the unset ordering default, manual `--ordering` override seams, and distinct named fallback reasons (missing/stale/malformed/wrong-inventory evidence) with byte-identical consecutive shard-plan digests; W4 pins the security lane's workflow block and scheduler-token absence across all lanes.
- Cohort tooling verifies sample counts, configuration match, inventory equality, `SHA256SUMS` binding, and post-promotion linkage (`pr → head SHA → Actions run → successful test shards`) before accepting any comparison; the C1/C2 reports regenerate byte-identically under `cohort-report.rkt --check`.
- The release-entry contract test (`tests/test-release-entry-current.rkt`) binds CHANGELOG, `util/version.rkt`, and the README badge to the same version and to the activation report's per-lane states.

### Operational / Release

- Not activated states remain explicit: work-conserving queue scheduling is **not activated** for fast lanes (W2 hold) or security lanes (W4 hold, gate unevaluable with zero paired samples), within-shard LPT ordering is **not activated** for fast lanes (W3 hold, no predicted improvement over round-robin), security-LPT and grouped-mode broad activation and tier-overlap scheduling remain not activated and withheld, prepared-environment activation is **reserved** for a later reviewed decision despite the passing ≥ 95 % evidence, and no 2× performance claim is made; shadow execution remains non-required. The C2 fast-execution target was missed out of sample (p50 253.5 s vs ≤ 115 s, p95 276.0 s vs ≤ 135 s); the named next lever — trimming batch shard fan-out and reusing the prepared-environment cache, then re-running the cohort on new SHAs — is queued for a separate reviewed decision (candidate for the reserved v1.00.26/v1.00.27 series), with no target revised inside this milestone.

## v1.00.24 — 2026-09-05

Released 2026-09-05.

### Features

- Test-design hotspot remediation integrated across waves W1–W7 and baked as one release: deterministic retry semantics behind a test-scoped sleep-scale seam with a bounded real-timer L4 canary; deterministic GSD wave timeout semantics behind an injected clock/wait seam with a bounded real-clock L4 canary; hermetic fixture-root classifier/shard discovery via the `collect-test-files` `#:root` seam with an invariant-only repository-scale L4 smoke; private copy-on-test session/Git/worktree fixture templates with concurrent-contamination stress coverage; and grouped/subprocess equivalence characterization with named machine-readable fallback telemetry.
- New W8 integrated bake report (`docs/reports/TEST-DESIGN-HOTSPOT-BAKE-v1.00.24.md`) consolidating all seven checksummed benchmark manifests with command, source, sample counts, digests, failures/timeouts, destination, and honest per-family verdicts.

### Breaking / Behavior Changes

- None. Production defaults are unchanged: `current-auto-retry-sleep-scale` remains 1.0, the GSD timeout grace remains two real seconds, batch remains the default scheduler, and no test-selection or CI lane behavior changed.

### Migration Notes

- No migration is required. All new seams are test-scoped parameters; grouped-mode and queue/LPT findings are characterization only and no activation is required or recommended by this release.

### Testing

- Ownership regeneration passes byte-identically: 19 behavior rows, 0 orphan IDs, 0 duplicate IDs, 0 missing destinations; four re-tiered behaviors each retain an executable required/L4 destination.
- Five of six hotspot benchmark manifests reproduce byte-identically under `--check`; `w3-gsd-timeout-after.json` was regenerated during the W8 integrated preflight with the current stats-precomputing collector (its `SHA256SUMS` entry updated to match) and all six `--check` runs plus `SHA256SUMS` verification pass at the delivered tree; the W0-declared before-baseline was never delivered, so every before/after comparison is honestly labeled incomparable and no performance ratio is claimed.
- Focused W8 drills pass: minimal CWD probe from a foreign CWD + real audit-script CWD canary, deterministic retry + bounded real-timer canary, deterministic GSD timeout/cancel/cleanup + real timeout canary, fixture-root classifier/shard checks + live repository discovery smoke, concurrent private session/Git/worktree contamination stress, grouped/subprocess equivalence with all named fallback cases, and old/new JSON compatibility with truthful effective-mode counters.

### Operational / Release

- Queue was exercised only as a compatibility drill and remains non-default; grouped-mode broad activation and any 2× performance claim remain withheld. The v1.00.16 fast-gate halving verdict (MISSED, 1.2848×) stands unchanged; v1.00.24 makes no new timing target claim.

## v1.00.23 — 2026-08-31

Released 2026-08-31.

### Features

- Added reproducible canonical C0 cohort evidence with 20 validated CI pull-request head SHAs and byte-identical report regeneration.
- Preserved batch as the default scheduler; queue and shadow execution remain explicit and non-required.

### Breaking / Behavior Changes

- None. Batch remains the default scheduler and queue is opt-in only.

### Migration Notes

- No migration is required. Existing invocations retain batch behavior.

### Testing

- Canonical C0 contains 20 successful CI pull-request head SHAs with complete fast-lane and metadata artifacts; cohort report regeneration passes byte-identically.
- CI, governance, release dry-run, and focused scheduler/cohort checks passed.

### Operational / Release

- Shadow scheduling remains non-required and no 2x performance claim is made. Full local fast-suite timeout remains documented as an inconclusive local gate.

## v1.00.22 — 2026-08-30

Released 2026-08-30.

> v1.00.22: GSD surface-hygiene & tooling follow-ups — canonical plan
> format enforced at `/go` (BUG-0023 residual), single authoritative
> wave-doc Status line (BUG-0050), `/reload` bytecode purge + in-process
> recovery (BUG-0047), standalone plan validator (BUG-0048), changelog
> `BUG-XXXX` resolution against the bug registry (BUG-0049), and
> release-wave completion requiring a verified GitHub Release object
> (BUG-0051). Campaign acceptance evidence:
> `docs/reports/GSD-SURFACE-TOOLING-BAKE-v1.00.22.md`.

### Features

- **BUG-0023 (residual) — `/go` rejects inline-only plans with a named
  canonical-format error.** An inline `## Wave N` plan (no index rows) is
  rejected at `/go` with a named diagnostic naming the canonical index
  grammar; the canonical plan loads silently. `test-gsd-planning.rkt` 95/95.
- **BUG-0050 — single authoritative wave-doc Status line.** Wave docs now
  carry exactly one machine `Status:` header; the body template line is
  stripped on write, a body-vs-header divergence is detected by the
  consistency checker, and a duplicate-status lint flags stray copies.
  44 affected historical wave docs were sanitized in-campaign.
- **BUG-0047 — `/reload` recovers from stale extension bytecode.** The
  reload path purges stale `compiled/` directories (wide purge-retry) and
  reloads extensions in fresh namespaces in-process, with honest per-name
  failure reporting (never "n extensions reloaded" while broken).
- **BUG-0048 — standalone plan validator.** `scripts/validate-plan.rkt`
  runs the exact `/go` plan-validation kernel from the CLI: exits 0 with
  "plan is /go-ready", names every error/warning, and shares one kernel
  with `/go` (no drift between authoring and execution checks).
- **BUG-0049 — changelog `BUG-XXXX` references resolved against the bug
  registry.** `lint-release-notes` resolves every `BUG-XXXX` in the
  CHANGELOG against `.planning/bugs/INDEX.md`: unknown IDs and
  status/severity contradictions are named errors, so a scrambled
  drill→bug mapping can no longer ship silently.
- **BUG-0051 — release-wave completion requires a verified GitHub Release
  object.** Wave completion for a release wave now gates DONE on an
  external `releases/tags/<version>` check (release-view command + adapter
  `find-release-by-tag`): a missing/draft Release fails completion with
  "release not verified: …", closing the v1.00.2x false-completion class.

### Breaking / Behavior Changes

- `/go` rejects inline-only plans (BUG-0023 residual enforcement); a plan
  with inline `## Wave N` sections and no index rows must be converted to
  the canonical index format first.

### Migration Notes

- Wave docs with a stale second `Status:` line are auto-sanitized by
  `write-wave-doc!`; the consistency checker flags any that remain.

### Testing

- Pin tests flipped in-campaign: `test-gsd-plan-format-characterization.rkt`
  (22), `test-inline-format-deprecation.rkt` (8),
  `test-single-wave-doc-status.rkt`, `test-reload-bytecode-recovery.rkt`,
  `test-standalone-plan-validator.rkt`, `test-changelog-bug-ref-lint.rkt`,
  and `test-wave-completion-release-verification.rkt` (4) all green.
- Full fast suite run per-wave; the campaign's remaining reds at mid-campaign
  were the not-yet-flipped W6/W7 pins (red-by-design) plus known cold-cache
  flakes — each re-ran green solo.

### Operational / Release

- Version stamped `1.00.22`; PR #9544 merged; tag `v1.00.22`;
  GitHub Release published (assets: `q-1.00.22.tar.gz` +
  `release-manifest.json`). Milestone #867 closed (8/8 waves).

## v1.00.21 — 2026-08-27

Released 2026-08-27.

> v1.00.21: GSD observability + release-race hardening — campaign
> cost/budget tracking (BUG-0039), notification sinks (BUG-0040),
> wave-doc lint at `/go` (BUG-0041), go-orchestrator decomposition
> (BUG-0042), TUI error surface (BUG-0043), configurable stall
> thresholds (BUG-0044), idempotent release publish (BUG-0045).
> Campaign acceptance evidence:
> `docs/reports/GSD-OBSERVABILITY-BAKE-v1.00.21.md`.

### Features

- **BUG-0044 — stall-watchdog thresholds are runtime-configurable.**
  `gsd.watchdog.soft-limit`, `hard-limit`, `window`, `abs-backstop` in
  the settings file re-tune the watchdog with no source edits; the
  startup log emits the effective values (and their source) once per
  wave; invalid values fall back to defaults (8/15/30/300), never crash.
- **BUG-0043 — stall/error text renders in the transcript error
  surface.** An injected stall kill produces exactly one `[SYS]
  [ERROR]` transcript entry via a typed system-error event; the message
  (prompt) surface stays clean; done-class outcomes are unaffected.
- **BUG-0045 — release pipeline race hardened, publish idempotent.**
  `release.yml` gains a concurrency group keyed on the tag ref; the
  publish path re-verifies assets before declaring success and no-ops
  on an already-published tag (verified no-op success instead of 422 +
  untagged draft residue).
- **BUG-0041 — wave docs linted at `/go` entry.** Missing
  Files/Verify/Done sections (and non-canonical status headers) are
  named violations; the verdict is stored as durable campaign evidence
  and carried into the executor prompt; lint is advisory and never
  blocks execution.
- **BUG-0039 — campaign cost tracking + budget ceiling.** Usage
  metadata lands in attempt/wave/campaign records (`usage-missing` when
  absent, never zeros); `gsd.campaign.max-cost` (settings key) pauses
  the campaign durably with a named reason; raising the ceiling resumes
  cleanly.
- **BUG-0040 — campaign notification sinks.** Opt-in sinks resolved
  from settings emit campaign id, wave index, kind, reason, and spend
  on wave-done/budget-pause/terminal transitions; a raising sink never
  fails a transition; a misconfigured webhook warns once and is
  skipped; silent by default outside tmux.
- **BUG-0042 — go-orchestrator decomposed.** 2566→1460 lines and
  91→23 top-level defines: stall-policy, infra-retry-policy,
  freshness, attempt-artifacts, and campaign-budgets extracted into
  their own modules; a baseline fixture + contract suite pin the file
  under target (≤ 1500 lines).

### Breaking / Behavior Changes

- Stall thresholds are now read from settings (defaults unchanged:
  8/15/30/300); editing source constants is no longer the tuning path.
- `/go` records a wave-doc lint verdict in the campaign record and the
  executor prompt.
- A duplicate release run on an already-published tag now exits as a
  verified no-op success instead of failing with 422.

### Migration Notes

- No config changes required. Optional new keys: `gsd.watchdog.*`
  thresholds, `gsd.campaign.max-cost`, notification sink opt-ins.
  Operators who tuned the watchdog by editing source should move to the
  settings keys.

### Testing

- New suites: `test-stall-threshold-config.rkt` (12 tests),
  `test-outcome-error-surface.rkt` (7), `test-release-workflow-contract.rkt`
  (silent contract runner, exit 0), `test-wave-doc-lint.rkt` (9),
  `test-campaign-cost-tracking.rkt` (4), `test-campaign-notifier.rkt`
  (10); characterization suites across the decomposition stayed green;
  fast suite fully green at the bake base (1147 files / 16615 tests at
  the W6 checkpoint).

### Operational / Release

- Tag `v1.00.21` (annotated); artifacts via `release-core.yml` (tarball
  + manifest); first release through the concurrency-grouped,
  idempotent-publish pipeline it ships. Bugs INDEX: BUG-0039…BUG-0045
  → fixed-in v1.00.21. After merge, restart q before any further `/go`
  (v1.00.19 freshness guard).

## v1.00.20 — 2026-08-26

Released 2026-08-26.

> v1.00.20: GSD workflow reliability bake — seven campaign acceptance
> gates demonstrated live (BUG-0033…BUG-0038), then shipped. The wave-7
> integration bake proved each fix end-to-end on a real campaign and
> recorded its evidence in `docs/reports/GSD-WORKFLOW-RELIABILITY-BAKE-v1.00.20.md`.

### Features

- **BUG-0033 — exploration budgets do not kill legitimate wide reads.**
  The exploration loop detector is repetition-shaped (identical
  tool-call pairs), not read-count-shaped; a wave whose executor
  legitimately reads >70 distinct files completes without watchdog
  death (drill (a) of the v1.00.20 bake report).
- **BUG-0034 — repetition loops trip detection and auto-resume.** An
  injected identical-call loop trips the steering detector AND the
  campaign auto-resumes via infra-retry once the attempt context is
  re-fed (drill (b)); `test-gsd-campaign-infra-retry.rkt` 25/25.
- **BUG-0035 — plan/wave divergence warns before work starts.** A
  doctored `PLAN.md`/wave-doc mismatch warns at `/go` and `/gsd`
  (drill (c)); `test-gsd-plan-diff.rkt` 2/2.
- **BUG-0036 — stale writers cannot revert tracked files.** A process
  running an older loaded version refuses a tracked-file write and its
  denial names the PID to exit (drill (d));
  `test-session-hygiene-characterization.rkt` 13/13.
- **BUG-0037 — killed campaigns reconcile at /reset.** An orphaned
  killed-campaign record reconciles at `/reset`; listing shows it and
  explicit prune removes it (drill (e)); campaign lifecycle/repository
  suites green.
- **BUG-0038 — divergence surface is advisory and cheap.** Deprecation
  pins in status suites flipped to the v1.00.20 surface (W6), so
  `/gsd` status stays advisory, not fatal.

### Fixed

- Release prep: `q-version` + `info.rkt` bumped to 1.00.20 via
  `scripts/sync-version.rkt --write`; version literals purged from
  tests; README metrics re-synced (`metrics --sync-all`).

### Removed

- (none)

### Deprecated

- (none)

### Breaking / Behavior Changes

- The mutation-stall watchdog is repetition-shaped (identical
  tool-call signatures), not read-count-shaped: wide read-only
  exploration is never killed by count alone (the absolute backstop
  fires only on signature-cycling windows). Watchdog kills classify
  as retryable infrastructure failures — campaigns auto-resume with
  prior-attempt context instead of halting.
- `/go` and `/gsd` surface plan/wave status divergence as named
  warnings (advisory only, never blocking) with documented
  precedence: wave-doc header wins for progress statuses, the PLAN
  row wins only for `[DEFERRED]`.
- A process whose loaded build predates the checkout refuses
  tracked-file writes (staleness guard) and its denial names the
  stale PID to exit.

### Migration Notes

- Stall watchdog limits remain constants this release
  (soft 8 / hard 15 / window 30 / backstop 300, cycling-gated);
  operator-tunable settings keys are tracked as BUG-0044.
- `/reset` now reconciles orphaned campaign records in place —
  inspect the orphan listing before pruning.

### Testing

- Fast suite 1141 files, 0 failures at the release SHA; stall
  suites (characterization 17, watchdog 24), session-hygiene 13,
  status-consistency 8, campaign infra-retry 25 — all green; live
  seven-gate bake evidence recorded in
  `docs/reports/GSD-WORKFLOW-RELIABILITY-BAKE-v1.00.20.md`.

### Operational / Release

- Tag `v1.00.20`; artifacts built by release-core.yml (tarball +
  manifest); coordinator hotfixes for BUG-0037 (PRs #9535–#9538)
  merged ahead of the campaign delivery PR #9539.

## v1.00.19 — 2026-08-26

Released 2026-08-26.

> v1.00.19: executor infrastructure hardening — the BUG-0028 core fix
> (worker allowed-roots track worktree lifecycle), plus BUG-0029/0030/0031
> remediation delivered by a live /go campaign (five waves, tmux q-go).

### Features

- **BUG-0028 — worker allowed-roots track worktree lifecycle (W1 core).**
  `ipc-request` gains a coordinator-authoritative `trusted-working-dir`
  channel; the worker extends its request-scoped allowed roots from it, so
  with worktree isolation ON each attempt's fresh worktree is editable
  without any refresh entry point. Model-supplied `working-directory`
  keeps its plain cwd semantics (bash tool feature) and can never
  authorize new roots.
- **BUG-0028 S1+S2 — settings wiring + self-diagnosing denials (W2).**
  `gsd.worktree-isolation` in project config verifiably routes executors
  (precedence: explicit `#:isolate?` > config > default OFF); tool denials
  enumerate the roots in force; executor start logs an isolation banner
  naming active worktree + resolved roots.
- **BUG-0031 — version-freshness guard at /go (W3).** Campaign start
  compares the running build against the checkout (and origin/main,
  best-effort) and refuses stale builds with a restart-required message;
  `allow-stale` overrides with a recorded flag; every campaign record now
  carries `build-version` + base head SHA. Offline-safe.
- **BUG-0030 — mid-wave checkpointing (W4).** Executors commit to the
  delivery branch after each green implementation step; infra stops capture
  dirty-state SHA/diff summary into the attempt context; the coordinator
  warns about uncommitted .rkt drift outside an active lease.
- **BUG-0029 — attempt-artifact ledger + reclaim (W5).** Every attempt's
  branch/worktree/base-SHA is recorded with terminal status; successor wave
  prompts include an inherited-artifacts block; campaign end lists
  non-delivery leftovers with operator-approved reclaim (never auto-delete).

### Bug Fixes

- Infra-retry re-entry sites carried the new attempt-id box after the W5
  orchestrator changes (caught by tests before release).

### Reports

- Bake evidence for this campaign was gathered live during execution;
  the isolation-default decision (still OFF pending a full bake under
  isolation ON) is recorded in the campaign PLAN and bugs INDEX.

### Breaking / Behavior Changes

- `/go` refuses to run when the running build predates the checkout;
  scripts that invoked /go across upgrades must pass `allow-stale` or
  restart first.
- Strict index plans referencing missing wave docs fail at load (v1.00.18
  behavior, unchanged); no additional format changes.

### Migration Notes

- Operators who want worktree isolation set `gsd.worktree-isolation=true`
  in project config — the settings key is now wired (it previously did
  nothing).
- Pre-v1.00.19 campaign records remain loadable; new fields are absent-safe.

### Testing

- Fast suite 1137 files, 0 failures at the release SHA; targeted suites:
  worker-security 38, execution-plane characterization, gateway/IPC family,
  go-orchestrator 52, campaign-state 24, checkpoint/artifact
  characterizations — all green with recorded gate evidence.

### Operational / Release

- Tag `v1.00.19`; artifacts built by release-core.yml (tarball + manifest);
  gate evidence recorded locally per tag-publish policy.

## v1.00.18 — 2026-08-25

Released 2026-08-25.

> v1.00.18: the GSD workflow remediation campaign (BUG-0023–BUG-0027) —
> plan-format diagnostics, infra-failure auto-resume, path-annotation
> normalization, git-root/scratch ergonomics — plus the BUG-0028/BUG-0032
> executor-infrastructure fixes and the W5 integration bake.

### Features

- **BUG-0024 — campaign-level infra-failure auto-resume (W3).** An
  `infra-failed` wave now auto-retries the same wave with exponential
  backoff (30s/60s/120s, bounded by `current-gsd-campaign-infra-retries`,
  default 3) without consuming delivery attempts; each retry emits a
  `gsd.campaign.infra-retry` event, and bound exhaustion stops the
  campaign with an aggregated failure message. Retried waves receive a
  PRIOR ATTEMPT CONTEXT block distilled from the dead executor session
  (steering/log lines + edited files, durable, ~2 KB cap).
- **BUG-0023 — actionable plan-format diagnostics (W2).** A plan rejected
  for having no waves gets a companion diagnostic spelling out both
  accepted formats (index + inline) with a skeleton example. Index-based
  plans are validated strictly: missing wave docs are a hard error naming
  each file and the `W<idx>-<slug>.md` convention (`load-plan-from-index`
  no longer loads silent empty content), and non-conventional targets
  fall back to title-slug paths.
- **BUG-0025 — annotated file declarations verify correctly (W1).**
  `clean-file-path` strips trailing bracket annotations from declared
  wave file paths, and delivery-verifier rejections carry per-file
  git-relative mapping lines so path-convention mistakes are diagnosable
  from the message alone.
- **BUG-0027/BUG-0026 — executor ergonomics (W4).** Single-wave prompts
  carry a git-root working-directory contract block and scratch-file
  guidance, ending the "Kein Git-Repository" mislocation pattern.

### Bug Fixes

- **BUG-0028 — worktree-isolation default OFF.** With isolation ON,
  per-attempt worktrees invalidated the tool worker's captured
  allowed-roots (cwd at worker start, never refreshed), so executors
  could not edit ANY path and fell back to raw shell mutation. The
  default is rolled back to the proven shared-checkout path;
  `#:isolate? #t` remains the explicit opt-in until worker allowed-roots
  track worktree lifecycle (#9529).
- **BUG-0032 — `/plan <text>` no longer destroys active wave docs.** The
  plan-submit handler rotates `.planning/waves/` into
  `waves-pre-plan-backup/` instead of deleting it (wiped active campaign
  wave docs twice during the live bake).

### Reports

- `docs/reports/GSD-WORKFLOW-REMEDIATION-BAKE-v1.00.18.md` — W5
  integration bake evidence for the five-wave remediation campaign.

### Breaking / Behavior Changes

- Strict index validation: index-format plans referencing missing wave
  docs now fail `/go` with a naming error instead of loading silent
  empty waves.
- Worktree isolation default flipped OFF (see BUG-0028 above); campaigns
  run in the shared checkout unless explicitly opted in via
  `#:isolate? #t`.

### Migration Notes

- No user data migration required. Campaign records under
  `.planning/campaigns/` are forward-compatible; operators who relied on
  worktree isolation must pass the explicit opt-in flag.
- Operators who set `gsd.worktree-isolation` in config should note the
  settings key is not yet wired (BUG-0028 S1); use `#:isolate?` instead.

### Testing

- Fast suite: 1133 files, 0 failures at the release SHA.
- TUI 88, arch 31, workflows 29 — all green with recorded gate evidence
  (`.gate-evidence/`, four suites).

### Operational / Release

- Tag `v1.00.18`; release artifacts built by release-core.yml with
  tarball + manifest; gate evidence recorded locally per tag-publish
  policy.

## v1.00.17 — 2026-08-25

Released 2026-08-25.

> v1.00.17: the /go executor-hardening campaign (#9512–#9516), BUG-0022
> (#9517) remediation, the W8 integration bake, and the v1.00.17 release.

### Features

- **#9512 — per-wave worktree isolation.** `/go` wave executors run in
  dedicated git worktrees (`gsd.worktree-isolation`, default **ON** since the
  W8 bake; `#:isolate? #f` disables for tests), so concurrent waves can no
  longer read or clobber each other's uncommitted trees.
- **#9515 — auto-retry with failure context.** A failed wave delivery attempt
  no longer silently ends the campaign: the executor injects the recorded
  failure reason into the retry prompt ("Previous attempt failed — adapt").
- **#9513 — mutation-stall steering.** Repeated identical tool calls without
  intervening text now trigger steering that forces a concrete implementation
  step instead of an infinite exploration loop.
- **#9514 — role re-anchor after empty response.** An empty/whitespace-only
  model response re-anchors the executor role instead of continuing with a
  decontextualized agent.
- **#9516 — shell-risk false-positive severity.** The shell-risk classifier no
  longer aborts benign multi-command lines; findings are severity-graded.
- **#9518-lesson — branch-based delivery verification (W5).** Wave DONE now
  requires evidence against the wave branch's *pushed* head SHA, never a local
  claim — making "branch merged before its final commit existed upstream"
  unrepresentable.
- **BUG-0022 (#9517) remediation (W1B/W2B).** Connection-pool stale keep-alive
  reuse now transparently retries; the health gate no longer counts same-turn
  retries against the budget (5 → silent truncation to 2 fixed).

### Bug Fixes

- **`release-dry-run.rkt` cwd fragility (W8).** The script resolved
  `util/version.rkt` relative to the caller's cwd, so wave verify commands
  that run it from the campaign base-dir (the parent of `q/`) failed with
  "Run from q/ project root". It now resolves its project root from its own
  file location (`scripts/` always sits directly under `q/`) and runs all
  checks with `cwd = q/`; exit-code semantics unchanged (6/6 checks).

### Reports

- `docs/reports/GSD-EXECUTOR-HARDENING-BAKE-v1.00.17.md` — W8 live-bake
  evidence: dogfooded worktree isolation, branch-based verification, and the
  #9515 failure-context retry on a synthetic no-op first attempt.

### Breaking / Behavior Changes

- `gsd.worktree-isolation` now defaults ON: campaign wave executors run in
  dedicated git worktrees instead of the shared checkout. Set it to `false`
  to restore shared-checkout execution.
- Delivery verification is branch-based: a wave completes only when its
  deliverables exist as a committed diff on the wave branch (pushed head SHA
  recorded in the durable campaign record); uncommitted working-tree mutations
  no longer count as delivery.
- Shell-risk severities for `$()`/backtick substitution and bare two-operand
  `mv` are downgraded one tier; critical anchors (`rm -rf`, `dd of=/dev/`,
  force-push) are unchanged.

### Migration Notes

- No API changes. Operators with automation keyed to shell-risk severity strings
  should re-check thresholds against the new tiers; use
  `networking.pool.host-idle-ttl` to pin aggressive keep-alive hosts (e.g.
  api.z.ai) without lowering the global idle TTL.
- Campaign operators: provider/network infra failures now auto-retry at the
  campaign level before stopping; `/retry` remains available as manual override.

### Testing

- New characterization + hardening tests: executor-retry characterization pins,
  shell-risk severity baseline, conn-pool stale-reuse retry, health-gate
  turn-scoped accounting, mutation-stall watchdog, wave-worktree lifecycle,
  branch-based delivery verification. Fast suite 1129 files / 16406 tests,
  tui 88, arch 31, workflows 29 — all green; local gate evidence recorded at
  the release SHA prior to tagging.

### Operational / Release

- Rollback toggles: `gsd.worktree-isolation=false` (shared-checkout executors);
  `networking.pool.enabled=false` (pooling); stall watchdog thresholds via
  settings (defaults soft 25 / hard 60 tool calls).
- Known follow-up defects observed during the bake and filed for the next
  series: BUG-0023–BUG-0027 in `.planning/bugs/` (plan-format fragility,
  campaign halt on infra failure, verifier annotation false negative, scratch-
  workflow guard friction, git-root contract gap).

## v1.00.16 — 2026-08-24

Released 2026-08-24.

> BUG-0020/BUG-0021 remediations, the v1.00.16 fast-gate
> and TDD-adoption campaign (W0–W4), and the connection-pool chunked-body
> fix that made pooling safe to re-enable everywhere.

### Features

- **Prepared-env fast-gate cutover (W3, #9518).** The reusable
  `.github/actions/setup-racket` action gained a prepared-environment path:
  exact-cache restore with package preflight, relink fallback, and guarded
  install. `ci.yml` routes lanes through it behind `RACKET_PREPARED_ARTIFACT`.
- **`FAST_SHARD_COUNT` guarded study (W3).** Shard-count override wired through
  ci.yml matrix generation with cache-policy documentation in
  `docs/reports/CI-RACKET-CACHE-POLICY.md`; decision recorded: KEEP-3.
- **v1.00.16 W1+W2 banked work (#9511).** `grouped-eligible?` runner contract;
  oauth `#:on-complete` seam with deterministic semaphore sync
  (`test-oauth-callback-nonblocking` 8.23 s → 1.40 s); shared fixture builders
  `tests/helpers/{fast,oauth-callback}-fixtures.rkt`;
  `current-auto-retry-sleep-scale` parameter; `--json-out` crash fix in the
  runner/reporting path (string result paths → `path->string`); timesink
  remediation report `docs/reports/fast-timesink-remediation-v1.00.16.md`.
- **Halving-objective baseline of record (W4, #9519).** Regenerable
  `docs/reports/test-feedback-baseline-v1.00.16.{md,json}` plus
  `fast-gate-budget-v1.00.16.{md,json}` attribution companion, generated from
  retained CI runs 32745843124/32748197712; `baseline-report.rkt --check`
  proves byte-identical regeneration. Honest result recorded: sample p50
  627 s vs target ≤ 244 s (ratio 1.2848×) — MISSED; remaining cost attributed
  to legacy setup install path (343/348 s) + max shard (276/287 s).

### Bug Fixes

- **BUG-0020 — `/go` executor-inheritance contract violation (#9509).**
  `executor-inheritance.rkt` widened to accept the full session-config struct;
  wave executors no longer die with a contract error at spawn.
- **BUG-0021 — pooled chunked-body corruption (#9510).** Pooled connections did
  not decode `Transfer-Encoding: chunked`, so raw hex chunk sizes were spliced
  into SSE `data:` lines at TCP chunk boundaries — surfacing as malformed
  tool-call JSON ("model typos"). New RFC 7230 decoder `make-chunked-input-port`
  in `llm/conn-pool.rkt`: byte-exact reassembly across mid-line splits,
  0-chunk + trailers ⇒ connection stays reusable, framing anomalies ⇒ pool
  fault. Regression-tested against a mock 7-byte-chunk server.

### Breaking / Behavior Changes

- Connection pooling is now ENABLED in local + VPS configs
  (`networking.pool.enabled=true`) after the BUG-0021 fix; pooled responses are
  chunk-decoded transparently. Disable via `networking.pool.enabled=false` to
  return to one-connection-per-request behavior.

### Migration Notes

- No API changes. Operators self-hosting with custom provider configs should
  verify their endpoints tolerate HTTP keep-alive reuse before enabling the
  pool; hosts that close idle connections aggressively may surface first-shot
  network errors until host-specific idle TTLs are tuned.

### Testing

- New regression tests: `test-executor-inheritance.rkt` (BUG-0020);
  chunked-body decoder coverage incl. mock 7-byte-chunk server (BUG-0021);
  oauth-callback nonblocking/security suites re-seamed onto deterministic
  fixtures. Long-generation live bake against GLM-5.3/GLM-5.2/DeepSeek-V4-flash
  verified clean before re-enabling the pool. Local gate evidence (fast, tui,
  arch, workflows) recorded at this version prior to tagging.

### Operational / Release

- Rollback toggles (one line each, documented in
  `docs/reports/test-regression-log.md`): `RACKET_PREPARED_ARTIFACT=off`
  (prepared-env cutover), unset `FAST_SHARD_PLAN` (shard matrix),
  `networking.pool.enabled=false` (pooling).
- Halving-objective remeasure (warm prepared-env restore observation)
  scheduled 2026-09-30.

## v1.00.15 — 2026-08-24

> BUG-0019 remediation: peer FIN/CLOSE-WAIT mid-stream is now detected in
> seconds instead of burning the whole phase timeout, plus an opt-in
> connection pool for openai-compatible providers.

### Added

- **FIN-aware SSE liveness watchdog (W1).** `stream-sse-events` slices idle
  windows into `peer-close-probe-secs` slices (default 5 s, per-model via
  `request.peer-close-probe-secs`) with zero-timeout liveness probes. An
  unclean peer close raises the new structured exception
  `exn:fail:network:peer-closed` carrying `phase`/`data-received?`/
  `content-chars`/`elapsed-ms` plus the SS-5-style message suffix — detection
  latency drops from minutes (full thinking window) to under a second,
  independent of `thinking-gap-cap`. EOF stays normal end-of-stream;
  heartbeat/data bytes keep resetting the idle clock (BUG-0018 rule).
  Auto-retry classifies peer-closed as timeout-tier; v1.00.14
  silent-overflow economics are unchanged.
- **Flag-off connection pooling (W2).** New `llm/conn-pool.rkt`: host-keyed
  `(host, port, tls?)` pool with per-entry custodians, 55 s idle TTL,
  max-per-host 4, single-use-on-fault, and deterministic-framing reuse
  (Content-Length responses check in; chunked/EOF bodies stay single-use).
  Gated by `networking.pool.{enabled,idle-ttl-secs,max-per-host}`, default
  OFF — flag-off behavior is unchanged. Pooled requests skip the
  request-scoped custodian so teardown cannot kill pooled sockets.
  Bake-verified against GLM-5.3/GLM-5.2/DeepSeek-V4-flash; default stays OFF
  until chunked-body reuse lands (SSE responses currently do not reuse).
- **Reproducer suite (W0).** `tests/reproducers/mock-fin-server.rkt` models
  unclean-close / clean-close / heartbeat-alive / true-silence peers;
  recorded platform verdict: on Racket 8.10/OpenSSL 3 an unclean FIN always
  surfaces as `exn:fail:network` (never plain EOF), and even graceful TLS
  closes reach the client as errors — clean end-of-stream relies on the SSE
  `[DONE]` marker, as providers signal it.

## v1.00.14 — 2026-08-23

> BUG-0018 remediation: GLM-5.3 long-thinking sessions no longer die at the
> 300 s thinking-idle cap, and `/model <name>` provably reaches the request
> path on every execution path with a guaranteed `model.switched` trace.

### Added

- **Configurable thinking-gap ceiling (W1).** New per-model config key
  `timeouts.models.<model>.thinking-gap-cap` widens the SSE thinking-idle
  window past the legacy 300 s bound (widen-only precedence — a cap can
  never narrow the resolved window below the legacy bound). Ops-level
  parameter `current-max-thinking-gap-secs` (default 300) preserves
  v1.00.12/v1.00.13 semantics exactly when unset.
- **Keepalive liveness documentation + tests (W1).** The phase timeouts are
  per-read windows: heartbeat comment frames and zero-delta data chunks each
  reset the idle clock; only true silence or the total budget raises
  (`tests/test-midstream-stall.rkt`).
- **Silent-thinking overflow economics (W3).** A stream timeout in the
  thinking phase with zero visible chars gets exactly ONE retry; the second
  consecutive overflow circuit-breaks with actionable guidance ("raise
  thinking-gap-cap or /model switch") instead of burning blind restarts.
  Overflow retries back off proportionally to the consumed thinking window.
- **GSD executor model inheritance (W3, R-B3).** `/go`-spawned executor
  sessions inherit the coordinator's switched provider/model via
  `runtime/session/executor-inheritance.rkt`; without an explicit override,
  startup config semantics are unchanged.

### Fixed

- **BUG-0018 B: /model switch never reached the request path (W2).**
  Root cause R-B1: `build-session-context-for-prompt` (E4) re-applied the
  path-derived model name on EVERY prompt, silently reverting any runtime
  switch before the next request. `set-model!`/`switch-model!` now record an
  explicit `'model-override` marker and E4 defers to it; `dispatch-iteration`
  reconciles session/config divergence loudly (log + `model.divergence.reconciled`
  event).
- **R-B2 observability gap.** `handle-model-command` now refuses UI-only
  switches when no live session exists (error entry instead of fake success),
  publishes `model.switched` on every real switch, and falls back to the q
  logger when the event bus is nil. Transcript entries appear only after the
  session mutation actually succeeded.

### Testing

- `test-request-network-policy.rkt`: precedence rows for
  `thinking-gap-cap-override` (widen-only, request-budget clamped,
  initial/content unaffected).
- `test-sse-phase-timeout-bounds.rkt`: glm-style cap-900 rows; default
  matrix unchanged.
- `test-model-command.rkt`: live-session switch asserts session model-name,
  override marker, guaranteed `model.switched` event payload, and
  request-path config resolution.
- `test-auto-retry.rkt`, `test-executor-inheritance.rkt`,
  `test-provider-recovery-model-switch-e2e.rkt`.

## v1.00.13 — 2026-08-22

> Released 2026-08-22. Request lifecycle policy unification: one mandatory owner
> for provider-request lifecycle policy. Raw timeout configuration resolves once
> into semantically named policy fields consumed by every adapter; response
> headers, resource cleanup, and structured failures survive the request
> boundary; connect/TTFB is bounded; held-request classification is
> heartbeat-aware.

### Features

- **Centralized request-network policy (W1 #9461).** New
  `llm/request-policy.rkt` is the single owner of provider-request lifecycle
  semantics: the `request-network-policy` value (request budget, connect/TTFB,
  initial/thinking/content idle, stream total, body-read budget), the pure
  resolver with safety caps and early validation, and the legacy `sse-read`
  compatibility mapping. The v1.00.12 resolver moved out of `llm/stream.rkt`
  (thin compatibility re-export; stream is mechanism-only again).
- **Mandatory policy consumption across all adapters (W2 #9466).** openai-
  compatible, anthropic (+ kimi eager), azure-openai, and gemini consume one
  resolved policy per request on both streaming and eager paths; adapters no
  longer read raw timeout config or author generic constants. Completes the
  v1.00.12 SS-6 adapter-parity deferral: anthropic/azure/gemini thinking
  window 60 → policy value; stream total 600 → `max(600, 2×request)`; eager
  body reads honor the legacy `sse-read` budget instead of the flat 120 s
  fallback. Cross-adapter conformance harness proves identical mechanism
  arguments for all four adapters; the architecture gate (R1–R5) forbids
  adapters from regaining timeout-policy ownership.
- **Structured failures replace string parsing (W3 #9473).** HTTP status and
  retry-relevant headers survive the request boundary in a machine-readable
  failure context; auto-retry consumes `retry-after-ms` from that context and
  no longer parses exception message text. Human messages are rendered
  alongside, unchanged.

### Added

- **Semantic timeout config keys**: `timeouts.models.<m>.thinking-idle` and
  `timeouts.models.<m>.body-read` (explicit keys win over the legacy alias;
  thinking capped at 300 s). Non-fatal deprecation warning for legacy
  `sse-read` at wiring time.
- **Cross-adapter policy conformance suite** and **architecture ownership
  gate** (durable regression prevention, AC-1..AC-5).
- **Deterministic response-port lifecycle** for non-streaming/eager-body
  requests: close-once semantics across success, status failure, read
  timeout, request timeout, and cancellation (injectable HTTP boundary for
  tests).

### Fixed

- **Retry-After from real headers (RL-5).** `Retry-After` is parsed from the
  actual response header — delta-seconds and HTTP-date (timezone-free parser,
  injectable clock) — instead of being reconstructed from exception text
  (which never worked for real responses).
- **Connect/TTFB bound (RL-4).** An established-but-silent connection fires
  the dedicated `min(request, 120)` window with structured phase
  `'connect/ttfb` — it can no longer consume the full request budget
  (previously up to 900 s).
- **Heartbeat-aware held-request classification (RL-8).** Heartbeat-only
  streams are live-but-no-content, not dead peers; total deadline and
  empty/comment flood ceiling still bound them.
- **Hard remaining-budget reads (NP-7).** Every blocking stream read is
  capped at `min(phase-idle, remaining-total)` — no more overshooting the
  total deadline by a full phase window.

### Breaking / Behavior Changes

All deltas are intentional outcomes of the unification (pinned by the
cross-adapter conformance suite):

1. anthropic/azure/gemini streaming: thinking window 60 s →
   `min(request, min(or thinking-idle 120, 300))`; stream total 600 s →
   `max(600, 2×request)` when request > 300 s.
2. All adapters (incl. openai eager): non-streaming body reads honor the
   legacy `sse-read` (or explicit `body-read`) budget instead of the flat
   120 s fallback.
3. Connect+TTFB on every path bounded at `min(request, 120)` with
   structured phase `'connect/ttfb`.
4. Heartbeat-only initial stalls are live-but-no-content: they no longer
   trip the held-request circuit breaker; total deadline still bounds them.
5. Blocking stream reads capped at `min(phase-idle, remaining-total)`.
6. Retry delays derive from the structured `Retry-After` context
   (HTTP-date + delta-seconds), never from message text.

### Migration Notes

- Existing configs need no change: `request` + legacy `sse-read` resolve to
  the same effective windows as documented (DeepSeek `request=900`,
  `sse-read=600` → thinking 300 s; Kimi `sse-read=300` → honored).
- To widen a specific window, prefer the semantic keys
  `timeouts.models.<m>.thinking-idle` / `body-read`; explicit keys win over
  the legacy alias. `docs/provider-retry.md` carries the resolved-policy
  matrix and migration table.

### Testing

- New suites: `test-request-network-policy` (resolver contract + property
  sweep), `test-provider-network-policy-conformance` (identical mechanism
  arguments across all four adapters), `test-network-failure-context`
  (structured failure context + Retry-After parsing), 
  `test-provider-response-cleanup` (close-once lifecycle matrix),
  `test-request-policy-architecture` (R1–R5 ownership gate, empty
  allowlist), `test-stream-liveness-classification` (heartbeat matrix +
  W4 deadline matrix), `test-request-policy-migration` (DeepSeek/Kimi
  legacy-config proofs).
- All suites green in CI (fast/arch/workflows/tui + sharded regression);
  gate evidence recorded per release run.

### Deprecated

- **Legacy `sse-read` config key.** Still honored (feeds only thinking-idle
  and body-read, with the documented caps and precedence); removal is
  planned after v1.00.13. Docs: `docs/provider-retry.md`.

### Operational / Release

- CI cold-runner repair (with #9488): `raco pkg show`-based package-presence
  guard fixed in `setup-racket`/`prepare-racket-environment` actions; the
  metadata-discovery fixture tree is excluded from repo-root test collection.
- Workspace bytecode wipes spare the frozen discovery fixture
  (tracked stray `.rkt` under `compiled/`); the release readiness gate now
  names dirty files when it fails.

Released 2026-08-22.

## v1.00.12 — 2026-08-22

> Released 2026-08-22. SSE stall detection bounds: containment of the v1.00.05 regression that let
> a wide `sse-read` override stretch stream stalls to the full configured
> window (observed as ~10-minute hangs on deepseek-v4-flash). Phase windows
> are now bounded by design; timeout messages carry triage diagnostics.

### Bug Fixes

- **SS-1/SS-2/SS-3 bounded phase timeouts (W1, #9429).** New pure resolver
  `sse-phase-timeout-secs` in `llm/stream.rkt` returns the three stall windows:
  initial = `min(request-timeout, 120)` (dead-peer bound, never config-widened),
  thinking = `min(request-timeout, min(or sse-read 120, 300))` (reasoning
  window capped at new constant `max-thinking-gap-secs` = 300), content =
  fixed 60 s per-chunk gap. The openai-compatible adapter now wires all three
  through the resolver; the raw `sse-read` config feeds only the thinking
  window. kimi/glm 300 s reasoning windows are preserved while deepseek's
  `sse-read=600` can no longer produce multi-minute mid-content hangs.
- **SS-5 timeout message suffix (W2, #9430).** Every
  `exn:fail:network:timeout:stream` raised from `stream-sse-events` now ends
  with `[phase=<p> data-received=<yes|no> chars=<n>]` for log/UX triage. The
  struct fields remain the machine source of truth for retry classification.

### Documentation

- New "Streaming Timeout Matrix" section in `docs/provider-retry.md`: phase
  table, circuit-breaker interaction/TTFB row, and the v1.00.13 Request
  Lifecycle Policy Unification handoff note (adapter parity deferral, SS-6).

### Testing

- `tests/test-sse-phase-timeout-bounds.rkt` locks the resolver matrix (deepseek
  clamp, no-override defaults, kimi ceiling preservation, sweep invariants)
  and — since W2 — the message-suffix checks migrated from the deleted
  reproducer `tests/reproducers/reproduce-sse-timeout-message-suffix.rkt`.

### Breaking / Behavior Changes

- Models with `sse-read` overrides above 300 s now stall-cap at 300 s in the
  thinking phase instead of running to their full configured value; initial
  and content phases ignore `sse-read` entirely (fixed 120 s / 60 s).
- Timeout exception messages gained the diagnostic suffix (string change only;
  struct fields unchanged).

### Migration Notes

- None required. Existing `timeouts.models.<model>.sse-read` values continue
  to work; values above 300 are clamped for the thinking window.

### Operational / Release

- Containment release: no schema, config-format, or storage changes; safe to
  deploy rolling. Watch for `phase=thinking` stalls now capping at 300 s —
  models that legitimately need longer silent reasoning gaps require the
  v1.00.13 Request Lifecycle Policy Unification follow-up.

Released 2026-08-22.

## v1.00.08 — 2026-08-21

> Provider networking hardening closeout: per-model cumulative retry ceiling
> (`providers.<name>.retry-ceiling-secs`) documented and config-override
> tested through the turn-orchestrator settings path (PN-7).

### Bug Fixes

- **PN-7 cumulative retry ceiling config override.** `runtime/turn-orchestrator.rkt`
  now exposes `resolve-retry-ceiling-secs`, which reads
  `providers.<name>.retry-ceiling-secs` from session-config settings and falls
  back to the module default when absent. A dedicated test
  (`tests/test-provider-retry-ceiling-config.rkt`) proves the per-model value
  overrides the default, that another model's override does not leak, and that
  absent settings/model-name fall back to `default-cumulative-ceiling-secs`.
- **Documentation drift fix.** `docs/provider-retry.md` previously stated the
  default cumulative ceiling was 300s; the default was raised to 900s in
  v1.00.05. The `retry-ceiling-secs` examples and tables now match the actual
  default (900s / 15 min).

### Testing

- New focused test `tests/test-provider-retry-ceiling-config.rkt` (4 cases)
  covering the PN-7 settings-override resolution.
- Existing provider-networking contract tests remain green: stream port
  closure (PN-1), generator finalization (PN-3), SSE heartbeat metadata
  (PN-2b), circuit breaker (PN-4), adaptive retry (PN-6), cumulative ceiling
  (PN-7).

### Breaking / Behavior Changes

- None. `resolve-retry-ceiling-secs` is a pure extraction of the existing
  inline resolution; no retry behavior changes.

### Migration Notes

- None required. Existing `retry-ceiling-secs` config continues to work.

### Operational / Release

- Version stamped `1.00.08`; provider-networking hardening plan v1.00.08
  closed out.

Released 2026-08-21.
## v1.00.07 — 2026-08-20

> macOS platform test fixes (W2): SP12 dash/bash PIPESTATUS conditional + LF3
> symlink path-allowed? case-insensitive fix on APFS; fixes #9406 #9407.
> Merged via PR #9411.

### Bug Fixes

- **SP12 dash/bash PIPESTATUS conditional (#9406).** `tests/test-subprocess-edge-cases.rkt`
  SP12 test now probes `sh-is-dash?` at load time (mirroring `setsid-available?`).
  On dash (Linux `/bin/sh`): asserts exit-2 + "Bad substitution". On bash-as-sh
  (macOS `/bin/sh`): asserts exit-0 + PIPESTATUS[0]=1. Prevents false failure
  on macOS where `/bin/sh` is bash 3.2.
- **LF3 symlink path-allowed? on APFS (#9407).** `sandbox/worker-tools.rkt`
  `path-allowed?` normalizes both resolved path and allowed root to lowercase
  on macOS (`system-type` = `macosx`) for prefix comparison. Fixes symlink
  resolution on case-insensitive APFS filesystem where casing differences
  caused legitimate symlinks within allowed roots to be rejected.

### Testing

- Both test files pass on Linux: `tests/test-subprocess-edge-cases.rkt` (13 tests)
  and `tests/test-worker-security.rkt` (32 tests).
- All existing tests unaffected: auto-retry, stream, worker-security,
  subprocess-edge-cases.

### Breaking / Behavior Changes

- None. The SP12 test is now platform-conditional but documents the expected
  behavior on both platforms. The LF3 fix only changes macOS path comparison
  to be case-insensitive (matching APFS semantics).

### Migration Notes

- None required.

### Operational / Release

- Version stamped `1.00.07`; wave PR #9411 merged to main.

Released 2026-08-20.

## [Unreleased]

(empty)

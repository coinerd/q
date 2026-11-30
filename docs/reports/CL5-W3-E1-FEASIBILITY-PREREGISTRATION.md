# CL5 W3 E1 — qualification feasibility pre-registration

Status: **pre-execution.** No E1 run, candidate qualification, selector evaluation or population
freeze exists. This experiment is exploratory and cannot satisfy original E3 confirmatory minima.

## 1. Frozen inputs and selection

- Original protocol and 120-candidate manifest remain unchanged: freeze
  `360657c422fea32824608d6b40247ad387b9979dab7dc29efac71f8c3e8a7b28`.
- Base revision `12c21a1c86ea7b90f4369cfbc2d2525893087de0`.
- Candidate selection: SHA-256 of `"{freeze}|E1|{stratum}|{class}|{id}"`, ascending, one candidate
  for each pre-registered slot. Slots: S1 four pure classes; S2 guard-inversion, boundary-shift,
  error-path-removal and mixed; S3 guard-inversion, boundary-shift, vocabulary-keyword-change and
  mixed. This preserves all synthetic classes and mixed representation without reading any
  outcome.

| Stratum/class | Candidate ID | Modules |
|---|---|---|
| S1 guard-inversion | `S1-guard-inversion-21` | `agent/blackboard-follower.rkt` |
| S1 boundary-shift | `S1-boundary-shift-3` | `agent/event-json.rkt` |
| S1 error-path-removal | `S1-error-path-removal-13` | `agent/loop-fsm.rkt` |
| S1 vocabulary-keyword-change | `S1-vocabulary-keyword-change-31` | `agent/roles/base.rkt` |
| S2 guard-inversion | `S2-guard-inversion-57` | `agent/blackboard-follower.rkt` |
| S2 boundary-shift | `S2-boundary-shift-44` | `agent/loop-messages.rkt` |
| S2 error-path-removal | `S2-error-path-removal-53` | `extensions/gsd/campaign-budgets.rkt` |
| S2 mixed | `S2-mixed-70` | `agent/loop-phases.rkt` |
| S3 guard-inversion | `S3-guard-inversion-101` | `agent/distributed/remote-executor.rkt`, `agent/distributed/remote-ipc.rkt` |
| S3 boundary-shift | `S3-boundary-shift-83` | `agent/iteration/loop-phases.rkt`, `agent/loop-dispatch.rkt` |
| S3 vocabulary-keyword-change | `S3-vocabulary-keyword-change-115` | `agent/verification/verifier-types.rkt`, `extensions/compact-context.rkt` |
| S3 mixed | `S3-mixed-112` | `agent/iteration/loop-config.rkt`, `agent/roles/base.rkt` |

## 2. Bounded reference surface

For each candidate, the reference surface is computed mechanically from the pinned base tree and
coverage manifest, never from selector output:

1. seed = mutated modules ∪ every `.rkt` file at base containing a quoted path reference to a
   mutated module, resolving quoted relative paths against the referencing file's directory and
   repo-root paths against the repo root;
2. tests = `@covers` entries in `tests/.coverage-manifest.json` whose covered path is in the seed;
3. sort tests by SHA-256 of `"{freeze}|E1-REF|{candidate-id}|{test}"`, take at most four.

The resulting exact surfaces are:

- `S1-error-path-removal-13`: `tests/test-agent-loop-fsm.rkt`
- `S2-error-path-removal-53`: `tests/test-gsd-author-repair-go.rkt`,
  `tests/test-gsd-go-orchestrator.rkt`, `tests/test-gsd-review-runtime.rkt`,
  `tests/test-gsd-lost-author-finish-contract.rkt`
- all other ten candidates: empty surface → `no-reference-tests`, a censored feasibility outcome,
  not a pass and not a qualified mutant.

A candidate qualifies only if its unmutated surface passes and at least one reference test fails
after the frozen patch applies cleanly and compiles. A passing surface is `no-failure`; a patch or
compile failure is `candidate-invalid`; a timeout is `censored-timeout`.

## 3. Budget and STOP rules

- Resource budget: 12 candidates; at most four reference tests per candidate, each run once on the
  unmutated surface and once on the mutated surface (≤8 `raco test` invocations/candidate); 180 s
  per invocation; 7,200 s total wall time, which supersedes the per-candidate cap once reached;
  one disposable worktree at base revision.
- No selector, CI-derived timing, production selection or full comprehensive surface is used.
- A patch that applies but fails to compile is `candidate-invalid` and the next candidate proceeds.
  A patch that is not byte-reversible, a dirty worktree outside the trial patch, or total-budget
  exhaustion STOPs the campaign. Total-budget stop is `censored-budget`, not an eligibility signal.
  An unmutated-surface failure is `baseline-surface-failure`; the candidate is excluded rather than
  treated as detected. Every miss, escalation, exclusion, censoring and negative result is retained.

## 4. E1 credibility rule (fixed before execution)

E1 is a bounded feasibility probe, not a miniature confirmatory population. Because ten candidates
are already known to have no reference surface, the pre-registered criterion is: both
surface-bearing candidates (`S1-error-path-removal-13`, `S2-error-path-removal-53`) must qualify
with genuine reference-surface failures, and their median per-candidate wall time must be ≤600 s.
If that fails, E1 is REJECT for affordability/detection feasibility, E2 is not prepared, and E3
remains held. These are exploratory feasibility thresholds, not relaxations of E3's ≥60 qualified
mutant minimum.

## 5. Claim boundary

E1/E2 cannot satisfy original confirmatory E3, authorize production rollout, change verification
policy, or justify a generalized 40 % claim. Selector outcomes never determine population
eligibility.

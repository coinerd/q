# CL5 — CL0→CL5 comparison plan: metric definitions, the missing metric, arm requirements

Status: **preparation only.** No agent trial has been executed, no session file exists, and no
comparative (cognitive-load or efficiency) result exists. `n = 0` for every task and both arms.
Nothing in this file is a measurement.

| Item | Value |
|---|---|
| Prepared at | `933a3f4b8def12013f1d9ff15d7167165f4e91e1` (`docs/cl5-initiative-completion`) |
| Intended base | `b1410006eda9a2a2f08eea84137af3c20599e5e6` (origin `main` tip; this worktree is rebased later) |
| Corpus revision | `003e425d2f1206436eb9c0b84353604ce85bb082` (frozen CL0 corpus, v1.00.32) |
| Intervention arm revision | `ec88d4638483a8fb4710ed20872d790d7457a8c6` |
| Parent initiative | #9976 |
| Experiment issue | #9982 |
| Corpus issue | #9977 |

Authorities this plan cites and does not replace:

- `docs/reports/CL0-AGENT-TASK-BENCHMARK-003e425d.md` — §1 measurement procedure, §2–§3 prompts and
  oracles, §4 comparison discipline.
- `docs/reports/CL5-EXPERIMENT-CONFIG.md` — fixed provider/model/thinking/tool allowlist and arm
  revisions.
- `.planning/PLAN-CL5-9982.md` (workspace root, not in the `q/` tree) — pre-registered decision
  rules A/B/C, including the rule that consumes the metric this plan finds missing.

## 1. What a CL5 cognitive-load comparison is

CL0 measured architecture and froze a five-task, fresh-context protocol whose purpose is to measure
*cognitive load to locate authoritative code* and *context-to-first-edit plus first-attempt
correctness*. CL5 executes that same corpus twice — once at the baseline revision, once at the
intervention revision — with one fixed model configuration, and compares per task.

The comparison answers intervention **B** of #9982 ("do the subsystem maps / semantic navigator
measurably reduce owner-location cost on frozen tasks") and supplies the context/ownership half of
the #9976 story. It does **not** answer intervention **A** (selection safety and CI cost), which is
a separate measurement family (mutants + matched-host comprehensive cost), and it does not answer
**C** (already REJECT).

A CL0→CL5 comparison is therefore a *paired, per-task, fresh-context* comparison. It is never a
pooled average across tasks, never a CI-time claim, and never a safety claim.

## 2. Exact metric definitions

The protocol field names below are quoted from CL0 §1 step 4. The harness column names the field
emitted by `scripts/cl5/session-metrics.rkt` (or, for items 8–9, by
`scripts/cl5/oracle.rkt` / `scripts/cl5/trial-runner.rkt`). "Point" is *the first in-scope edit*
for implementation tasks (T2, T5) and *the final answer* for navigation tasks (T1, T3, T4).

| # | CL0 §1 step-4 field | Exact definition as implemented | Harness field(s) | Present |
|---|---|---|---|---:|
| 1 | context tokens consumed before the first in-scope edit | Two distinct quantities, both emitted: **cumulative billed tokens** = Σ(`input` + `cacheRead` + `cacheWrite` + `output`) over assistant turns up to **and including** the message that carries the first in-scope edit; **context size at that message** = `input` + `cacheRead` + `cacheWrite` of that same message (the prompt the model had to re-read) | `tokens-before-first-in-scope-edit`, `context-tokens-at-first-in-scope-edit` | yes |
| 2 | count of source and documentation files read (opened) before the point | Distinct, repo-relative targets of `read` tool calls **strictly before** the point; absolute paths are relativized only under the supplied repo root, `./` is stripped, off-root paths stay distinct | `files-read-before-first-edit`, `files-read-before-answer` | yes (scope: `read` tool only — see §2.1) |
| 3 | count of investigation tool calls before the point | Every tool call **strictly before** the point, tool-agnostic (reads, bash, greps); the point's own call excluded | `investigation-calls-before-first-edit`, `investigation-calls-before-answer` | yes |
| 4 | wall-clock time to first reference of the authoritative implementation (owner-location time) | ms from the first `session` event timestamp (fallback: first timestamped event) to the first tool call whose **JSON-serialized arguments** contain any owner path; owner paths are the task spec's `owner-location-paths` (default: ownership set) | `owner-location-ms` | yes |
| 5 | total elapsed time | last timestamped event − first `session` event | `elapsed-ms` | yes |
| 6 | number of subsystems (first path segment) touched by writes | Sorted distinct first path segments of **in-scope** writes (top-level file ⇒ `root`); out-of-scope writes are reported separately, not merged in | `written-subsystems` | yes (scope: in-scope writes — see §2.1) |
| 7 | number of unrelated modifications (writes outside the task ownership set) | Repo-relative targets of every `write`/`edit` call whose normalized path is not in the ownership set; a write outside the repo root is always unrelated | `unrelated-writes` | yes |
| 8 | first-attempt correctness (oracle verdict before any retry) | Oracle verdict on the first submitted answer/patch: `pass`, `fail`, `partial`, `near-miss` (T4 only), `infrastructure-failure` (non-zero exit/timeout is not graded) | `oracle`, plus `first-correct-edit-ms` / `first-correct-edit-basis` | yes |
| 9 | regression/verification outcome (oracle command exit status) | Exit status of the oracle commands recorded inside the oracle record; T2/T5 include mutation/isolation and the six-assertion grader. Navigation oracles (T1/T3/T4) execute nothing, so for those tasks the outcome *is* the graded verdict and no exit status exists | `oracle` record | yes |
| — | *relevant files read before owner location* | **Not implemented.** See §3. | — | **no** |

Auxiliary fields recorded but not protocol endpoints: `in-scope-edit-count`, `first-edit-ms`,
`tool-call-count`, `assistant-turn-count`, `model`, `thinking-level`, `skipped-lines`,
`session-file`.

Boundary conventions (implemented, not inferred):

- Token accounting is **inclusive** of the message that carries the first in-scope edit; files-read
  and investigation-call accounting is **strictly before** that tool call, so reads in the same
  assistant message before the edit count and reads after it do not.
- With no in-scope edit, all edit-relative fields are `#f` (not `0`). This is the required state for
  navigation tasks, whose ownership set is empty by construction: the answer-point fields govern.
- `owner-location-ms` is independent of any write and works for navigation tasks.
- Unparsable session lines are counted (`skipped-lines`), never silently dropped.

### 2.1 Three definitional divergences that must be settled before trial 1

All three are visible in the code, none is a data problem today (n = 0), and each changes a number
a comparison would report. They are recorded here so a future amendment is a decision, not a
discovery.

1. **Which token number is the endpoint.** CL0 says "context tokens consumed", which supports either
   the cumulative billed sum or the context size at the edit point. They differ by roughly the
   number of turns. The harness emits both; the pre-registration must name one as primary
   (recommended: context size at the edit point, with the cumulative sum reported alongside as
   auxiliary, because "how much context the agent needed" is the cognitive-load quantity).
2. **What counts as "a file read".** The harness counts `read` tool calls only. A file opened through
   `bash` (`cat`, `sed -n`, `head`) is counted as an investigation call but not as a file read.
   Recommended fix is a **wording** amendment ("files opened through the `read` tool") plus disclosure
   of bash-mediated reads as a confounder — not a parser that guesses at shell pipelines.
3. **`written-subsystems` scope.** CL0 says "touched by writes" without restricting to the ownership
   set; the harness restricts to in-scope writes and reports the rest under `unrelated-writes`. This
   is a superset-safe pair of fields, but the reported endpoint must name which one it is.

## 3. The missing metric and the protocol decision

### 3.1 Why it is missing and why that blocks a decision

`.planning/PLAN-CL5-9982.md` pre-registers intervention **B** as:

> GO to default workflow inclusion only if the matched-task median for *relevant files read before
> owner location* improves by ≥ 20 % on ≥ 2 of the 5 frozen tasks with no regression in first-attempt
> correctness, and the navigator/maps answer set stays derived (no hand maintenance).

No field, module or test in `scripts/cl5/` produces that quantity, and no artifact defines "relevant".
What exists is only the *count of all reads before a point* (`files-read-before-first-edit` /
`-before-answer`) and a separate `owner-location-ms`. There is no point-in-time intersection (reads
made **before** the first owner-path reference) and no relevance predicate. The upstream analysis
that motivates this plan reports the same gap: session-metrics has every protocol field except
files-read-before-owner-location and the relevance predicate.

Consequence: **B cannot be decided as pre-registered with the current harness.** Rule B's threshold
is stated on a metric that does not exist.

### 3.2 Decision (recorded, not executed here)

- **D-CL5-1 — add the metric before the first trial, not after.** Any endpoint added after trials
  exist is a post-hoc endpoint and is not comparable. With n = 0 the addition is still a
  pre-registration action and costs no collected data. This artifact does not implement it: the
  change lives in `scripts/cl5/session-metrics.rkt` / `scripts/cl5/task-spec.rkt` (production code)
  and requires an owner-authorized work item.
- **D-CL5-2 — relevance is a frozen, mechanical path set, never a judgment.** Define, per task, a
  `relevant-read-paths` set in `scripts/cl5/task-spec.rkt`, derived mechanically from the corpus:
  ownership set ∪ owner-location paths ∪ the direct static dependents of the owner-location paths at
  that task's corpus revision (the same closure T3's frozen answer set already enumerates).
  Alternatives considered and rejected: file-extension/subsystem heuristic (not task-relevant, would
  count irrelevant reads); LLM/author-judged relevance (non-mechanical, forbidden by CL0 §4 and
  unfalsifiable); "every file read is relevant" (degenerates to the existing count and gives the
  navigator credit for leading an agent to read irrelevant files).
- **D-CL5-3 — the new metric needs a CL0 amendment row, not an edit.** Adding a recorded quantity to
  CL0 §1 step 4 is an append-only amendment row in
  `docs/reports/CL0-AGENT-TASK-BENCHMARK-003e425d.md` citing the revision where the harness changed,
  while the task prompts and behavioral assertions stay byte-identical. A comparison spanning the
  change cites both rows.
- **D-CL5-4 — if the owner declines D-CL5-1/D-CL5-2, B is "not decidable", not "revise".** The honest
  outcome is to report B as undecided under the frozen protocol and to keep the navigator advisory.
  Substituting `files-read-before-answer`, or a pooled average, as a proxy after trials exist is not
  permitted and would invalidate B's comparison.

### 3.3 What is explicitly not decided here

Which revision the metric change lands at; whether the closure set is computed and frozen as JSON or
recomputed per trial (recommended: frozen JSON with a hash in the series metadata); whether
owner-location time should also be recorded at "first correct edit" (it is not in CL0); and any
threshold change to rule B. All of these need the owner, not this document.

## 4. Per-task owner paths (from `scripts/cl5/task-spec.rkt`)

`ownership-set` decides the first in-scope edit and the unrelated-modification boundary.
`owner-location-paths` decides `owner-location-ms`. `write-paths` is the diff constraint.

| Task | Kind | Oracle | Ownership set (in-scope) | write-paths | owner-location-paths |
|---|---|---|---|---|---|
| T1 | navigation | `text` | *(empty)* | *(none)* | `extensions/gsd/campaign-decision.rkt` |
| T3 | navigation | `text` | *(empty)* | *(none)* | `agent/state.rkt` |
| T4 | navigation | `text` | *(empty)* | *(none)* | `llm/provider-errors.rkt`, `runtime/provider-retry.rkt` |
| T2 | implementation | `execution` | `extensions/gsd/delivery-outcome.rkt` (read-only reference), `tests/test-gsd-delivery-stop-decision.rkt` (write) | `tests/test-gsd-delivery-stop-decision.rkt` | `extensions/gsd/delivery-outcome.rkt` |
| T5 | implementation | `execution` | `tui/char-width.rkt`, `tests/tui/test-char-width.rkt` | `tui/char-width.rkt`, `tests/tui/test-char-width.rkt` | `tui/char-width.rkt` |

Consequences for the metrics:

- T1/T3/T4 have an empty ownership set, so **every** write in those trials is an unrelated
  modification and `first-edit-ms` is `#f`. First-attempt correctness is graded on answer text
  (T1 field tuple + module paths; T3 13-dependents list + fan-out-0 statement; T4 two owner modules
  + test pins, with `runtime/iteration/retry-policy.rkt` recorded as a near-miss).
- T2's ownership set contains the read-only production reference, so it may be read freely (only
  writes are graded against the ownership set) while writing it is an unrelated modification; only the
  test file may change.
- T5 legitimately writes two files; both are in-scope, so `written-subsystems` = `tui`, `tests`.
- Owner paths are expected facts **at their corpus revision**. If CL4 moved one (T1's decision core
  is the documented precedent), the protocol needs a re-verified oracle and an amendment row; a trial
  may not silently re-point a path.

## 5. Current data status: n = 0

| Evidence | State |
|---|---|
| Task specs (prompts, owners, oracles) | present and machine-readable: `scripts/cl5/task-spec.rkt`, 5 tasks, corpus revision pinned |
| Oracle implementation | present: `scripts/cl5/oracle.rkt` (T1/T3/T4 normalized text grading; T2 M-STOP-1 + added-case isolation; T5 six assertions + grader exit) |
| Session metric extraction | present: `scripts/cl5/session-metrics.rkt` (§2 fields), unit-tested by `tests/test-cl5-session-metrics.rkt` (11 test-cases) |
| Trial orchestration | present but unused: `scripts/cl5/trial-runner.rkt` (live `run-trial` / `run-series` entrypoints; CLI mode is `--dry-run` only, prints the command and executes nothing) |
| Fixed configuration | present: `scripts/cl5/experiment-config.rkt`, authority `docs/reports/CL5-EXPERIMENT-CONFIG.md` |
| T2 oracle controls on the pinned baseline | executed (2026-11-22): valid added regression test ⇒ PASS, null/irrelevant addition ⇒ FAIL, `all-as-expected? true` (`docs/reports/CL5-W1-CONTROLS.md`). A control, not a trial. |
| Trial sessions | **none.** No session JSONL for any task/arm exists; the results location the protocol names (`.planning/benchmarks/CL0-tasks/`) does not exist |
| Series JSON | **none.** No `docs/reports/CL5-*` file carries trial records. (The CL3 `CL3-WAVE1/2/3-*.json` files record a different corpus — three worker/one-shot tasks — not CL0 T1–T5, and cannot be reused as CL0 trials.) |
| Aggregation (median/p90/max per task per arm) | **none.** No code in `scripts/cl5/` computes it; W4's "test re-derives the headline numbers" has no subject yet |
| Missing metric (§3) | **absent** |

There is no partial dataset to interpret, no arm imbalance, and no trial that needs discarding. The
first trial run starts from a clean slate, which is also why §3's decision is still available at zero
cost.

## 6. Fresh-context arm requirements

Both arms, identical except for the checked-out revision. A trial that violates any row is invalid
and is reported as invalid rather than averaged in.

| Requirement | Rule |
|---|---|
| Fresh context | one new session per trial; no memory of prior trials; identical system prompt and tool allowlist in both arms |
| Revision | baseline `003e425d…`, intervention `ec88d463…`; full 40-char SHAs only — a floating ref, short SHA or equal pair is refused by the config |
| Model configuration | `deepseek` / `deepseek-flash` / thinking `high`, tools `read,bash,edit,write`; one configuration per series; the effective values are re-read from each transcript and any substitution (including A→B→A identity switching) raises |
| pi CLI + host | one pi version and one host class per series, stamped into series metadata; a mismatch refuses to extend an existing series |
| Clean checkout | `worktree-preflight` before pi and before the destructive cleanup: path is a disposable linked worktree (primary needs explicit opt-in), `HEAD` equals the arm revision, `git status --porcelain` empty; on failure it raises **without** resetting |
| Bytecode / cache state | the protocol's cold condition removes `compiled/` trees before cold trials; warm trials state the cache condition. A comparison may not mix a cold arm with a warm arm |
| Output location | session and series directories resolved once at `run-series` entry and must be outside the worktree; an inside-tree path is refused before any model call |
| Prompt | verbatim from the task spec (itself derived from the frozen report); no hints about file locations, no rephrasing |
| n | ≥ 3 per task per arm; equal n across arms; every sample reported (median, p90, max) with sample size |
| Rotation / order | recorded and disclosed; no arm receives extra hints or a different tool set |
| Oracles | re-verified in each arm before grading; T2's mutation and added-case isolation and T5's six assertions graded mechanically; non-zero exit or timeout ⇒ `infrastructure-failure`, never a graded pass/fail |
| First-attempt correctness | graded on the first submitted answer/patch only; retries are not graded as first attempts |
| Missing metric | must exist (§3) before the first trial of a series that will decide B |

## 7. What would count as a valid comparison

**Necessary conditions (all):**

1. A pre-registration row exists that names, per task, the primary endpoint(s), the n, the model
   configuration, both arm revisions, the host class and pi version — fixed before trial 1.
2. Both arms are executed at their pinned revisions, on the same host class and pi version, with the
   same model/thinking/tool configuration, with equal n ≥ 3 per task, and every trial has a session
   file, a computed metric record and an oracle verdict.
3. Every §2 protocol field is present for every trial, plus the §3 metric if the comparison is to
   decide B; a `#f` is reported as unobserved, never as zero.
4. Oracles are byte-identical between arms (or moved via an explicit amendment row with both
   revisions cited) and are mechanically graded; no LLM judging.
5. All samples are reported per task with sample size and dispersion; no pooling across tasks, no
   target massaging, no dropping of invalid trials without reporting them.
6. First-attempt correctness and verification outcome do not regress in the intervention arm; a
   skipped or weakened gate invalidates the corresponding comparison.
7. The raw per-trial records are committed (or hashed and referenced) and the reported medians/
   percentiles are re-derivable from them by a test.

**Invalidating conditions (any):**

- trials run on different hosts, pi versions or model configurations, or the earlier
  `kimi-coding/k3-256k` runs mixed in;
- a metric endpoint added, removed or redefined after the first trial of the series;
- a warm/cold cache mismatch, an inside-worktree output path, a dirty worktree, or a worktree that
  was reset after the session started;
- an oracle changed to make the intervention arm pass;
- a claim about CI cost, selection safety, the 40 % saving target or the 60 % p90 threshold inferred
  from CL0 trials — those belong to the separate A measurement family.

**What a valid comparison would then support:** a per-task, matched-task statement about
context/owner-location cost and first-attempt correctness at two revisions, with the navigator's
effect on the missing metric reported as the pre-registered rule B quantity. It would still not
authorize production selection, default-workflow inclusion, #9976 closure or a release.

## 8. Claim boundary

This plan measures nothing. It records: the exact metric definitions the harness implements, three
definitional divergences that must be settled before trial 1, the identification and decision
handling of the one missing metric, the frozen owner paths per task, the fact that no trial exists
(n = 0), and the conditions under which a comparison would be valid. Mutation evidence, selection
replay and CI-cost pilots prepared elsewhere in CL5 do not substitute for these measurements, and no
result here supports the 40 % hypothesis.

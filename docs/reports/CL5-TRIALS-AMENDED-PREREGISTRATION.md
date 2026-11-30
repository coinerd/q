# CL5 amended fresh-context trial pre-registration (#9976, #9982)

Status: **pre-execution.** No trial record exists at registration; `n = 0` for every task and arm.
This document is the authority for the amended series executed by
`scripts/cl5/run-amended-series.rkt`.

## 1. What changed and why

The original `CL5-EXPERIMENT-CONFIG.md` pins `deepseek/deepseek-flash`. Direct use returned
`402 Insufficient Balance` before trial 1 (three independent probes, request IDs
`af07b8cf…`, `5d91f2e7…`, `53b1444b…`). No fallback was attempted during a trial and no trial
record was created. Before execution, this pre-registration amends only the model identity for a
new, internally matched series:

| Field | Amended value |
|---|---|
| provider | `openrouter` |
| model | `~deepseek/deepseek-flash-latest` |
| full id | `openrouter/~deepseek/deepseek-flash-latest` |
| thinking | `high` |
| tools | `read,bash,edit,write` |
| pi CLI | `1.7.0`, verified in both arms |
| host class | Linux x86_64, 4 CPU, host `vps2402959.fastwebserver.de` |

The amended model is **not claimed to be identical** to the direct-provider model. It is applied
identically to both arms and is stamped in each series. The original config remains byte-unchanged
and is not silently replaced.

## 2. Pinned arms and task selection

| Arm | Revision |
|---|---|
| baseline | `003e425d2f1206436eb9c0b84353604ce85bb082` |
| intervention | `ec88d4638483a8fb4710ed20872d790d7457a8c6` |

Selection rule, fixed before execution: include all three navigation tasks (T1 GSD decision,
T3 agent/state fan-out, T4 provider retry ownership) because the owner-location endpoint requires
navigation coverage; add one implementation task, chosen as T5 because `tui/char-width.rkt` is the
only implementation owner in a subsystem not represented by T1/T3/T4. T2 is omitted and reported
as an unexecuted frozen task. This four-task selection cannot decide the original five-task rule B
by itself.

Task order is the ascending SHA-256 of `cl5-trials-v1:<round>:<task>`:

| Round | Task order | Arm order |
|---|---|---|
| 1 | T1, T3, T5, T4 | baseline → intervention |
| 2 | T1, T3, T5, T4 | intervention → baseline |
| 3 | T3, T5, T1, T4 | baseline → intervention |

Three fresh-context repetitions per task per arm: 24 total sessions. Counterbalancing prevents
arm-order confounding. Every session uses a unique session directory, `--no-extensions`,
`--no-mcp`, `--no-skills`, `--no-prompt-templates`, the verbatim frozen prompt, and a disposable
worktree reset to the pinned revision after grading. No session receives another trial's context.

## 3. Endpoints and analysis

Primary rule-B endpoint: per-task median of `relevant-files-read-before-owner-location`, using the
frozen set `CL5-RELEVANCE-PATHS.json` SHA-256
`17f455c8ea3091db752ba5cc13a83d25bfb112724b9c1281ec4be57be8cc9522`.

Secondary fields: `files-read-before-owner-location`,
`unrelated-files-read-before-owner-location`, context size and cumulative billed tokens before
the point, owner-location time, investigation and total tool calls, first-attempt correctness,
unrelated writes, total elapsed time, verification wall time, oracle record and changed paths.
Cost is reported as session usage tokens because no per-token currency price is exposed by the
CLI; absent prices are never invented.

Each task is reported separately with n, median, p90, max and every individual sample. `#f` is
reported as unobserved, never zero. Non-zero exit, timeout or quota failure is an
`infrastructure-failure` record, reported as a censored/failed session, never graded. A missing
session or any harness exception stops the series, is printed as a censored run, and is preserved
in the execution log with no fabricated trial record. No retry is automatic. No endpoint may be
redefined after the first trial.

The original rule-B threshold (≥20 % median improvement on ≥2 of the five frozen tasks, no
first-attempt correctness regression, derived maps/answer set) is not weakened. With four tasks the
result is a partial rule-B observation; it cannot by itself authorize default workflow inclusion
or initiative closure. A navigation/tooling effect is separated from an architectural-boundary
effect only when the fixed-revision, fixed-tool comparison supports the distinction; otherwise the
effect is reported as a combined arm effect.

## 4. Execution budget and stop rules

Per-session timeout: 1,800,000 ms. Maximum 24 sessions. The driver preflights both output roots
outside both worktrees, verifies pi 1.7.0, validates model availability, and stops the series after
the first recorded infrastructure failure or on any harness exception. It also stops on
provider/model substitution, wrong or dirty worktree, or an oracle amendment need. Every stopped
attempt and failure is preserved in the report. No CI timing is substituted for host timing.

## 5. Claim boundary

This series measures matched-revision cognitive-load and owner-location cost only. It does not
measure selection safety, CI saving, the 40 % hypothesis, required-CI policy, production rollout,
D5 adoption or #9976 closure. It does not authorize changes to verification policy, admission,
scheduling or required checks.

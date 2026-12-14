# Workflow index (v1.03.02 W3)

**Documentation-only.** This index labels non-publication lanes so they are not
re-litigated in every wave. It does not delete, disable or change any workflow,
and it does not alter the release evidence contract. Frozen registers and wave
provenance stay byte-identical.

## Publication and correctness lanes (active)

| Workflow | Role |
| --- | --- |
| `ci.yml` | Protected CI for `main` and pull requests; required producer contexts. |
| `release.yml` | Annotated-tag publication workflow; protected `release-repair` approval. |
| `release-core.yml` | Reusable build/smoke/draft/verify/publish/verify-public jobs. |
| `release-repair.yml` | Protected environment approval gate for repair. |
| `project-automation.yml` | Board/milestone automation. |
| `full-regression.yml` | Scheduled full regression (not a tag-publication gate by itself). |
| `nightly.yml` | Scheduled nightly lane. |

## Non-publication lanes (do not treat as release gates)

`historical:` marks lanes retained as evidence, not as active release policy.
`measurement:` marks diagnostic lanes. None of these lanes can substitute for
the four mandatory unsharded gate suites or protected CI.

| Workflow | Label | Note |
| --- | --- | --- |
| `cl5-b1-admitted-shadow.yml` | historical: | CL5 shadow; retained evidence only. |
| `cl5-b1-consumer-shadow.yml` | historical: | CL5 shadow; retained evidence only. |
| `cl5-p2f-pilot.yml` | historical: | CL5 pilot; `workflow_dispatch`. |
| `cl5-selector-origin-pilot.yml` | historical: | CL5 pilot; `workflow_dispatch`. |
| `cl5-w3-paired-pilot.yml` | historical: | CL5 pilot; `workflow_dispatch`. |
| `prepared-environment-pilot.yml` | historical: | Path-scoped environment pilot; not a publication gate. |
| `pr-latency-guard.yml` | historical: | Automatic trigger disabled 2026-11-16; manual dispatch only. |
| `benchmark.yml` | measurement: | Push-dispatched measurement lane. |
| `ci-exit-truth-canary.yml` | measurement: | Exit-truth canary. |
| `ci-recovery-benchmark.yml` | measurement: | Recovery benchmark; `workflow_dispatch`. |

When a wave records a result from one of these lanes, label it explicitly as
non-publication evidence. Never count a skipped, timed-out or historical check
as a pass, and never substitute a hosted shard for unsharded local gate
evidence.

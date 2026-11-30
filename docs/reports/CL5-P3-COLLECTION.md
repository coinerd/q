# CL5 P3 — prospective collection: first collection run

Status: **collection started (owner-authorised), no analysis performed.** The population is nowhere
near the pre-registered minimum, and nothing here is evidence of efficiency. In this first collection run, cohort `P` is empty by
construction: no landed change had yet existed after `P3_START_SHA`.

Pre-registration: `CL5-P3-PREREG.md` (rev 2, with the two pre-collection amendments: the observation
unit is a *landed change* because this repository squash-merges, and E7 requires the change to be a
corpus-classifier case).

## What was collected

| Cohort | Window | Landed changes | Eligible | Unavailable | S1 | S2 | S3 |
|---|---|---|---|---|---|---|---|
| **H** (engine-era historical) | `707bf3bf..d67edc7c` | 68 | **5** | 63 | 3 | **0** | 2 |
| **P** (prospective) | `d67edc7c..main` | 0 | 0 | 0 | 0 | 0 | 0 |
| total | | 68 | 5 | 63 | 3 | 0 | 2 |

Exclusions, with their reasons (never dropped):

| Reason | Count | Meaning |
|---|---|---|
| E7 | 50 | the corpus classifier excludes the change: it touches no production module (`scripts/`, `tests/`, `docs/` are outside the production universe), so it has no stratum |
| E5 | 13 | no successful comprehensive CI run for that landed change's own SHA with every required producer green |
| — | 5 | eligible |

E5 is not noise: several engine-era commits have no `CI` push run (they were branch-only or their run
was cancelled), and the F1 rule forbids reading an infrastructure failure as a detection. Recording
them as `unavailable` is the fail-closed outcome the pre-registration requires.

## The five eligible cases (cohort H)

| Landed change | Stratum | Changed files | Unique files in surface | Producer slots |
|---|---|---|---|---|
| `ec88d463` | S3 | 14 | 1 385 | 1 480 |
| `f264b06d` | S3 | 12 | 1 378 | 1 473 |
| `5a6dd759` | S1 | 4 | 1 378 | 1 473 |
| `2ca8d0bb` | S1 | 10 | 1 377 | 1 472 |
| `fde734da` | S1 | 15 | 1 372 | 1 466 |

Their surface shapes (1 372–1 385 unique files) are consistent with the 1 397-file surface measured at
`dad0a9b9`, and every one was computed from the case tree's own lane plans, not from today's.

## Why this is not a population yet

The pre-registered minimum is **20 per stratum**. Cohort H supplies 3 / 0 / 2, cohort P supplies
nothing. Under §6 of the pre-registration these cases authorise no analysis, no metric and no GO, and
the S2 gap cannot be closed from history: the frozen corpus showed S2 is rare (59 of 928 cases had
engine-era ancestry at all) and the engine-era window is 68 landed changes.

This is the expected starting state, not a failure: the point of P3 is that the population accumulates
*prospectively*, where every landed change has the engine, the manifest and a CI run by construction.

## Collection cost and mechanics (for the record)

- 68 landed changes took ~2 h 45 m wall on this host. Per-case cost is dominated by the ~10
  engine-bearing changes (7 `--explain` invocations each, plus one classifier run with the case tree
  as root); the other ~58 cost seconds each (git probes only).
- Each case is appended to `CL5-P3-CASES.jsonl` **as it is collected**, so an interrupted run resumes
  from the file and never rewrites a line (`append-cases!` refuses an existing `landed_sha`).
- No test was executed during collection: `--explain` only. No CI was triggered, no workflow changed.

## Next collection steps (mechanical only)

1. Re-run cohort P after merges land: `racket scripts/cl5/p3-collect.rkt --from d67edc7c --to main
   --cohort P --workspace .. --out docs/reports/CL5-P3-CASES.jsonl`.
2. Do **not** re-check an `unavailable` case: an E5 case whose CI run appears later stays recorded as
   E5-unavailable, because a re-run appends nothing for a sha already present. Relaxing that would be a
   pre-registration revision (and would invite post-hoc selection), not a collection convenience.
3. Nothing else. Collection stays a data-gathering step until the minimums are met.

## Reproduction

```bash
# cohort H (engine-era historical)
racket scripts/cl5/p3-collect.rkt --from 707bf3bf --to d67edc7c --cohort H \
  --workspace .. --out docs/reports/CL5-P3-CASES.jsonl
# cohort P (prospective; empty until merges land)
racket scripts/cl5/p3-collect.rkt --from d67edc7c --to main --cohort P \
  --workspace .. --out docs/reports/CL5-P3-CASES.jsonl
```

Both are idempotent: re-running appends only shas not already in the file.

---

## Second collection run — cohort P at `f499c57a`

A later P3 collection pass covered cohort P from `d67edc7c977604ae16ddaba0d34e8d44f63cea4f`
(exclusive) to `f499c57ac72c84002759cad80c90d9cfd390c303` (inclusive). Two append-only runs covered
the window: `a50b0387..f499c57a` (11 changes) and `d67edc7c..a50b0387` (17 changes). `CL5-P3-CASES.jsonl`
now has 96 unique records (68 H, 28 P) with no duplicate `landed_sha`. The per-case scratch worktree
was removed after each pass. Every one of the 28 landed changes in the stated window has a disposition.

| Cohort | Window | Landed changes | Eligible | Unavailable | S1 | S2 | S3 |
|---|---|---|---:|---:|---:|---:|---:|
| **P** | `d67edc7c..f499c57a` | 28 | **2** | 26 | 0 | **0** | **2** |

P unavailable reasons: E7 = 25, E5 = 1. The eligible P cases are `3e5deff4` (B1 implementation) and
`dd5c9995` (PID root-cause repair), both S3. Combined with cohort H the observed eligible population
is 7 cases (S1 3, S2 0, S3 4), still far below the pre-registered 20 per stratum; S2 remains zero.

All E5/E7 dispositions remain immutable. No eligibility was re-checked, no CI was dispatched, no
analysis was run, and no GO/efficiency/safety claim follows from collection.

---

## Third collection run — cohort P at `b1410006`

One further append-only pass covered `f499c57a` (exclusive) to
`b1410006eda9a2a2f08eea84137af3c20599e5e6` (inclusive), which is `origin/main` at collection time.
It appended the 4 landed changes that the earlier passes had not yet seen, so cohort P now covers
its entire window `d67edc7c..b1410006`: `git rev-list --first-parent d67edc7c..b1410006` is 32 and
every one of those 32 shas has a disposition. No sha was appended twice.

| Landed change | PR | Disposition | Reason |
|---|---|---|---|
| `a7045fc5` | #10040 | unavailable | E7 (no production module) |
| `30bea5cf` | #10041 | unavailable | E7 (no production module) |
| `933a3f4b` | #10042 | unavailable | E7 (no production module) |
| `b1410006` | #10043 | unavailable | E5 (no successful comprehensive CI run for this sha) |

Three of the four are documentation/qualification changes that touch no production module, so they
have no stratum; that is the fail-closed E7 outcome, not a collection failure. `b1410006` touches
`extensions/gsd` and would be a classifier case, but its own CI run was not green at observation: run
`46337738820` had no conclusion and its three recorded jobs (`lint`, `lint-quality`,
`release-readiness`) had null conclusions. Under §2 the E5 disposition is recorded with that
condition and §3 forbids re-checking it, so the record stands as observed even though the run may
have completed differently later. Whether a future revision should require a *terminal* run state
before recording E5 is a pre-registration question for future cases; it must not be applied to this
case retrospectively.

Cohort totals after this pass:

| Cohort | Window | Landed changes | Eligible | Unavailable | S1 | S2 | S3 |
|---|---|---:|---:|---:|---:|---:|---:|
| **H** | `707bf3bf..d67edc7c` | 68 | 5 | 63 | 3 | 0 | 2 |
| **P** | `d67edc7c..b1410006` | 32 | **2** | 30 | 0 | 0 | **2** |
| total | | 100 | 7 | 93 | 3 | 0 | 4 |

The file now holds **100 unique records** (68 H, 32 P). Recounted from the JSONL itself (not from an
earlier prose total): E7 = 78 (50 H + 28 P), E5 = 15 (13 H + 2 P), eligible = 7
(S1 3, S2 0, S3 4). The pre-registered minimum remains 20 eligible cases per stratum, so these cases
still authorise no analysis, no metric and no GO, and S2 remains zero in both cohorts.

No eligibility was re-checked, no CI was dispatched, no test was executed and no analysis was run.
Collection remains a data-gathering step.

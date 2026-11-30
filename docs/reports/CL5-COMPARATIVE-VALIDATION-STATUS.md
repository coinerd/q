# CL5 comparative validation — current status

Status: collection and preparation only. No comparative efficiency or safety result exists. W3.3
mutation execution, W3.2 efficiency execution, production selection and the 40% claim remain held.

Status revision: `b1410006eda9a2a2f08eea84137af3c20599e5e6` (origin `main` tip at collection).

## 1. Eligible population by stratum

Do not pool W3 and P3 cases: they are different cohorts with different eligibility rules.

| Cohort | Source | Eligible S1 | Eligible S2 | Eligible S3 | Total |
| --- | --- | ---: | ---: | ---: | ---: |
| W3 historical, measurable | `CL5-W3-FEASIBILITY-431b491d.json` | 3 | 0 | 3 | 6 |
| P3 cohort H | `CL5-P3-COLLECTION.md`, `CL5-P3-CASES.jsonl` | 3 | 0 | 2 | 5 |
| P3 cohort P at `b1410006` | `CL5-P3-COLLECTION.md`, `CL5-P3-CASES.jsonl` | 0 | 0 | 2 | 2 |
| P3 total | append-only JSONL, 100 unique records | 3 | 0 | 4 | 7 |

The P3 record has 68 H cases (5 eligible, 63 unavailable) and 32 P cases (2 eligible, 30
unavailable). Unavailable reasons, recounted from the file: E7 = 78 (50 H + 28 P) and E5 = 15
(13 H + 2 P) across both cohorts. The eligible P cases are `3e5deff4` (B1 implementation) and
`dd5c9995` (PID root-cause repair), both S3. The 4 most recent P records
(`a7045fc5`/E7, `30bea5cf`/E7, `933a3f4b`/E7, `b1410006`/E5) close the window
`d67edc7c..b1410006`: all 32 landed changes in it have a disposition.

The pre-registered minimum is 20 eligible cases per stratum. S2 is zero in both cohorts and no
comparison is statistically valid.

## 2. Completed prerequisites

- W3 protocol and frozen corpus: `CL5-W3-DESIGN.md`, `CL5-W3-CORPUS-431b491d.json`
  (`revision 431b491d0455c7b5561dced16bfd9f7806feca7a`; strata 307/59/562).
- W3.1 dry run: `CL5-W3-DRYRUN-89dac02e.md`; provenance/classification verified, explicitly not a
  measurement result.
- W3 F1–F4: infrastructure classification, baseline at `12c21a1c` (run `45382044120`), contract
  integration and one D4 replay (`prevented — attributed`).
- W3.2-A feasibility: `CL5-W3-FEASIBILITY.md`; frozen historical corpus cannot support W3a.
- P3 pre-registration rev 2 and append-only collector: `CL5-P3-PREREG.md`, `scripts/cl5/p3-collect.rkt`;
  first H collection and complete P collection (three append-only passes, through `b1410006`)
  completed.
- Cost groundwork: `CL5-P2-COST-DIAGNOSIS.md`, `CL5-P2-COST-DESIGN.md`, P2-D timeout policy.
- Same-runner paired feasibility: `CL5-W3-PAIRED-PILOT-REV3.json` (run `46150524353`), reduced
  8-file/2-file surface, median `S = 0.803156967`; methodological only.
- Selector-origin observation: `CL5-SELECTOR-ORIGIN-RESULT.json` (run `46165063027`), 4/4 escalation,
  median full-cost `S = -0.028838498`; no cost-saving evidence.
- Contract/detector preparation: coverage diagnosis, Pilot A shadow, B1 qualification package, and
  admission-gap assessment. None is a safety or efficiency result.

## 3. Outstanding blockers

1. **Population.** P3 has 3/0/4 eligible (7 cases) versus 20 per stratum; W3 measurable is 3/0/3. S2 is zero.
2. **Matched-host comprehensive cost / M6.** `./qt full` on `2ca8d0bb` was killed at 3,600 s
   (`CL5-W3-FEASIBILITY.md`), so M6 is unavailable. Both P2-F pilots ended NO-GO; the revised pilot
   failed A4 comparability (`2.108436 > 2.0`). CI-derived timings cannot substitute.
3. **W3.3 machinery.** No mutant generator, frozen manifest or comprehensive-failing verification
   record exists. Required corpus: N ≥ 60, ≥ 20 per stratum, ≥ 12 per synthetic class, with the
   mixed-hunk rule fixed before selection.
4. **Decision-layer efficacy.** Selector-origin escalated 4/4; B1 remains unadmitted with
   comprehensive fallback. Contract-coverage diagnosis found both metadata gaps and genuine
   cross-component coupling.
5. **Immutable attrition.** E7/E5 records must not be rechecked under the current pre-registration.
6. **Intervention B is not measurable yet.** No CL0 fresh-context trial exists (`n = 0`, both arms)
   and the pre-registered rule B quantity (`relevant files read before owner location`) has no field
   in `scripts/cl5/session-metrics.rkt`; "relevant" is undefined. The exact definitions, the
   decision needed, and the arm requirements are recorded in `CL5-CL0-CL5-COMPARISON-PLAN.md`.

## 4. Shortest remaining path to a valid comparative result

The shortest credible path is the mutant-based revision, not waiting for S2 history. This statement
is about intervention **A** (selection safety and cost); it says nothing about **B**, whose path is
shorter in effort but unmeasured (see blocker 6 and `CL5-CL0-CL5-COMPARISON-PLAN.md`).

1. Owner-authorized protocol revision adopting the W3.2-A proposal P1/P2: measure efficiency on the
   W3b mutant population and define a bounded matched-host comprehensive surface for M6.
2. Freeze and hash the W3.3 mutant manifest before any selection run: ≥60 comprehensive-failing
   mutants, ≥20 per stratum, ≥12 per synthetic class, mixed-hunk rule stated.
3. Extend the validated same-session paired harness from the reduced 8-file surface to the frozen
   comprehensive definition, charging selection overhead to the selected arm.
4. Execute W3.4 mutant trials only after admission and authorization gates are separately passed;
   report M1/M2/M8 with bounds, M3/M5/M6 per stratum, and every missed mutant.
5. Independent review of the final report; GO remains advisory and production selection remains a
   separate decision.

The mechanical P3 alternative is to keep collecting until 20 eligible cases per stratum exist.
Given observed S2 = 0, it is the slower path and may end underpowered under the 60-day stop rule.

## 5. Claim boundary

Paired `S = 0.803156967` is a reduced-surface feasibility ratio. Selector-origin
`S = -0.028838498` is a four-case no-saving observation. Neither is a population estimate, safety
result, production efficiency gain, D5 adoption, or evidence for the 40% hypothesis.

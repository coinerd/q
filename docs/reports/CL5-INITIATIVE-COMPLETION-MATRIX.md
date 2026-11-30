# CL5 initiative completion matrix — #9976 × #9982 consolidation

Status: **read-only consolidation, prepared artifact.** No trial run, no measurement, no production
code, no policy or authority change. This matrix decides nothing; it records what is delivered, what
is not, what is held, and which chain remains.

| Item | Value |
|---|---|
| Prepared at | `933a3f4b8def12013f1d9ff15d7167165f4e91e1` (`docs/cl5-initiative-completion`) |
| Intended base | `b1410006eda9a2a2f08eea84137af3c20599e5e6` (origin `main` tip; rebased later) |
| Parent initiative | #9976 — Cognitive Load Reduction & Agent-Oriented Architecture |
| CL5 experiment issue | #9982 — quantitative validation and rollout decision |
| Corpus issue | #9977 — frozen CL0 corpus and protocol (revision `003e425d`) |

Sources consolidated: `docs/reports/CL5-COMPARATIVE-VALIDATION-STATUS.md`,
`docs/reports/CL5-P3-COLLECTION.md`, `CL5-CL0-CL5-COMPARISON-PLAN.md`, the CL5 W1–W3/P2/P3
evidence files cited below, and `.planning/PLAN-CL5-9982.md` + `.planning/HANDOFF-CL5-P2-P3.md`
(workspace root; not in the `q/` tree).

## 1. What #9976 and #9982 each require

#9976 asks whether architecture and tooling changes measurably reduce **cognitive load for agents
locating and changing authoritative code**, under a strict correctness-and-verification constraint.
Its CL-level structure is: CL0 evidence → CL1/CL2 orientation → CL3 evaluated and rejected → CL4
component boundaries → CL5 quantitative validation and rollout decision.

#9982 is CL5 and has three independently decidable interventions with pre-registered rules:

| # | Intervention | Pre-registered rule (verbatim threshold) |
|---|---|---|
| A | component-local contract verification | GO to shadow-authoritative selection only if (i) every executable defect case is `detected` with zero `missed`; (ii) escalation/fallback correct on D4, D8, D9, D10, D11, D12; (iii) selected-lane p90 ≤ 60 % of comprehensive p90 on the same cases; (iv) no required context, admission rule, scheduler or CI-policy change is needed. REVISE if (i)–(ii) hold but the saving is < 40 % or only holds for pure cores; REJECT on any missed defect, any policy weakening, or savings that come only from skipping verification |
| B | subsystem maps + semantic navigator | GO to default workflow inclusion only if the matched-task median for **relevant files read before owner location** improves ≥ 20 % on ≥ 2 of the 5 frozen tasks with no regression in first-attempt correctness, and the answer sets stay derived (no hand maintenance) |
| C | persistent evaluation worker | REJECT re-confirmed unless a new measurement contradicts CL3 Wave 3 |

A closes #9982 as a selection decision; B is the only pre-registered route to #9976's headline
cognitive-load objective (necessary for that claim, not sufficient for closure); C is a
documentation-level re-confirmation.

## 2. Delivered evidence

Each row states what the artifact establishes and — in the same row — what it does not.

| Artifact | Establishes | Does **not** establish |
|---|---|---|
| `CL0-BASELINE-003e425d.md` (+ `.rktd`), `CL0-SELECTIVE-VERIFICATION-CORPUS-003e425d.md` | structural/evolutionary baseline, hotspot and ownership facts, D1–D12 + F-* defect corpus at `003e425d` | any agent measurement, any cost claim |
| `CL0-AGENT-TASK-BENCHMARK-003e425d.md` | frozen 5-task corpus: prompts, ownership sets, oracles (T2 mutation M-STOP-1 demonstrated; T5 six assertions verified), n ≥ 3 protocol | any trial result — §5 marks every measured quantity PENDING |
| `scripts/cl5/task-spec.rkt`, `oracle.rkt`, `session-metrics.rkt`, `trial-runner.rkt`, `experiment-config.rkt` + tests | W1 harness: machine-readable specs, mechanical graders, metric extraction, fail-closed orchestration, fixed model configuration | no session has been run through it; live entrypoints unused |
| `CL5-W1-CONTROLS.md` (2026-11-22) | T2 oracle controls on the real pinned baseline: valid added regression test ⇒ PASS, null/irrelevant ⇒ FAIL, `all-as-expected? true` | not a trial, not a measurement |
| `CL5-W2-PILOT-89dac02e.md`, `CL5-W2-E2E-89dac02e.md`, `CL5-W2-FINDINGS-89dac02e.md` | D5 executed end-to-end: the shipped shadow selector **`missed`** the injected defect; comprehensive ground truth caught it; protocol amended accordingly | no miss rate, no population estimate |
| `CL5-W2-D5-ROOT-CAUSE.md`, `CL5-W2-COVERAGE-GAP-AUDIT.md`, `CL5-CONTRACT-COVERAGE-GAP-DIAGNOSIS.md` | why D5 was missed: metadata/ownership gaps plus genuine cross-component coupling | not a detector verdict for other cases |
| `CL5-CONTRACT-REPAIR-A-SHADOW.{md,json}`, `CL5-CONTRACT-REPAIR-B1-SHADOW.{md,json}`, `CL5-B1-QUALIFICATION.md`, `CL5-B1-ADMISSION-PROPOSAL.md`, `CL5-ADMISSION-GAP-A1.{md,json}` | repair candidates and their shadow behaviour; 17 required tests are unadmitted and capability-heavy (admission, not CI, is the gap) | B1 remains **unadmitted**; no safety or efficiency result |
| `CL5-W2-CONTRACT-ESCALATION-DESIGN.md`, `CL5-W2-ADVISORY-GUARD-EVAL.md`, `CL5-COORDINATOR-CHECKPOINT-{ANALYSIS,QUALIFICATION}.md` | escalation/guard mechanics designed and evaluated; coordinator-checkpoint coverage qualified | no production selector change, no policy change |
| `CL5-W3-DESIGN.md`, `CL5-W3-CORPUS-431b491d.json` | frozen historical corpus (strata 307/59/562) and measurement design | no measurement |
| `CL5-W3-DRYRUN-89dac02e.md` | W3.1 dry run: provenance/classification reproduce W2's D5 behaviour | explicitly not a result |
| `CL5-W3-F1-INFRASTRUCTURE-CLASSIFICATION.md`, `CL5-W3-F2-BASELINE.md` (run `45382044120`), `CL5-W3-F3-CONTRACT-INTEGRATION.md`, `CL5-W3-F4-REPLAY.{md,json}` | verified comprehensive baseline at `12c21a1c`, contract-layer integration, one D4 replay `prevented — attributed` | one replay is not a detection rate |
| `CL5-W3-FEASIBILITY.md` (`CL5-W3-FEASIBILITY-431b491d.json`) | W3.2-A: the frozen historical corpus cannot support the W3a efficiency measurement (6 of 928 case trees carry the engine); `./qt full` on `2ca8d0bb` killed at 3,600 s ⇒ M6 unavailable | does not refute the hypothesis; does not measure cost |
| `CL5-W3-PAIRED-PILOT-REV3.{md,json}` (run `46150524353`) | same-runner paired feasibility on a reduced 8-file/2-file surface, median `S = 0.803156967` | reduced-surface methodological result only; not a population, safety or saving estimate |
| `CL5-SELECTOR-ORIGIN-{DESIGN,RESULT}` (run `46165063027`) | selector-origin observation: 4/4 escalation, median full-cost `S = -0.028838498` | four cases, no saving; not a cost result |
| `CL5-P2-COST-DIAGNOSIS.md`, `CL5-P2-COST-DESIGN.md`, `CL5-P2-TIMEOUT-{RESOLUTION,POLICY}.md`, `CL5-P2D-*`, `CL5-P2E-SURFACE-SCAN.json`, `CL5-P2F-*` | cost decomposition, timeout margin policy in force, dispatch budget accounting, two NO-GO pilots (the revised pilot's local/CI elapsed ratio `2.108436` exceeded the pre-registered `2.0` bound) | no matched-host comprehensive cost; M6 still unavailable |
| `CL5-P3-PREREG.md` (rev 2), `scripts/cl5/p3-collect.rkt`, `CL5-P3-CASES.jsonl`, `CL5-P3-COLLECTION.md` | append-only prospective/historical case collection: 100 records (68 H, 32 P), 7 eligible (S1 3 / S2 0 / S3 4) | collection ≠ evidence; no metric may be computed from it until minimums are met |
| CL3 artifacts (`CL3-WAVE1/2/3-*`) | persistent-worker option evaluated and **REJECT** recorded | CL5 has not yet re-confirmed the rejection in its decision report |

## 3. Unmet criteria

| Criterion | Status | Blocker / reason |
|---|---|---|
| A(i) zero `missed` on executable defect cases | **not met** | D5 was `missed` by the shipped selector; the remaining executable cases have not been executed against the contract-aware layer |
| A(ii) escalation correct on D4/D8/D9/D10/D11/D12 | **partially evidenced** | D4 replay `prevented — attributed`, selector-origin 4/4 escalation, coordinator coverage qualified — but no record covering all six cases |
| A(iii) selected p90 ≤ 60 % of comprehensive p90 | **not measured** | no matched-host comprehensive surface (M6 unavailable); both P2-F pilots NO-GO; CI-derived timings cannot substitute |
| A(iv) no required context/admission/scheduler/CI-policy change | **not met** | coverage diagnosis found genuine coupling and metadata gaps; 17 required tests unadmitted; B1 unadmitted with comprehensive fallback |
| A numeric "40 % saving" statement | **unproven, claim prohibited** | no measurement of A exists |
| B ≥ 20 % on *relevant files read before owner location*, ≥ 2 of 5 tasks | **not measurable today** | `n = 0` trials **and** the metric itself is absent from the harness; "relevant" is undefined (`CL5-CL0-CL5-COMPARISON-PLAN.md` §3) |
| B no regression in first-attempt correctness | **not measured** | no trials |
| B answer sets stay derived | **partially evidenced** | maps/navigator artifacts are generated and regenerable; no check is attached to a comparison run |
| C REJECT re-confirmed | **pending, documentation-only** | W4 decision report has not been written; no new measurement contradicts CL3 |
| P3 population ≥ 20 eligible per stratum | **not met** | 7 eligible (3/0/4); S2 is 0 in both cohorts after 32 prospective landed changes |
| W3.3 mutation machinery | **absent** | no mutant generator, no frozen manifest, no comprehensive-failing verification record (needs N ≥ 60, ≥ 20/stratum, ≥ 12/synthetic class, mixed-hunk rule) |
| W1 harness completeness for comparison quantities | **1 of 10 fields missing** | CL0 step 4 supplies 9 quantities; the 10th (rule-B `files-read-before-owner-location`) comes from `.planning/PLAN-CL5-9982.md`. Gap: `files-read-before-owner-location` + relevance predicate; three definitional divergences open (plan §2.1) |
| #9976 closure summary + #9982 closeout | **not started** | W4 report (`CL5-VALIDATION-<base-sha>.md/.json`) does not exist |

## 4. Decisions and holds register

**In force (already decided):**

- Fixed trial configuration `deepseek/deepseek-flash`, thinking `high`, tools
  `read,bash,edit,write`; arms `003e425d…` / `ec88d463…` (`CL5-EXPERIMENT-CONFIG.md`).
- P2-D timeout margin policy `T = max(T_existing, ceil_30s(1.5 × p95_n))`, `n = 4`; existing
  declarations are floors.
- Fail-closed collection: E5/E7 dispositions are immutable; no re-checking of an `unavailable` case
  (`CL5-P3-PREREG.md` §2–§3).
- Local comprehensive baselines are diagnostic only (P2-E **deferred**: this workstation is 1.7–4×
  slower than the production runner).
- Quality invariants: pre-register before data; fail closed; separate resource cost from wall time;
  exact-head green CI per gate PR.

**Held (no work may proceed without a new owner decision):**

| Hold | Reason |
|---|---|
| P1 mutants / W3.3 mutation execution | no machinery, no manifest, no admission |
| W3.2 efficiency execution | no matched-host comprehensive surface (M6 unavailable) |
| P3 metadata-derived efficiency analysis | population 7 eligible versus the pre-registered 20 per stratum (60 in total); S2 = 0 |
| Production selector / shadow-authoritative selection | A(i)–(iv) unmet; B1 unadmitted |
| Production test selection, admission-rule or scheduler change | A(iv) explicitly fails |
| 40 % CI saving claim | unmeasured; prohibited |
| Reduced verification | safety evidence (cohort M) does not exist |
| P2-F CI dispatch budget | one dispatch + one repeat consumed; no third dispatch authorized |
| Release / #9976 closure / #9982 closure | W4 report absent; decisions not made |

**Open decisions requested by this track (owner action, not taken here):**

1. **D-CL5-1/D-CL5-2** — add `files-read-before-owner-location` and a frozen, mechanical relevance
   set to the harness *before* the first trial, with a CL0 amendment row (zero data cost while
   `n = 0`). If declined, intervention B is *not decidable* as written.
2. **E5 in-flight edge case** — the P record for `b1410006` was recorded `E5` while CI run
   `46337738820` had no conclusion; its recorded jobs were `lint: null`, `lint-quality: null` and
   `release-readiness: skipped`. The prereg forbids re-checking, so
   the disposition stands. Whether a later revision should require a *terminal* run state before
   recording E5 is a pre-registration question for future cases only; it must not be applied
   retrospectively.
3. **Wave-label reconciliation** — `.planning/PLAN-CL5-9982.md` uses W3 = fresh-context trials,
   while the CL5 reports use W3 = selection-measurement family (W3.1 dry run, W3.2 efficiency,
   W3.3 mutants, W3.4 trials) and call the trials W3.4. Both authorities are cited in the same
   reports. A single numbering should be fixed before the W4 report cites them.

## 5. Shortest remaining critical path

Two chains exist, and they answer different questions. Only one of them is on the critical path of
#9982 closure.

**Chain A — selection safety + cost (critical path for closing #9982).** Length: protocol revision →
machinery → admission repair → execution → review.

1. Owner authorizes the W3.2-A protocol revision (proposal P1/P2): measure efficiency on a W3b
   mutant population and define a bounded matched-host comprehensive surface for M6.
2. Freeze and hash the W3.3 mutant manifest **before** any selection run: ≥ 60 comprehensive-failing
   mutants, ≥ 20 per stratum, ≥ 12 per synthetic class, mixed-hunk rule stated.
3. Close A(iv): admit B1 (or record the admission change as required) by repairing the ownership gap
   for the 17 unadmitted required tests. On the A1 evidence the selected saving cannot be obtained
   without an admission change, so A(iv) fails until that repair lands.
4. Extend the validated same-session paired harness from the reduced 8-file surface to the frozen
   comprehensive definition, charging selection overhead to the selected arm.
5. Execute W3.4 mutant trials under a separate admission + authorization gate; report M1/M2/M8 with
   bounds, M3/M5/M6 per stratum, and every missed mutant.
6. Independent read-only review; write the W4 decision report; record A = GO / REVISE / REJECT.

**Chain B — cognitive load (shortest path to a first genuine comparative result, and the #9976
objective).** Length: one owner decision → one harness change → 30 sessions.

1. Owner approves D-CL5-1…D-CL5-4 and the relevance-set definition (now, at `n = 0`).
2. Implement `files-read-before-owner-location` (the point-in-time count, intersected with the first
   owner-path reference) plus the frozen relevance set, per-task aggregation (median/p90/max) and the
   re-derivation test; land with an amendment row in the CL0 benchmark file.
3. Run both arms: 5 tasks × 2 arms × n = 3 = 30 headless sessions on one host with one pi version,
   preflighted per `CL5-CL0-CL5-COMPARISON-PLAN.md` §6.
4. Grade mechanically, commit the series with raw per-trial records, re-derive the headline numbers
   by test, review, record B = GO / REVISE / REJECT.

**Chain C — C re-confirmation.** Zero measurement; a section in the W4 report citing CL3 Wave 3 and
stating no contradicting measurement exists. Can be written with either chain.

**Parallel alternative (slower, likely underpowered):** keep collecting P3 cases until 20 eligible
per stratum. With S2 = 0 after 32 prospective landed changes and the 60-day stop rule, this is the
longest path and may end as "underpowered on this repository" rather than a result.

Sequencing note: the existing `CL5-COMPARATIVE-VALIDATION-STATUS.md` recommends the mutant revision
as the shortest path — that statement is about **A**, and it remains correct for A. It does not
address **B**, which is cheaper, has no CI dependency, and is the only chain that measures #9976's
headline cognitive-load objective. Chain A still gates closure because it is longer.

## 6. Numbers that exist, with their strict labels

| Number | Label |
|---|---|
| `S = 0.803156967` (median, run `46150524353`) | reduced 8-file/2-file surface paired feasibility ratio; methodological only |
| `S = -0.028838498` (median, run `46165063027`) | four-case selector-origin observation; no saving |
| `missed` (D5) | one executed case; the shipped selector missed it |
| `4/4` escalation (selector-origin) | four cases; no population meaning |
| `1` D4 replay `prevented — attributed` | one replay |
| `2.108436 > 2.0` | the revised P2-F pilot exceeded its pre-registered local/CI elapsed-ratio bound (NO-GO) |
| `3,600 s` kill on `./qt full` at `2ca8d0bb` | M6 unavailable, not a cost measurement |
| `6 of 928` case trees with the engine | feasibility finding; blocked W3a on history |
| `100` P3 records, `7` eligible (3/0/4) | collection state; no metric may be computed |
| `17` unadmitted required tests | admission-gap assessment |
| `n = 0` | CL0 trials, both arms, all 5 tasks |

None of the numeric rows above is an efficiency, safety, cognitive-load or population estimate; each
row carries its own scope limit.

## 7. Claim boundary

Delivered evidence supports exactly these statements: the harness and corpus are built and
version-pinned; the oracles are mechanically controlled on the real baseline; the shipped selector
missed the one executed defect case; the frozen historical corpus cannot support the efficiency
measurement; the two cost pilots were NO-GO under their own comparability rules; the prospective
population is 7 eligible cases out of a pre-registered 20 per stratum.

It does not support — and this matrix does not assert — any cognitive-load reduction, any CI-time
saving, the 40 % hypothesis, any selection-safety improvement, any production rollout, any release,
or the closure of #9976 or #9982. Mutation evidence prepared elsewhere in CL5 is detection evidence
and does not substitute for cognitive-load measurement; collection is not evidence of efficiency.

## 8. Post-execution completion assessment

This section supersedes the preparation-only `n = 0` and "absent" rows above after the completion-
oriented workstreams. It records actual results and makes bounded recommendations only.

| Original objective | Delivered intervention | Evidence available | Measured effect | Remaining uncertainty | Recommendation | Closure classification |
|---|---|---|---|---|---|---|
| A — component-local contract verification may substitute for part of the broad lane | B1 semantic corrections, pure decision owner, scoped admission, consumer-detector qualification, two real-selector shadows | PRs #10043/#10046/#10048/#10049/#10052/#10054/#10055/#10056; runs `46357744690`, `46446866888`; prior shadow `S=-1.1650134645562509`, consumer repeat `S=-0.31583203644758306` | Consumer qualification removed all escalations (`covered`, `run-required`), selected surface 7 vs comprehensive 9, all arms pass; both bounded pairs still show NO_SAVING | One workload case, different CPU models across repeats, no matched-host population, original D5 `missed` remains, A(iii) unmeasured, A(iv) required authority changes | **REJECT** shadow-authoritative selection under the pre-registered rule; retain advisory-only use | Separately scoped follow-up: only a new, budgeted, matched-host confirmatory campaign could reopen A |
| B — subsystem maps / semantic navigator reduce owner-location cognitive load | Relevance-metric amendment plus four-task, two-arm, three-repetition fresh-context trials (24 sessions) | PR #10051; protocol head `47cb9de08`; series SHA `d22e65e5…`/`94b4dbd0…`; analysis SHA `d2eb34f9…` | Primary `relevant-files-read-before-owner-location` is 0→0 on T1/T3/T4/T5; secondary tool-call reductions on T1/T3/T4 and mixed context/owner-time results | Endpoint had no discriminating power because agents used bash before `read`; answer material was readable in worktrees; three isolation breaches; T2 not executed; T4 correctness regressed and T5 was weak | **REJECT as measured**, with instrument REVISE for any future trial; no GO to default workflow inclusion | Necessary #9976 headline objective not demonstrated; belongs to a separately scoped, behavior-independent instrument revision |
| C — persistent evaluation worker | No new implementation | CL3 Wave 3 artifacts and this matrix | No new contradiction | No new measurement needed for a documentation-level re-confirmation | **REJECT re-confirmed** | Documentation-only closeout item, not a reason to close #9976 |
| W3 confirmatory mutant evaluation | 120-candidate freeze, generator, E1 feasibility experiment | PRs #10045/#10050/#10053; freeze `360657c4…`; E1 protocol head `34a8b89e…`; E1 result JSON | E1 qualified 0/12: 10 no-reference censoring, one no-failure, one baseline timeout; wall `717,552 ms`; E2 not prepared | No comprehensive-failing qualified population; no matched-host confirmatory cost; original E3 minima unmet | **REJECT E1 feasibility**; E3 remains held | Separately scoped follow-up; E1/E2 never satisfy E3 |
| P3 population for efficiency analysis | Append-only collection | 100 records, 7 eligible (S1 3/S2 0/S3 4) | No population estimate | S2 remains empty; 60-day stop rule | **REJECT** use of P3 for efficiency metrics | Separately scoped follow-up only |

### Final #9976 / #9982 assessment

- No delivered intervention demonstrates a cognitive-load reduction, CI-time saving, generalized
  40 % improvement, or selection-safety improvement under the pre-registered thresholds.
- Properly evaluated negative results are complete for their bounded scopes: A's two real-selector
  shadows, B's 24-session trial, C's re-confirmation, and W3's E1 feasibility probe. They are valid
  research outcomes, not failures to fabricate positive evidence.
- #9982 can record A = REJECT, B = REJECT as measured, C = REJECT re-confirmed, P3 efficiency = REJECT,
  and W3 E1 = REJECT with E3 held. #9976 cannot be closed on demonstrated cognitive-load reduction; its remaining work
  is either separately scoped measurement-instrument revision or acceptance of the negative result.
- Holds remain in force: production selection, authoritative verification-policy changes, required
  CI changes, D5 adoption, unrelated registrations/admissions, full W3 execution, generalized 40 %
  claims, reduced verification, the exhausted P2-F CI dispatch budget, and automatic
  closure/release/new milestone.

# CL5 final initiative report

**Status:** formal closeout package; no automatic issue/milestone closure.
**Repository revision:** `8d1e4feaad79c9fe59f917856442c2c5511525d4`.
**Scope:** CL5 (#9982) under the cognitive-load initiative (#9976).
**Basis:** `CL5-INITIATIVE-COMPLETION-MATRIX.md`, the pinned evidence cited there, and the measured
results from the three completion-oriented workstreams. This report is intentionally concise and
does not restate the historical research record.

## 1. Original objectives and final disposition

| Original objective | Final disposition |
|---|---|
| CL0 — reproducible baseline and representative task corpus | Delivered; used as the frozen comparison basis. |
| CL1 — canonical subsystem maps and capability ownership | Delivered; retained as developer/tooling context, never as a required-CI authority. |
| CL2 — semantic developer navigator / focused task context | Delivered as an advisory aid; comparative cognitive-load benefit not demonstrated. |
| CL3 — interactive Racket development and feedback | REJECT production integration; re-confirmed. |
| CL4 — bounded GSD capability boundary and pure decisions | Delivered; architectural outcome retained, quantitative rollout decision deferred to CL5. |
| A — component-local contract verification may substitute for part of the broad lane | **REJECT** authoritative selective verification on current evidence; advisory use and architectural improvements retained. |
| B — subsystem maps / semantic navigator reduce owner-location cognitive load | **REJECT** under the pre-registered rule; primary instrument requires revision; secondary observations exploratory only. |
| C — persistent evaluation worker | **REJECT**, re-confirmed. |
| P3 — prospective population for efficiency estimation | **REJECT** use of the current population. |
| W3 — confirmatory mutation evaluation | E1 **REJECT** bounded feasibility; E2 not executed; E3 unevaluated and held. |

No cognitive-load reduction, CI-time saving, generalized 40% improvement, or selection-safety
improvement has been demonstrated. Evaluated negative results are accepted as valid outcomes for
their bounded scopes.

## 2. Delivered architectural and developer-tooling improvements

The work produced durable improvements that are independent of the rejected rollout decisions:

- CL0 task corpus and fresh-context trial harness, with a pre-registered relevance-path amendment
  and mechanically derived answer sets.
- Canonical subsystem maps, ownership metadata, capability inventory and derived artifacts.
- Pure decision owners and thin effectful adapters for delivery retry decisions, with explicit
  eligibility, refusal ordering, legacy compatibility and authority boundaries.
- Behavioral contract coverage for the retry-decision provider and its `review-checkpoint.rkt`
  consumer; coverage diagnosis and contract-escalation tooling remain fail-closed.
- Scoped admission records, authority hashes, shadow-selection tooling, P3 append-only collection,
  W3 mutant generation and freeze tooling, and observational production-CI environment capture.
- A narrow `delay-ffi-obj` root-cause repair in the GSD snapshot path using q-owned eager PID
  binding; no generic retry or timeout change.

None of these artifacts changes test selection, scheduling, admission authority, required checks,
proof-reuse fields, or release policy.

## 3. Experimental results

### 3.1 B — fresh-context agent trials

PR #10051; 24/24 planned sessions graded.

Primary endpoint `relevant-files-read-before-owner-location`:

| Task | Baseline median | Intervention median |
|---|---:|---:|
| T1 | 0 | 0 |
| T3 | 0 | 0 |
| T4 | 0 | 0 |
| T5 | 0 | 0 |

The pre-registered rule required at least a 20% improvement on at least two of five frozen tasks.
Rule outcome: **REJECT**. Secondary tool-call medians decreased on T1 `20→11`, T3 `41→31`, and
T4 `51→37`; context-at-point decreased on T1 `27689→17166` and T3 `73708→59443`, but increased on
T4. T4 correctness regressed from 3 passes to 1 pass plus two near-misses; T5 had 0/3 baseline
passes and 1/3 intervention passes. Secondary observations remain exploratory.

Pinned evidence: relevance amendment `17f455c8…`; baseline series
`d22e65e54c294653d009c9834a2dac3a9ef0d7665b515daac5a8bde88359276c`; intervention series
`94b4dbd068320277c17e25bb8399309127cc0b2c74bb9b86097ac065f5af2c1a`; analysis
`d2eb34f9027eed168ebfefa688c1c50d8204af3774603408ea598541190fb322`; session archive
`ea4f43a1632ce10e3a1df95435d948a01116a9031ee1226cac612eaa1ad4ca75`.

### 3.2 A — B1 contract coverage and real-selector shadows

Contract coverage improved materially. The shipped B1 layer changed from `no-consumer-detector` to
`covered` / `run-required` with zero escalations after qualifying
`tests/test-gsd-auto-review-integration.rkt` as detector for `extensions/gsd/review-checkpoint.rkt`.
The selected surface was smaller (7 files versus 9 comprehensive files), and all selected and
comprehensive invocations passed.

Verification cost did not improve:

| Shadow | Run | Selected / comprehensive files | `S` | Outcome |
|---|---|---:|---:|---|
| Admitted owner | `46357744690` | 14 / 9 | `-1.1650134645562509` | NO_SAVING |
| Consumer repeat | `46446866888` | 7 / 9 | `-0.31583203644758306` | NO_SAVING |

`S = 1 − selected_full_cost / comprehensive_full_cost` for the measured comparable pair. The
consumer repeat artifact is `15393753748`, ZIP SHA-256
`a2081bba5573254a8d1ea869169c4b0fe349b28983d449791af598690726c061`. Both results are bounded
single-workload observations, not population estimates.

### 3.3 W3 — E1 feasibility

PR #10053; 12 candidates evaluated under the pre-registered protocol.

- 10 `no-reference-tests` censoring;
- 1 `no-failure` (`S1-error-path-removal-13`);
- 1 `baseline-surface-failure` (`S2-error-path-removal-53`, baseline timeouts);
- 0 qualified mutants;
- total wall time `717,552 ms` within the approved budget.

Decision: **REJECT** bounded feasibility. E2 was not prepared. E3 remains unevaluated and held with
its original minimum qualified-mutant requirement unchanged. No selector outcome influenced
eligibility, and no CI-derived timing substituted for matched-host measurement.

### 3.4 P3 and C

P3 contains 100 records with 7 eligible cases (`S1 3`, `S2 0`, `S3 4`). S2 remains empty and the
pre-registered 20-per-stratum minimum is unmet; no efficiency metric may be computed. C is
re-confirmed as REJECT with no new measurement contradicting CL3 Wave 3.

## 4. Measurement limitations and disclosures

- The B primary endpoint was degenerate: agents used `bash`/`grep` before `read` in every session,
  so the metric could not discriminate architecture effects. Answer material was readable in
  worktrees, creating oracle exposure.
- Three isolation breaches are preserved: `r1-T3-intervention`, `r3-T4-intervention`, and
  `r3-T3-intervention`. T2 was not executed. `unrelated-writes` observes only `write`/`edit`.
- Direct `deepseek/deepseek-flash` was unavailable with 402 before trials. A pre-execution amendment
  pinned `openrouter/~deepseek/deepseek-flash-latest`, thinking `high`, for both arms. This is a
  disclosed substitute, not a claim of model identity. Independent reviews used the available
  substitute because the named direct provider was unavailable.
- B1 shadows use one workload case. The two repeats ran on comparable but non-identical hosts
  (AMD EPYC 9V74 versus 7763); warm0 overhead also differs by 29 ms between the shell schedule and
  selection record. Neither difference changes the NO_SAVING sign.
- W3 E1 is a feasibility screen only. Its censoring and baseline failures are not qualified
  confirmatory mutants, and E1/E2 cannot satisfy E3.

## 5. Explicit intervention decisions

| Intervention | Decision | Meaning |
|---|---|---|
| Production observability and PID repair | **GO** (already accepted) | Additive evidence capture and narrow root-cause repair only. |
| A — authoritative selective verification | **REJECT** | Retain advisory-only use and delivered architectural improvements; comprehensive verification remains authoritative. |
| B — owner-location measurement | **REJECT as measured** | Instrument marked **REVISE** for any separately scoped future trial; secondary observations exploratory only. |
| C — persistent evaluation worker | **REJECT** | Re-confirmed; no production integration. |
| P3 efficiency estimation | **REJECT** | Current population insufficient. |
| W3 E1 | **REJECT** | Bounded feasibility failed; no authorization for E2/E3 execution. |
| W3 E2 / E3 | Not executed / held | Separate proposal and budget required for any future work. |

## 6. Remaining risks, safeguards and rollback posture

**Risks:** unmeasured cognitive-load benefit; confounded secondary observations; one-case negative
cost evidence; no qualified mutant population; provider substitution; historical workflows and
evidence artifacts remain in the tree and require governance to prevent accidental promotion.

**Safeguards:** fail-closed selection and admission; exact-head CI on reviewed heads; independent
reviews; pinned evidence and hashes; raw failed runs preserved; no post-hoc metric relaxation; all
production, required-CI, D5, reduced-verification, release and selection-policy holds retained.

**Rollback posture:** no authoritative policy was activated, so policy rollback is a no-op. Advisory
artifacts can be ignored or removed by separate review; comprehensive verification remains the
authoritative default. Useful infrastructure and historical negative evidence are retained.

## 7. Repository verification

- Main revision: `8d1e4feaad79c9fe59f917856442c2c5511525d4`; clean checkout at verification.
- Final measurement PRs #10051–#10057 changed CL5 docs, CL5 scripts/tests, generated ownership
  metadata, and the dispatch-only CL5 shadow workflow. They did not change `.github/workflows/ci.yml`,
  required checks, the test runner, scheduler, selection authority, or retry policy.
- Authority pins at the CL5 measurement heads were unchanged: `scripts/cl5/contract-escalation.rkt`
  `f2e69c664e5ffe984efc252e2ab69c257450a7d243fd8844aa117c1705688d23`. For v1.01.00 the generated
  `tests/.quick-admission.rktd` was refreshed after canonical formatter normalization: pin
  `4f29c2240c5b6df0d86b8402802cb1d9f19fd649dbfcd9e1f4c0237d034d039b`.
- All `cl5-*.yml` workflows have only `workflow_dispatch`; `ci.yml` contains no reference to CL5
  workflows, selector artifacts, contract-escalation tooling, or admission matrices.
- Merged evidence hashes were rechecked: admitted shadow result
  `b4674c248bd84452bf8aa16140af279a78b31eb54fa4eddfeb74c67e6844fb87`; consumer schedule
  `e4beb85f2db15f0e40976a8a2a7cfa58b22803d898f43691bc1ce3dab2e55452`; selection-frozen
  `1569cb7cec4a482c31631488428bf8b7774071cfa30a48007784729a379da2e3`.
- Required CI at the verified main revision: workflow run `46471667192` completed `success`; 18/18
  check runs completed with zero failures (`release-readiness` skipped by policy).

## 8. Child-issue reconciliation and owner decision

| Issue | State | Proposed disposition |
|---|---|---|
| #9977 CL0 | closed | Delivered baseline; no reopening. |
| #9978 CL1 | closed | Delivered maps; retained as advisory metadata. |
| #9979 CL2 | closed | Delivered navigator; quantitative benefit not demonstrated. |
| #9980 CL3 | closed | REJECT production integration; no reopening. |
| #9981 CL4 | closed | Delivered pilot; architectural outcome retained. |
| #9982 CL5 | open | Recommended: **evaluation completed with negative and inconclusive outcomes accepted**. |
| #9976 parent | open | Recommended: **initiative completed with partially achieved architectural objectives and unachieved quantitative objectives**. |

These are body-linked roadmap children; GraphQL reports no explicit sub-issue links. No issue is
closed by this report. Formal closure requires explicit owner acceptance of both dispositions.

No additional trials, mutation campaigns, detector qualification, contract registration,
architectural extraction, performance optimization, new research issue, new milestone, production
selection, verification-policy change, required-CI change, D5 adoption, reduced verification,
release, or selection-policy change is authorized by this closeout.

# CL5 B1 admitted-owner shadow — pre-registration (revision 1)

Status: **frozen before any admitted-owner shadow data collection**. This is a read-only evaluation of
the contract-aware decision mechanism after the scoped B1 admission. It changes no production
selector, required CI, scheduler, timeout policy, retry rule, admission record or authority table.
No result, efficiency claim, safety claim or 40 % claim exists yet.

## 1. Question

`CL5-B1-ADMISSION-PROPOSAL.md` precondition 5 asks for one thing only:

> repeat the real-selector shadow and measure whether the repaired boundary avoids unnecessary
> comprehensive escalation.

The earlier B1 shadows (`CL5-CONTRACT-REPAIR-B1-SHADOW.md`, `CL5-CONTRACT-REPAIR-B1-CORRECTED-SHADOW.md`)
were recorded *before* the registry entry and the admission owner existed, so their decision was
`escalate` with `unmapped-contract` and `no-required-tests` and their lane could only be
`run-comprehensive`. Those escalation codes are the signature of an unregistered owner, not of the
repaired decision boundary. This pilot therefore re-runs **exactly the same changed file** through the
integrated selector against the **admitted** tree and records what the real mechanism decides now.

The question is deliberately narrow:

> With the owner admitted, does the integrated decision step still force the full comprehensive
> surface for the B1 changed file, and what does that decision cost in the paired design?

## 2. Exact source and real selection logic

- Pinned source tree: `ac4f46659b8056e5bb78f32431a49c7804b5b06c` (`feat(cl5): admit corrected B1
  detector`). The workflow creates a detached worktree at this SHA and evaluates the layer there; the
  dispatch head is recorded separately and must match `github.sha`.
- The selector step is `scripts/cl5/selector-origin-selection.rkt`, unchanged and byte-identical
  between the pinned revision and the dispatch head. It only invokes the tree's own
  `scripts/cl5/contract-escalation.rkt` through `scripts/cl5/contract-layer.rkt`; it reimplements no
  contract, owner, detector, graph or fallback rule. The workflow asserts byte identity of those
  three files (plus `tests/.quick-admission.rktd` and the test runner) between pin and head before
  measurement.
- Frozen workload: `CL5-B1-ADMITTED-SHADOW-WORKLOAD.json`, SHA-256
  `ffe1e3dc560d7c3821e93645da36ea0378841ea3365aa11caca0894f32fff7bc`.
- Frozen exact-source selection record: `CL5-B1-ADMITTED-SHADOW-SELECTION.json`, SHA-256
  `6cbb67dbb0414f040d66e6d0f503cda3a1fe7615fe36830b01a614db93f856fd`; selection digest
  `17601f6cfb9abb1b286138bb779b55171799e166bf26b003b0f2581d9944dbdb`.
- Authority tables at the pin (unchanged by this pilot, re-verified before measurement):
  `scripts/cl5/contract-escalation.rkt` SHA-256
  `f2e69c664e5ffe984efc252e2ab69c257450a7d243fd8844aa117c1705688d23` and
  `tests/.quick-admission.rktd` SHA-256
  `a5679a07dc0d99bf43d3dd275f60eed4c1103113db7023741ed1348118bf3794`, exactly the values recorded
  as *applied* in `CL5-B1-ADMISSION-PROPOSAL.md`.
- The workflow recomputes the selection from the pinned worktree and compares the selection digest
  with the frozen value before any test invocation, then again inside every selected arm.

## 3. Frozen case and frozen comprehensive surface

One case, fixed before data collection and not filtered on predicted verdict, required-set size or
cost:

| Case | Changed file | Origin |
| --- | --- | --- |
| `b1-retry-decision` | `extensions/gsd/delivery-retry-decision.rkt` | admitted CL5 B1 owner; the file landed in `b1410006e` |

`landed_sha` records where the change landed; the evaluated tree is the pinned `ac4f4665`, which
contains the admission. The two are deliberately different: the question is what the admitted tree
decides about the already-landed change.

Comprehensive arm = the frozen nine-file surface in the workload:

- the eight files of the frozen `CL5-SELECTOR-ORIGIN-WORKLOAD.json` reduced surface, reused
  unchanged so the comprehensive arm stays comparable with the earlier selector-origin pilot and does
  not become a new methodology;
- plus `tests/test-gsd-delivery-retry-decision.rkt`, because it is the registry test of the evaluated
  owner: a comparison surface that omitted the changed module's own detector could not observe the
  regression the change is about.

That surface is a bounded methodological surface, not production-equivalent CI. It is never
extended, reduced or re-ordered after a result is seen.

## 4. What the admitted decision is (pre-computed, pinned)

The frozen selection record is the real integrated decision for this case:

| Property | Value |
| --- | --- |
| Layer state / status | `present` / `evaluated` |
| Fallback | `false` |
| Verdict | `escalate` |
| Instruction | `run-comprehensive` |
| Escalations | `no-consumer-detector` (`extensions/gsd/delivery-retry-decision.rkt`) |
| Required tests | 6 |
| Comprehensive tests | 9 |
| Selected tests | 14 = required ∪ comprehensive |
| Selection overhead (local probe, not evidence) | 3596 ms |

Read this as the honest post-admission result, not as a success:

- the admission removed `unmapped-contract` and `no-required-tests`, i.e. the registry entry and the
  owner record are effective and the required set now resolves to the owner detector plus its
  consumer detectors;
- `no-consumer-detector` remains because no detector declares coverage of
  `extensions/gsd/review-checkpoint.rkt`, the real production consumer. Fail-closed escalation is
  retained rather than hidden by dropping a consumer or reclassifying an integration test;
- therefore the conservative `run-comprehensive` lane is still selected, and the selected arm is
  **larger** than the comprehensive arm (14 vs 9). A negative saving is a legitimate observation.

A `run-required` outcome would also be acceptable to this protocol (the workflow accepts either
instruction), but it is not what was observed at this revision, and the pinned digest forbids the
outcome from drifting after measurement.

## 5. Arm construction and cost accounting

- Selected arm: exactly the mechanism's `selected_files` for `b1-retry-decision`, re-derived inside
  the arm from a fresh invocation of the selector step and `diff`-ed against the frozen list. A
  difference is a hard failure.
- Comprehensive arm: exactly the frozen nine-file surface.
- **Selection overhead is charged to the selected arm only.** A real selector-based gate pays the
  decision cost only when it is asked to decide; the comprehensive control does no selection. So
  `selected full cost = process wall + selection overhead` and
  `comprehensive full cost = process wall`.
- `S = 1 - (selected process wall + selection overhead) / (comprehensive process wall)`, reported per
  pair with no GO threshold. Negative `S` is valid.
- Process wall includes the runner's own preparation and startup; run JSON records preparation
  milliseconds separately and they are not added twice.
- Every required test exists and is present in the selected set by construction; the workflow checks
  that every listed file exists in both the pinned worktree and the checkout before dispatch.

## 6. Controls, schedule and fail-closed behaviour

- Dispatch-only workflow (`workflow_dispatch`), no push/PR trigger, no required check, no production
  change. One job: same host, same pinned tree, warm package cache, prepared environment off,
  `--jobs 4`.
- Host rule inherited from the selector-origin pilot: OS class, image family, AMD EPYC class with
  recorded resources and the exact Racket executable digest are required; the concrete image build
  (`ImageVersion`) is **recorded verbatim and shape-checked only** — there is no equality gate on the
  image build.
- Order alternates around the warm-up: the warm-up pair runs `selected → comprehensive`, the one
  measured pair runs `comprehensive → selected`. Warm-ups are excluded from `S`.
- No repeat is authorized: the workflow contains no retry, no `continue-on-error` and no fallback
  path. Any missing, malformed, drifted or failed observation aborts the job and stays
  `unavailable`; there is no threshold, substitution or post-hoc case change.
- Fail-closed inputs: dispatch head must equal `github.sha`, the pinned SHA must be an ancestor, the
  changed-file set relative to the pin must equal the seven reviewed artifacts exactly (workflow,
  README, ownership matrix, design, selection, workload and test), the workload
  and selection file digests must match, the authority-table digests must match, the recomputed
  selection digest must match, and the selected/comprehensive file counts must equal 14 and 9 before
  any test runs.

## 7. Acceptance criteria

- **O1 — source.** Dispatch head, workflow SHA and pinned tree are recorded; the pinned worktree is
  present, at the pinned SHA and clean; workload, selection and authority digests match.
- **O2 — selection origin.** The recorded instruction is the integrated layer's own output, the
  selected set equals its `selected_files`, escalations and verdict are recorded, and no hand-coded
  selection rule is used.
- **O3 — execution.** Both warm-up invocations and both measured invocations exit 0; file sets match
  the frozen records exactly; zero failures, timeouts or missing results.
- **O4 — accounting.** Every invocation records process wall, selection overhead, full cost, file
  count, runner exit code, load and cache/preparation state; `S` is derived from the formula in §5.
- **O5 — provenance.** One unsharded runner process per invocation; the artifact contains
  `environment.txt`, `provenance.txt`, `schedule.txt`, `inputs.txt`, the frozen and per-arm selection
  records, both file lists, run JSONs and logs.

## 8. Authorized and not authorized

Authorized: this pre-registration, the frozen workload and selection records, the dispatch-only
workflow, the focused test file, one dispatch after approval, artifact analysis and independent
review.

Not authorized: any production selector, scheduler, admission, authority-table or required-CI change;
admission of any further owner or contract; W3.2 campaign or W3.3 mutation execution; post-hoc case or
surface changes; reuse of a P2-F threshold; an efficiency GO, a 40 % claim or a general
regression-detection safety claim. If this shadow obstructs for infrastructure reasons, stop and
reassess rather than adding more benchmark infrastructure.

## 9. Known obstruction and risks

- **Selected arm is larger than the control.** Because of the retained `no-consumer-detector`
  escalation, this case cannot show the repaired boundary avoiding comprehensive escalation: the
  admitted required set is strictly additive to the comprehensive surface. The measurement is still
  worth taking (it quantifies the cost of fail-closed escalation after admission, and it proves the
  required set resolves at all), but it is not evidence of savings.
- **Single pair, single host.** No repetition is authorized, so order effects cannot be balanced: the
  measured pair runs `comprehensive → selected` while the warm-up ran the opposite order. This is a
  methodological limitation, not a result.
- **Comparability.** The comprehensive surface is a reduced nine-file surface, not production CI, so
  `S` is not a CI duration claim.

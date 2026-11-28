# CL5 selector-origin evaluation — pre-registration (revision 1)

Status: **frozen before any selector-origin data collection**. This is a narrow read-only evaluation
of the contract-aware decision mechanism. It changes no production selector, test selection, CI
configuration, admission rule, scheduler, timeout policy or retry rule. It is not W3.2, not W3.3
mutation execution, and not a 40 % improvement claim.

## 1. Question

Revision 3 proved that paired selected/comprehensive measurement is feasible on one GitHub runner.
Its two-file selected arm was deliberately predeclared and methodological. This pilot asks the next,
narrower question:

> What test set does the repository's own integrated contract-aware mechanism actually choose for
> predeclared engine-era changes, and what is the full paired cost of that choice?

No safety claim is made. F4's single missed-regression replay remains insufficient for general
regression-detection safety; W3.3 mutation work remains preparation only.

## 2. Exact source and real selection logic

- Pinned source tree: `d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1`. The workflow creates a detached
  worktree at this SHA and evaluates the layer there; the dispatch head is recorded separately.
- The evaluator is `scripts/cl5/contract-layer.rkt` (`evaluate-layer` plus its verified
  `contract-selection` bridge). The protocol script `scripts/cl5/selector-origin-selection.rkt` only
  invokes it and records its output. It does not reimplement contracts, owners, detectors, graph
  analysis or fallback rules.
- Frozen workload: `CL5-SELECTOR-ORIGIN-WORKLOAD.json`, SHA-256
  `d3b805b219edca9066e1dad17b0e0f0306552d23ab5427366171194ffe9bc585`.
- Frozen exact-source selection record: `CL5-SELECTOR-ORIGIN-SELECTION.json`, SHA-256
  `88ffacf2526804c8cdda1c67c31fa5cfae4186dade0e17a7b0dde992dc4dc707`; selection digest
  `30a997df2fbc820ce1d9051f3315f9807824c3f445f371c479dab0f486e455ca`. The workflow recomputes and
  compares this digest before any test invocation.

## 3. Predeclared case rule

The cases are fixed before data collection by this rule, which does not filter on predicted verdict,
required-set size or cost:

1. Include the frozen D5 vocabulary case (`extensions/gsd/wave-status.rkt`) to exercise the
   matched-contract / required-union path.
2. Include the earliest three `P3` cohort `H` eligible landed changes by `observed_at`, using every
   production module listed for that change in `CL5-P3-CASES.jsonl`. No eligible case is skipped
   because it looks cheap or expensive.

That yields `d5`, `ec88d463`, `5a6dd759` and `f264b06d`, in that order. `d5` is a corpus case, not a
P3 cohort H case; it is labelled as such. If a case's layer result is invalid or unavailable, the
selector-origin script fails closed to the frozen comprehensive surface and labels the record
`fallback`; this is a legitimate escalation result, not a deleted case.

## 4. Arm construction and fail-closed accounting

- Comprehensive arm: the frozen eight-file reduced surface in the workload. It is a bounded
  methodological surface, not production-equivalent CI.
- Selected arm: exactly the mechanism's selected test list. For an escalation the bridge emits
  `required ∪ comprehensive`; for a covered verdict it emits exactly `required`. Selected may
  therefore be larger than comprehensive. That cost is part of the result.
- Every required test is included by construction and verified to exist before dispatch. Independent
  review must confirm this before any cost observation is accepted.
- The selector is invoked before **each** arm of a pair so both arms pay the same decision cost.
  Full cost per arm is `process wall + measured selection overhead`. The process wall includes the
  runner's own preparation and startup; preparation milliseconds are recorded separately from run
  JSON but are not added twice.
- `S = 1 - (selected process wall + selection overhead) / (comprehensive process wall + selection
  overhead)`. `S` is reported per pair with no GO threshold. A negative `S` is a valid observation:
  fail-closed escalation can cost more.

## 5. Controls and schedule

- Dispatch-only workflow, no push/PR trigger, no required check and no production change.
- One job: same host, same pinned tree, warm package cache, prepared environment off, `--jobs 4`.
- Revision 3 host rule: OS class, image family, AMD EPYC class with recorded resources and exact
  Racket executable digest are required; the concrete image build is recorded and shape-checked but
  not required to equal an earlier run.
- Before measurement the workflow validates the host, materialises the pinned worktree, verifies
  workload and selection digests, verifies every selected/comprehensive test file exists, and
  executes the shell preflight pattern from `tests/test-cl5-selector-origin.rkt`.
- One selected and one comprehensive warm-up on `d5`, then four measured pairs in frozen order:
  `d5 selected→comprehensive`, `ec88d463 comprehensive→selected`,
  `5a6dd759 selected→comprehensive`, `f264b06d comprehensive→selected`. Warm-ups are excluded from
  `S`.
- No repeat is authorized. Any missing, malformed or failed observation remains `unavailable`; no
  threshold, retry, substitution or post-hoc case change is permitted.

## 6. Acceptance criteria

- **O1 — source.** Dispatch head and pinned tree are recorded; workload/selection digests match; the
  pinned tree is present and clean before the evaluator runs.
- **O2 — selection origin.** Every selected set equals the integrated layer's output (or the declared
  comprehensive fallback); all required tests are present; escalation codes and verdicts are
  recorded; no hand-coded selection rule is used.
- **O3 — execution.** Both warm-ups and all eight measured invocations exit 0; selected and
  comprehensive file sets match the frozen selection record exactly; all file statuses are `pass`;
  zero failures, timeouts or missing results.
- **O4 — accounting.** Every invocation records process wall, selection overhead, file count,
  test counts, load, cache/preparation state and host identity; `S` is derived from the full-cost
  formula with no threshold.
- **O5 — provenance.** One unsharded runner process per invocation; artifact contains environment,
  provenance, schedule, per-case selection records, both file lists, run JSONs and logs.

## 7. Authorized and not authorized

Authorized: this pre-registration, the frozen workload/selection records, the evaluation-only script,
the dispatch-only workflow, focused tests, one dispatch after approval, artifact analysis and
independent review.

Not authorized: W3.2 campaign, W3.3 mutation execution, production selector/CI/admission/scheduler
change, timeout or retry change, post-hoc case changes, P2-F threshold reuse, an efficiency GO, a
40 % claim, or a general safety claim. If this pilot fails for infrastructure reasons, stop and
reassess rather than adding more benchmark infrastructure.

# CL5 W3 E1 — qualification feasibility result

Protocol head: `34a8b89ec519ae1bf51043dcd01db683c9a65ddf`.
Base `12c21a1c86ea7b90f4369cfbc2d2525893087de0`; manifest freeze
`360657c422fea32824608d6b40247ad387b9979dab7dc29efac71f8c3e8a7b28`.
Raw result JSON: `CL5-W3-E1-FEASIBILITY-RESULT.json`.
Total wall time: `717,552 ms` (~12 min). Resource budget `7,200,000 ms` was not reached.

## 1. Outcome classes

| Class | Count | Candidates |
|---|---:|---|
| qualified (genuine reference failure) | 0 | — |
| no-reference-tests (censored) | 10 | `S1-guard-inversion-21`, `S1-boundary-shift-3`, `S1-vocabulary-keyword-change-31`, `S2-guard-inversion-57`, `S2-boundary-shift-44`, `S2-mixed-70`, `S3-guard-inversion-101`, `S3-boundary-shift-83`, `S3-vocabulary-keyword-change-115`, `S3-mixed-112` |
| no-failure | 1 | `S1-error-path-removal-13` |
| baseline-surface-failure (timeout) | 1 | `S2-error-path-removal-53` |
| candidate-invalid / non-reversible / dirty / budget-censored | 0 | — |

`S1-error-path-removal-13` ran `tests/test-agent-loop-fsm.rkt` on the unmutated and mutated
surfaces: both exited 0; wall `1,786 ms` baseline and `1,534 ms` mutant, total `3,320 ms`. Its patch
applied and restored byte-identically. The mutation did not produce a reference-surface failure.

`S2-error-path-removal-53` had four reference tests. On the unmutated surface:
`test-gsd-review-runtime.rkt` exited 0 in `173,498 ms`; `test-gsd-author-repair-go.rkt`,
`test-gsd-go-orchestrator.rkt` and `test-gsd-lost-author-finish-contract.rkt` each hit the
180,000 ms per-invocation timeout. The candidate was therefore excluded as
`baseline-surface-failure` before mutation, exactly as pre-registered. No mutant run was attempted
for it.

## 2. Pre-registered credibility decision

The criterion required **both** surface-bearing candidates to qualify with genuine reference failures
and median per-candidate wall ≤600 s. Neither qualified; one had no failure and one failed at
baseline by timeout. Therefore:

- **E1 result: REJECT for affordable detection feasibility** under this bounded reference surface.
- **E2 is not prepared.** No 30-mutant exploratory comparative proposal is authorized.
- **E3 remains held.** The original ≥60 qualified mutant requirement, per-stratum minima and
  synthetic-class minima are not satisfied or relaxed by E1.
- No production selection, verification-policy change or 40 % claim follows.

## 3. Interpretation and limitations

The dominant limitation is reference-surface availability: 10/12 selected mutants have no direct
`@covers` test in the frozen manifest or among their direct static dependents at the pinned base.
That is a feasibility finding, not evidence that those mutants are semantically harmless. `S1`'s
single test did not detect its mutation. `S2`'s surface was not affordable at the 180 s cap,
demonstrating a concrete cost obstacle rather than a detection outcome. Every miss, censoring and
negative result is preserved in the raw JSON.

These are matched-host local timings, not CI-derived timings. No selector outcome was read, and no
population eligibility was inferred from a selector. The result is negative evidence about the
specific bounded E1 design; it does not prove a larger comprehensive surface cannot qualify mutants.

## 4. Independent review

Pending: independent review by `openrouter/~deepseek/deepseek-flash-latest` at high reasoning. The
direct `deepseek/deepseek-flash` provider remains unavailable with 402.

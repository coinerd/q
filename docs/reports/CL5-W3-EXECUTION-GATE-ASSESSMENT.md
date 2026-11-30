# CL5 W3.3/W3.4 conditional execution gate assessment

Status: gate assessment only. No mutation qualification, W3.4 selector evaluation, production
selection or 40% claim is made here.

Assessed protocol revision: `24a4f5e03d7cfe3f0634929872c5c3bf68ee97c3` (rebased lineage); candidate
freeze SHA-256 `360657c422fea32824608d6b40247ad387b9979dab7dc29efac71f8c3e8a7b28`.

## Gates satisfied

- Revised mutant protocol independently approved and pinned: `CL5-W3-MUTANT-REVISION-DESIGN.md`.
- Deterministic generator and isolation controls reviewed: `scripts/cl5/w3-mutants.rkt`,
  `tests/test-cl5-w3-mutants.rkt`.
- Candidate manifest frozen before evaluation: 120 candidates, S1/S2/S3 = 40/40/40, four pure
  classes 26 each, 16 mixed candidates, 200 hunks. `git apply --check`, apply and reverse succeeded
  120/120; compile verification succeeded 120/120.
- Execution rules, host comparability, censoring, overhead accounting and claim boundaries are
  pre-registered. No selector outcome was observed before the candidate freeze.

## Mandatory gate that fails

W3.3 comprehensive-failure qualification cannot be completed under the available execution budget.

Every candidate must be qualified against the frozen comprehensive surface before a qualified
population can be frozen. The frozen historical control surface is 1,394 files; the measured local
C surface is 4,501.4 s and `degraded` by two timeouts, while `./qt full` on the pinned host was
killed at 3,600 s (3,733 s elapsed, exit 124). Even using the optimistic 75-minute local figure,
120 candidates require roughly 150 serial hours before any selector trial. The CI path would require
up to 120 exact-SHA dispatches; no such dispatch budget is available under the current constraints,
and no general retry is authorized.

Running only a subset would be outcome-dependent population selection and is forbidden by the
pre-registration. Substituting a smaller unregistered surface or CI-derived timings would also
invalidate the protocol. There is therefore no authorized way to reach the required N ≥ 60
comprehensive-failing cases, ≥20 per stratum and ≥12 per synthetic class at this time.

## Consequent W3.4 obstruction

W3.4 remains blocked because:

- no stage-2 qualified-population manifest exists;
- the evaluation configuration is not frozen;
- no selector/registry/admission outcome may influence population eligibility;
- the qualified population minima cannot be established without W3.3.

## Corrective scope and remaining decision

Within authorized scope the protocol, generator, candidate manifest and tests were produced and
verified. The precise obstruction is execution budget for comprehensive qualification. A valid
continuation requires either an owner-authorized CI budget for all 120 candidates or an
independently reviewed protocol revision that defines a smaller, pre-registered comprehensive
qualification surface before any outcome is observed. Neither is granted here.

No W3.3 or W3.4 result, GO/REVISE verdict, production selection or 40% claim follows.

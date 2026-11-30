# CL5 B1 consumer-detector qualification — `review-checkpoint.rkt`

Status: scoped reuse qualification, not a new extraction or registration campaign. No production
decision code, registry consumer list, admission denylist, required-CI lane or selector policy is
changed.

## 1. Existing-test investigation

`extensions/gsd/review-checkpoint.rkt` is declared as a consumer of
`extensions/gsd/delivery-retry-decision.rkt`. The shadow escalation was `no-consumer-detector`,
not a behavioural failure. Existing tests were inspected before any detector change:

- `tests/test-gsd-auto-review-integration.rkt` directly requires `resolve-review-checkpoint!`
  and exercises it against seeded journals and campaign records.
- `tests/test-gsd-auto-review-loop-contract.rkt` and
  `tests/test-gsd-auto-review-production-contract.rkt` also require the same owner, but their
  declared coverage is loop/production-contract oriented and their assertions are narrower for
  the B1 consumer boundary.
- No test declared `@covers extensions/gsd/review-checkpoint.rkt`; the coverage manifest therefore
  supplied no detector for that consumer.

Qualification decision: reuse the integration test rather than add a new detector. It already has
the broadest direct behavioural coverage of `resolve-review-checkpoint!`, is fast, is in the
default extensions suite, and is authoritative and effectful: it asserts journal counts and
campaign-wave state, not only return values.

## 2. Consumer obligations already asserted

The reused test pins:

- eligible decision: `delivery-retry-decision` returns `advance` and the typed checkpoint resolves;
- blocked decisions: malformed, partial, postmerge-stale, postmerge-missing-findings and absent
  payload rows return a refusal message and leave the journal count unchanged;
- typed-source behaviour: corrupt typed payloads are refused and the dated legacy message reader
  is not used to rescue them;
- malformed payloads: absent identity and whitespace-only findings are refused with no durable
  journal or campaign effects;
- refusal ordering: cancellation semantics are covered by the coordinator-checkpoint tests added
  in PR #10044 and remain authoritative; the integration test additionally pins the
  typed-checkpoint refusal before durable effects;
- legacy compatibility: dated human-readable review-rejection messages still authorize external
  legacy callers;
- eligibility vs authenticated durable authorization: pure `advance` eligibility alone never
  advances durable campaign state; missing attempt identity blocks before a durable marker.

No assertion was weakened or removed. The only change to the test file is the added `@covers`
declaration. `tests/.coverage-manifest.json` was regenerated from metadata.

## 3. Scope and verification

Changed detector declaration:

```
tests/test-gsd-auto-review-integration.rkt
  + ;; @covers extensions/gsd/review-checkpoint.rkt
```

Regenerated manifest entry: `tests/test-gsd-auto-review-integration.rkt` now covers
`delivery-finalize.rkt`, `delivery-coordinator.rkt`, and `review-checkpoint.rkt`. Regeneration also
restored `runner_version` to the canonical `1.00.32`; no entry was added or removed (228 before and
after). Generated README test-line/assertion counts were synced.

Evaluating the shipped contract layer at this revision for the B1 changed file now gives verdict
`covered`, zero escalations, and required tests including
`tests/test-gsd-auto-review-integration.rkt`. The previous result,
`no-consumer-detector` with `S = -1.1650134645562509`, remains preserved and is not overwritten.

This is retry-eligibility evidence only. It does not modify admission/authority tables, CI policy,
the contract registry, the scheduler, or production selection. It does not claim that the detector
is a general owner test for all review-checkpoint behaviour beyond the asserted consumer boundary.

## 4. Independent review

Pending: independent capability/closure/ownership/freshness/detection-power review at high
reasoning, followed by exact-head CI. If review requests changes, the detector declaration is
withdrawn rather than broadened.

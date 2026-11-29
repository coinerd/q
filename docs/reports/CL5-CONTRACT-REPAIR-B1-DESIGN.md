# CL5 Contract Repair Pilot B1 — retry-authorization detector

Status: implementation design for bounded pilot B1. This document does not admit a detector,
change the selector, alter required CI, schedule work, dispatch a campaign or authorize a
safety/efficiency claim.

## Objective

Separate the pure eligibility judgment for a typed review rejection from the effectful
review-checkpoint implementation without duplicating production logic. The producer of the decision
is `extensions/gsd/delivery-retry-decision.rkt`; the sole production consumer is
`extensions/gsd/review-checkpoint.rkt`, called from the real checkpoint route in
`extensions/gsd/delivery-finalize.rkt`.

The previous inline predicate in `resolve-review-checkpoint!` was replaced by one call to
`(delivery-retry-decision kind data receipt)`. The effectful resolver still loads the journal,
loads the live campaign record, checks lease/fence/retry budget inside `resolve-review-rejection!`,
writes the durable marker and persists the record. A pure `'advance` result means only **eligible to
attempt resolution**; it never advances durable campaign state by itself.

## Contract

```racket
(delivery-retry-decision kind data receipt) -> delivery-retry-decision?
```

The result has a `status` of `'advance` or `'blocked` and a finer-grained `reason` of `'eligible`,
`'kind-mismatch`, `'malformed-payload`, `'postmerge`, `'missing-findings` or `'stale-identity`.
Only `kind='review-rejected`, a hash `data`, a hash `receipt`, boolean `postmerge=#f`, normalized
non-empty findings and matching `head`, `branch`, `attempt-id` and `attempt-fence` produce
`'advance`.

Check order is fixed by the original caller: kind, payload shape, postmerge bit validity,
findings, receipt identity, then the postmerge refusal itself. A payload that is postmerge and
also stale or missing findings keeps the original combined malformed/stale class. The effectful
caller maps `'postmerge` to the existing postmerge message and all other
blocked reasons to the existing combined malformed/stale message, preserving operator-visible
behavior exactly.

## Effects and legacy compatibility

- The pure module requires only `racket/base` and `racket/string`; it contains no Git, filesystem,
  journal, subprocess, parameter or clock access.
- Findings normalization moved to the pure module and is re-provided by
  `extensions/gsd/review-rejection.rkt`, so the pure detector and effectful resolver cannot drift.
- The dated reader `review-rejection-data-from-legacy-message` remains unchanged for external and
  older coordinator callers. The production typed path passes `#:typed-source? #t` when a typed
  outcome carried data, so a corrupted typed string is rejected instead of being rescued by message
  parsing. A typed outcome with no data still uses the dated reader for legacy coordinators.
- The direct detector tests never call the dated reader and never parse human-readable text.

## Executable negatives

`tests/test-gsd-delivery-retry-decision.rkt` covers all five A1 negatives:

1. mutated operator text — unrelated message with valid typed payload still advances;
2. stale identity — each of head, branch, attempt-id and attempt-fence blocks;
3. missing findings — `#f`, empty, blank and mixed findings block;
4. absent typed payload — `#f`, a legacy-looking string and a malformed datum block without parsing;
5. accessor corruption — non-hash payload data is malformed; the integration test additionally
   injects a typed outcome whose data accessor returns the legacy message and proves it is blocked.

Postmerge refusal, kind mismatch, malformed receipt/postmerge bit, normalization behavior and
combined-mutation ordering are also pinned directly.

## Behavior equivalence and retained effects

`tests/test-gsd-auto-review-integration.rkt` retains all prior authenticated-effect tests and adds:

- a matrix comparing the pure status with the effectful resolver result and journal count for
  valid, stale, missing-findings, postmerge and absent-payload cases;
- a corrupted typed-data case proving no message parsing;
- a legacy message case proving the dated reader still authorizes;
- a case proving pure eligibility alone leaves the campaign record and journal unchanged.

The live record/cancellation/retry-budget/fence refusals inside `resolve-review-rejection!` remain
authoritative and are covered by the existing integration and production-contract tests.

## Scope limits

No entry was added to `scripts/cl5/contract-escalation.rkt`; no admission-table entry was added;
`tests/.quick-admission.rktd`, the selector, scheduler, CI workflows, timeout policy and required
checks are untouched. A1's import-only finding about `go-orchestrator.rkt` remains documented and
is not used to remove that declared consumer. The coordinator-checkpoint candidate remains a
design/test-ownership analysis only. Successful extraction is not admission; a separate reviewed
decision is still required for that.

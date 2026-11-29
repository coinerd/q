# CL5 Contract Repair Pilot B1 — shadow result

Status: observed shadow evidence only. This does **not** admit the detector, reduce required
verification, change selection, alter the contract registry, modify CI, or authorize a safety or
efficiency claim.

## Provenance

- Evaluated revision: `3e5deff4483faca68e689e220059c12cd335c274` (merged Contract Repair Pilot B1).
- Machine-readable record: `docs/reports/CL5-CONTRACT-REPAIR-B1-SHADOW.json`.
- Record SHA-256: `37ea69c6e690ee248160afe3686c006622f1a2007b1da1afd0d0bb23eabeef8a`.
- Generator: `scripts/cl5/contract-repair-b1-shadow.rkt`. It reads a tree and writes the record; it
  runs no tests and changes no policy.
- Decision module SHA-256: `a85ec8bcd1a0f16870fcd741253f1e0dbd523d724e6a2cdc6260a22819a7d69d`.
- Detector SHA-256: `cbac2d6965fe8617c046f07452bcc3f0c007a531dff95f0a2b71350870d3b513`.
- Comprehensive surface: 1,543 test files, digest
  `82684d33cc28116bb5db5bf406136fe5eadec3fd7784784eb0b7528375408b41`.

## Result

The pure decision owner is `extensions/gsd/delivery-retry-decision.rkt`. Production consumes it in
`extensions/gsd/review-checkpoint.rkt`; the real route calls that resolver from
`extensions/gsd/delivery-finalize.rkt` with the outcome kind and a typed-source guard. The shadow
record confirms both call sites and confirms that no production logic duplicates the decision.

The detector's closure contains exactly three files: the detector, the pure decision module and
the already-pure delivery-outcome value module. Capability scan hits are empty. The decision
module's only require is `racket/string`; no Git, filesystem, journal, subprocess, parameter or
clock effect is present.

All five A1 negatives are executable:

| A1 negative | Direct pure test | Recorded integration flag |
| --- | --- | --- |
| mutated operator text | yes | false (retained by equivalence assertions) |
| stale identity (four fields) | yes | false (covered by the equivalence matrix) |
| missing findings | yes | false (covered by the equivalence matrix) |
| absent typed payload | yes | false (covered by the equivalence matrix) |
| accessor corruption | false (blocked as non-hash data) | true (typed legacy-text payload is refused without parsing) |

The integration flag is marker-derived: `false` means the case label does not appear verbatim in
the integration file, not that the effect boundary is untested. The equivalence matrix named below
covers the four `false` rows.

The equivalence matrix in `tests/test-gsd-auto-review-integration.rkt` also pins combined
postmerge + stale/missing-findings mutations to the original malformed/stale refusal class, and
pins postmerge-only rejection to the distinct postmerge reason. The dated message reader still
authorizes legacy external callers. Pure eligibility alone leaves the campaign record and journal
unchanged.

## Admission classification

- Owner: `tests/test-gsd-delivery-retry-decision.rkt`.
- Classification: focused unit detector with strong detection power for the pure authorization
  boundary.
- Admission state: **rejected** — `not an admitted owner (review the table to admit it)`.
- Shadow lane: `run-comprehensive`.
- No admission-table, registry, selector, required-CI, scheduler or workflow change.
- No contract registration was added for the new module; the bridge conservatively escalates the
  unregistered change with `no-required-tests`.

A separate reviewed decision is still required before this detector could be admitted. The
observed result establishes an independently testable production decision boundary, not permission
to advance durable campaign state or to reduce verification.

## Exact-head CI history

- Run `46256789215` at `e501ca5a`: failed in two fast shards on generated-artifact drift
  (responsibility inventory and ownership matrix). Preserved, not green.
- Run `46261309744` at `71f1406c`: failed in one fast shard on a stale subsystem manifest after
  the responsibility inventory change. Preserved, not green.
- Run `46265817683` at `e9166cd170117224e2bbdeda9d2e211533bf214b`: green, 19 check-runs
  completed with 17 successes and 2 skips (`gsd-governance`, `release-readiness`), no failures.

These were fresh exact-head verifications of successively corrected commits, not retries of a
failed head under a changed policy. No required-check exception was introduced.

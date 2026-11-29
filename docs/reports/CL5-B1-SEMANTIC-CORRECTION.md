# CL5 B1 semantic correction — intentional delta

Status: narrow correction authorized by supervisor directive. Historical characterization remains in
`CL5-B1-QUALIFICATION.md`; this document records the reviewed change from that as-found behavior.

Rebaseline: `933a3f4b8def12013f1d9ff15d7167165f4e91e1`.

## 1. Identity presence

Before: `receipt-identity-matches?` used `(hash-ref h key #f)` on both sides, so absent/absent and
explicit `#f`/`#f` fields compared equal and could reach pure `'advance`.

After: each of `head`, `branch`, `attempt-id` and `attempt-fence` must be present and non-`#f` in
both the typed payload and the receipt; equality is otherwise unchanged. No new type or vocabulary
constraint is invented. The durable marker validators and trusted producer remain the authoritative
owners of text/integer/40-hex shape.

The check remains in the same position after findings and before postmerge, so refusal precedence and
combined-mutation classes are unchanged.

Direct tests in `tests/test-gsd-delivery-retry-decision.rkt` now require `blocked/stale-identity` for:
- absent identity on both sides;
- all four fields explicitly `#f`;
- a partial receipt with `#f` attempt-id/fence.

Production-boundary test `typed checkpoint refuses absent identity without durable effects` in
`tests/test-gsd-auto-review-integration.rkt` verifies a typed payload without `attempt-id` is refused
with no journal marker, unchanged campaign status and no retry effects.

## 2. Findings normalization

Before: a standalone whitespace-only string was rejected, but a list containing whitespace-only
strings was accepted.

After: the existing standalone trim rule is applied to every list member in
`normalize-review-findings`. `valid-review-findings?` in `extensions/gsd/delivery-journal.rkt` now
delegates to the same pure owner, preventing pure/durable validator divergence.

Direct tests require `blocked/missing-findings` for `'("   ")` and mixed `(list "ok" "   ")`.
`tests/test-gsd-delivery-journal.rkt` verifies the durable write port refuses the same values.
The typed checkpoint test verifies no journal marker or campaign transition occurs.

## 3. Preserved behavior

- valid strings and non-blank string lists still authorize the pure eligibility decision;
- legacy dated-message parsing remains available to external callers;
- typed string data is still refused without message parsing;
- postmerge, wrong kind, malformed payload, malformed postmerge bit and all five A1 negatives keep
  their existing classes;
- all authoritative effect guards remain outside the pure decision;
- `'advance` means retry eligibility only.

## 4. On-disk compatibility

`valid-review-findings?` also gates journal load. A pre-correction journal containing a
whitespace-only findings marker is now rejected as invalid rather than silently accepted. This is
fail-closed and grants no authorization; the legacy/JSON route that could create such a marker was a
latent defect already recorded in the qualification package. No migration or rewriting of historical
journals is performed here.

## 5. Claim boundary

This is an authorization predicate correction, not authenticated receipt provenance, durable
advancement, successful retry execution or campaign-state persistence evidence.

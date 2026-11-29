# CL5 coordinator-checkpoint decision — design and test-ownership analysis

Status: analysis only. No second extraction, implementation, test addition, admission change,
registry change, selector change or CI change is authorized or performed here.

Revision analyzed: `bfb38330294961febbfe0c2a464ea4b61389dabe`.

## Existing owner

`coordinator-checkpoint-decision` already exists as a pure *function* in
`extensions/gsd/delivery-finalize.rkt` and is consumed by `run-coordinator-checkpoint`. It must not
be reimplemented. The supporting predicate `delivery-journal-advanced?` is also already exported.

```racket
(coordinator-checkpoint-decision outcome-kind before after cancelled)
;; -> 'cancelled | 'advance | 'blocked
```

Decision order:

1. `cancelled` wins unconditionally.
2. `'ok` advances only when `(delivery-journal-advanced? before after)`.
3. `'review-infra-retry` advances under the same snapshot predicate. The route separately gates
   the real counter bump; the decision itself does not inspect the counter.
4. Every other kind, including `'delivered`, typed stops and unknown kinds, is blocked.

`delivery-journal-advanced?` is deliberately shallow:

```racket
(and (hash? after) (not (equal? before after)))
```

It judges the two snapshots it is given. It does not read a journal, write a journal, verify an
attempt receipt, authenticate a Verify result or advance campaign state.

## Observed progress is not proof of durable progress

The decision's `before` and `after` values are observations supplied by the caller. A caller that
fabricates a different `after` hash can make the pure decision return `'advance` while no journal
write occurred. That is not a defect in the decision; it is the boundary that must be stated by
tests and by any future detector claim.

Authenticated progress requires all of the following outside the decision:

- `delivery-journal-snapshot` reading the durable journal before and after the coordinator effect;
- the coordinator's own journal transition and attempt/fence guards;
- the campaign record, cancellation and retry-budget checks in the effectful route;
- the caller's persistence of any resulting campaign state.

A detector that only sees `before`/`after` can assert "these observed snapshots differ". It cannot
assert "the journal was actually updated and authenticated".

## Test ownership analysis

### As currently located

The function lives in `extensions/gsd/delivery-finalize.rkt`, whose dependency closure is large and
effectful. A direct test requiring that module cannot be a lightweight admitted owner. No admission
change is proposed, and no test file is added by this analysis.

### Pure behavior to pin if a future owner is authorized

A future pure owner (or a separate pure module exporting the same behavior) should have direct
negative controls for:

- cancellation precedence over an otherwise advancing `'ok`;
- `'ok` with `before == after` is blocked;
- `'ok` with `after` not a hash is blocked;
- `'ok` with `before = #f` and a hash `after` is advance;
- `'review-infra-retry` with `before == after` (no journal transition) is blocked;
- `'delivered`, typed stops and unknown kinds are blocked by the decision itself;
- a fabricated different `after` hash is classified as advance by the pure decision while the real
  journal remains unchanged. This control proves the semantic limit of the detector.

### Effect-boundary tests that must remain authoritative

The existing broad tests in `tests/test-gsd-delivery-runtime.rkt`,
`tests/test-gsd-delivery-finalize.rkt`, `tests/test-gsd-auto-review-integration.rkt` and related
orchestration tests continue to own:

- real snapshot changes from an authenticated coordinator effect;
- no re-entry when a coordinator claims progress without a durable transition;
- review-infra retry budget consumption and refusal;
- cancellation, lease, fence and campaign-record persistence.

Those tests are not candidates for lightweight admission merely because they assert a value that
looks pure.

## Negative-control distinction for the required proof

A credible future test pair must include both halves:

1. A pure decision control: fabricated `after` produces `'advance`, proving the decision is a value
   classifier over observed input only.
2. An effect control: a coordinator returning a fabricated progress claim without a durable write
   leaves the on-disk journal, campaign record and retry counters unchanged, and the loop blocks.
   The route re-reads snapshots itself, so a fabricated `after` value is not injected at the effect
   boundary.

Only genuine caller-supplied, durably-read snapshots may be used to claim observed progress; even
then the claim is about observed journal state, while the authenticated write remains owned by the
effect boundary.

## Recommendation

Hold implementation and admission. The existing function is already the correct decision owner;
the missing work is a tested statement of its boundary and, only under a separate authorization, a
pure module boundary that makes direct lightweight ownership possible. Until then the
coordinator-checkpoint contract should remain covered by broad effect tests and must not be used as
evidence for reduced verification.

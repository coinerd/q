# CL5 coordinator-checkpoint — coverage assessment and test design

Status: assessment and design only. No second decision implementation, extraction, admission,
registry, selector, CI or scheduler change is performed.

Qualification revision: `f499c57ac72c84002759cad80c90d9cfd390c303`.

## 1. Owner and decision semantics

The existing owner is `coordinator-checkpoint-decision` in
`extensions/gsd/delivery-finalize.rkt:241-249`. It must not be reimplemented.

- `cancelled` wins unconditionally.
- `'ok` and `'review-infra-retry` return `'advance` only when
  `delivery-journal-advanced?` is true.
- `'delivered`, typed stops and unknown kinds return `'blocked`.

`delivery-journal-advanced?` (`delivery-finalize.rkt:293-294`) is
`(and (hash? after) (not (equal? before after)))`. It compares observed values only. It does not
read or write a journal, verify an attempt receipt, inspect the retry counter or advance campaign
state.

`delivery-journal-snapshot` (`delivery-finalize.rkt:298-300`) converts unreadable journals to `#f`.
The real route re-reads snapshots around the effect (`delivery-finalize.rkt:592,647`), so a caller's
fabricated progress value cannot be injected as an `after` snapshot.

## 2. Paired controls

### Pure control — semantic limitation

Direct classification with fabricated snapshots demonstrates the decision's semantic limit:

| Input | Expected pure result |
| --- | --- |
| `(coordinator-checkpoint-decision 'ok (hash 'a 1) (hash 'a 2) #f)` | `'advance` |
| equal `before`/`after` hashes | `'blocked` |
| `'ok` with a non-hash `after` | `'blocked` |
| `'review-infra-retry` with equal hashes | `'blocked` |
| `cancelled #t` with an otherwise advancing pair | `'cancelled` |
| `'delivered` with an advancing pair | `'blocked` |

This control proves only that the classifier judges a supplied snapshot difference. It must not be
described as proof of durable journal progress.

### Effect control — no durable transition

The paired effect control must install a coordinator that returns a fabricated `'ok` or
`'review-infra-retry` progress claim while performing no journal write. It must assert:

- durable `before` and `after` journal snapshots are equal;
- `stage`, `review-infra-count` and `review-rejection-count` are unchanged;
- campaign wave status and attempt count are unchanged;
- the route reports `wave-blocked` and performs no `on-advance`, rerun or outbox effect.

The route re-reads snapshots itself, so this is a fabricated progress claim, not an injected
fabricated snapshot value.

## 3. Existing coverage by obligation

| Obligation | Existing evidence | Assessment |
| --- | --- | --- |
| Cancellation precedence | `tests/test-gsd-campaign-decision.rkt:180-196`, `tests/test-gsd-campaign-decision-pure.rkt:65-74`, `tests/test-gsd-auto-review-integration.rkt:151-168`, `tests/test-gsd-delivery-runtime.rkt:453-474` | established for campaign/readback paths; pure checkpoint cancellation precedence is not directly pinned |
| Authenticated snapshot acquisition | `extensions/gsd/delivery-coordinator.rkt:243-262`, `tests/test-gsd-author-repair-go.rkt:476-484`; absent snapshot blocked in `tests/test-gsd-campaign-decision.rkt:325-343` and `tests/test-gsd-delivery-runtime.rkt:236-264`; corrupt journal load fails closed in `tests/test-gsd-delivery-journal.rkt:78-88` | real change and absent-snapshot cases covered; corrupt checkpoint readback and journal-present-but-unchanged cases are not directly pinned |
| Retry-budget ownership | `tests/test-gsd-author-repair-go.rkt:462-484` pins durable count 1→2, limit refusal and reset; `tests/test-gsd-auto-review-integration.rkt:193-210` pins review-infra separation | genuine budget behavior covered; unchanged counters after a fabricated claim are not asserted |
| Fencing | `extensions/gsd/delivery-coordinator.rkt:280-291,349-361`; `extensions/gsd/delivery-receipt.rkt:120-150`; `tests/test-gsd-delivery-runtime.rkt:369-393`; `tests/test-gsd-author-repair-go.rkt:76-222` | established at the effect owners; the decision has no fence input by design, so no checkpoint-level duplicate is needed |
| Persistence | `extensions/gsd/delivery-journal.rkt:30-84`; `tests/test-gsd-auto-review-integration.rkt:83-90,169-191,285-294`; `tests/test-gsd-auto-review-loop-contract.rkt:506-535`; `extensions/gsd/campaign-repository.rkt:105-125` | durable transitions covered; byte-unchanged state after a fabricated claim with a seeded journal is not asserted |
| Decision classification | Effect-level only: `tests/test-gsd-delivery-runtime.rkt:236-280,283-295`; `tests/test-gsd-author-repair-go.rkt:462-484`; `tests/test-gsd-auto-review-integration.rkt:193-210` | no direct test imports the pure function; the fabricated-different-snapshot case is untested |

Conclusion: broad tests already own cancellation, fencing, retry-budget and persistence at their
authoritative effect boundaries. They do not pin the pure classifier's semantic limitation or the
journal-present-but-unchanged effect control.

## 4. Minimum missing test design

No new decision implementation is needed. The smallest useful additions are:

1. In an existing broad test file that already requires `delivery-finalize.rkt` (for example
   `tests/test-gsd-delivery-finalize.rkt`), add the six pure-control rows from section 2. Label
   them explicitly as semantic-limit characterization, not durable-progress proof.
2. Strengthen the fabricated-progress case in `tests/test-gsd-delivery-runtime.rkt` by seeding a
   durable journal, capturing `before`, invoking a coordinator that writes nothing, and asserting
   the effect-control invariants from section 2.

Optional and not required for the minimum: corrupt-journal readback and cancellation-mid-coordinator
tests. Those duplicate effect-owner obligations and should be added only if an owner requires
checkpoint-local coverage.

## 5. Extraction and admission boundary

If the coordinator classifier is ever proposed for lightweight admission, the smallest justified
extraction would move `delivery-journal-advanced?` and `coordinator-checkpoint-decision` into a pure
module and re-export them from `delivery-finalize.rkt` for production compatibility. That is a
separate, not-yet-authorized change. Until then the classifier remains covered by broad effect
tests and must not be used as evidence for reduced verification.

## 6. Claim boundary

The pure control demonstrates a semantic limitation only. The effect control demonstrates that a
fabricated claim cannot advance durable state. Neither establishes authenticated receipt provenance,
successful coordinator execution or campaign-state advancement from pure classification alone.

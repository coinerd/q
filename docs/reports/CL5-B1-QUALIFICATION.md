# CL5 Contract Repair B1 — detector qualification package

Status: qualification evidence and proposal only. No contract registration, admission-table change,
required-CI change, selector change, scheduler change, W3.3 execution, W3.2 campaign or production
selection is authorized or performed.

Qualification revision: `f499c57ac72c84002759cad80c90d9cfd390c303`.
Inherited implementation revision: `3e5deff4483faca68e689e220059c12cd335c274`.

## 1. Rebaseline and evidence pins

Current `main` and the qualification base are both `f499c57a`. Verified pins:

| Evidence | Pin | Verified |
| --- | --- | --- |
| B1 implementation merge | `3e5deff4` | present in `main` ancestry |
| B1 shadow-result merge | `bfb38330` | present in `main` ancestry |
| Coordinator analysis merge | `f499c57a` | current base |
| Shadow JSON SHA-256 | `37ea69c6e690ee248160afe3686c006622f1a2007b1da1afd0d0bb23eabeef8a` | matches file |
| Shadow decision digest | `a85ec8bcd1a0f16870fcd741253f1e0dbd523d724e6a2cdc6260a22819a7d69d` | matches decision module |
| Implementation exact-head CI | `46265817683` | green, preserved |
| Result exact-head CI | `46271785085` | green |
| Analysis exact-head CI | `46275131644` | green |

Authority-table pins at base and in this qualification tree are identical:

- `scripts/cl5/contract-escalation.rkt` SHA-256
  `869317acc9e48462295e9c29ae551bd91977162d64ae759d9d188bf73d463b4f`.
- `tests/.quick-admission.rktd` SHA-256
  `d7b58e08e2faeb868e72ab8e8882a5a40b7ba13eb6ddc5581faf3db524e4b88b`.

No authority table was modified.

## 2. Authoritative production ownership and obligations

The sole production decision owner is `extensions/gsd/delivery-retry-decision.rkt:42-61`. It is a
pure value classifier; it reads no journal, file, subprocess, parameter, clock or network state.
Its only require is `racket/string`.

Provider obligations:

- decide only from `kind`, typed `data` and an already-observed `receipt`;
- preserve the existing check order: kind, payload shape, postmerge bit validity, findings, receipt
  identity, then postmerge refusal;
- return `'advance` only as eligibility to attempt resolution, never as durable advancement.

Consumer obligations:

- `extensions/gsd/review-checkpoint.rkt:91-105` supplies the receipt from the durable journal and
  keeps all resolution, persistence, lease and fencing effects outside the decision;
- `extensions/gsd/delivery-finalize.rkt` invokes the checkpoint on the real route with the actual
  outcome kind and `#:typed-source?` guard;
- `extensions/gsd/review-rejection.rkt:132` shares the same findings normalization owner;
- the legacy dated-message reader remains available to external callers, while typed string data
  is refused without message parsing.

## 3. Boundary finding 1 — `#f` identity defaults

### Pure-module behavior

`receipt-identity-matches?` (`delivery-retry-decision.rkt:42-44`) uses
`(hash-ref data key #f)` on both sides. Therefore absent/absent and explicit `#f`/`#f` compare
equal. With non-empty findings and `postmerge #f`, the pure decision returns
`'advance 'eligible` for:

- a payload with no identity keys against an empty receipt;
- a payload with all four identity fields set to `#f` against an empty receipt;
- a partial receipt (`head`, `branch`) against a payload whose `attempt-id`/`attempt-fence` are `#f`.

These cases were characterized in the qualification baseline and are retained in §8; the executable
tests at the corrected revision now pin the reviewed semantic delta rather than the as-found result.

### Historical behavior

The same conjunction and the same `#f` defaults existed inline at
`c99bee20:extensions/gsd/review-checkpoint.rkt:74-81`. B1 moved the check verbatim and did not
introduce the asymmetry. The behavior dates to `d68fd52e`.

### Intended contract semantics

A1 states that all four named identity facts must match the receipt
(`docs/reports/CL5-ADMISSION-GAP-A1.md`). Absence-equality is not contemplated and is weaker than
the stated contract. No source or report documents missing identity keys as acceptable.

Classification: **latent defense-in-depth gap in a pure lower-bound validator**, not a B1
regression. Changing it would alter an authorization predicate and requires a separately reviewed,
explicitly scoped owner decision.

### Reachable production behavior

Current production has multiple independent gates before the pure result can authorize an effect:

1. `delivery-journal.rkt:84-91` validates receipt shape, including 40-hex `head`;
2. `delivery-receipt.rkt:779-784` refuses a delivery ladder attempt with `'unbound-attempt` when
   the receipt lacks a string attempt-id and exact nonnegative fence;
3. `scripts/gsd-delivery-auto-review.rkt:353-366` (`receipt-for-review`) requires a nonblank
   attempt-id and integer fence before a `review-rejected` effect can be produced;
4. replayed rejection markers are validated by `delivery-journal.rkt:111-129`;
5. `review-rejection.rkt:148-150` refuses a missing expected attempt identity;
6. `delivery-journal.rkt:519-536` refuses missing or mismatched identity at the durable write port.

An executable negative control in `tests/test-gsd-auto-review-integration.rkt` calls
`record-review-rejection!` with `#:expected-attempt-id #f` and verifies an exception refusal with zero
journal markers and unchanged campaign state.

Reachable wrinkle: a legacy JSON envelope that omits `attempt-id` is refused by the pure identity
check when the durable receipt carries a real attempt-id. Against an attempt-less receipt the pure
check can say advance, but `review-checkpoint.rkt:103` uses `hash-ref` without a default and raises a
raw exception string before the effect boundary is reached. This is characterized as historical
behavior only; no silent fix is made.

## 4. Boundary finding 2 — whitespace-only findings

### Pure-module behavior

`normalize-review-findings` (`delivery-retry-decision.rkt:35-40`) trims a standalone string, but
its list branch tests only `(positive? (string-length f))`. Therefore:

- `"   "` is rejected;
- `'("   ")` is accepted;
- a full typed payload with `'findings '("   ")` returns `'advance 'eligible`.

This asymmetry is retained in the qualification baseline; the executable tests at the corrected
revision pin the reviewed semantic delta.

### Historical behavior

The function was introduced in `d68fd52e` with this exact asymmetry and B1 moved it verbatim.
`valid-review-findings?` (`delivery-journal.rkt:109-110`) uses the same untrimmed list rule. No
precondition or design note permits whitespace-only findings; the prose says blank findings never
authorize a retry.

### Production behavior

The trusted producer rejects whitespace-only findings with trim at
`scripts/gsd-delivery-auto-review.rkt:463-472`, and the dispatch injection path applies the same
trim rule at `extensions/gsd/review-dispatch.rkt:116-120`. The legacy/JSON envelope route can still
carry a list that never passed those gates, and the durable marker validator accepts it.

Classification: **latent defect in a defense-in-depth lower-bound validator, masked by an
undocumented trusted-producer precondition**, not a B1 regression. A semantic correction would
change both the pure decision and the durable marker validator and requires a separate owner
decision.

## 5. Qualification matrix

| Requirement | Evidence | Status |
| --- | --- | --- |
| Authoritative production owner | `delivery-retry-decision.rkt:42-61`; real call site in `review-checkpoint.rkt` | satisfied |
| Provider obligations | pure module, check order, eligibility-only result | satisfied |
| Consumer obligations | checkpoint supplies receipt and owns effects; finalize supplies kind and typed-source guard | satisfied |
| Exact detector ownership | `tests/test-gsd-delivery-retry-decision.rkt` | satisfied, unadmitted |
| Five A1 negatives | shadow record `negatives`; direct/integration tests | satisfied |
| Additional identity boundary cases | new characterization tests | satisfied as as-found behavior |
| Additional findings boundary cases | new characterization tests | satisfied as as-found behavior |
| Capability/transitive closure | three files, zero capability hits, single `racket/string` require in shadow record | satisfied at pinned revision |
| Evidence freshness | decision module and authority tables unchanged; detector test changed by qualification tests | freshness limit documented |
| Retained effectful integration | broad integration suite retained; new journal-port negative control added | satisfied |
| Fallback | admission `rejected`, shadow lane `run-comprehensive` | satisfied |
| Independent review | recorded on PR after review | pending in this package |
| Claim scope | retry eligibility only | enforced |

## 6. Evidence freshness and invalidation

The shadow record remains byte-valid for its pinned implementation revision `3e5deff4`. The
qualification tests changed `tests/test-gsd-delivery-retry-decision.rkt` SHA-256 from
`cbac2d6965fe8617c046f07452bcc3f0c007a531dff95f0a2b71350870d3b513` to
`4698a7115bf264d6bbfedc1adf3a3bec05fe013b1d301eb51dbfbdb353933552`; the decision module digest remains
`a85ec8bcd1a0f16870fcd741253f1e0dbd523d724e6a2cdc6260a22819a7d69d`. If admission is later
authorized, regenerate the shadow record on the approved head and verify the new detector digest
before any real-selector shadow.

## 7. Claim boundary

This package establishes that the pure decision is a production-owned retry-eligibility classifier.
It does **not** establish authenticated receipt provenance, durable advancement, successful retry
execution, campaign-state persistence, reduced verification, safety, an efficiency gain or the 40%
hypothesis. Comprehensive fallback remains in force.

---

## 8. Applied semantic correction

The two historical boundary findings are intentionally corrected at the corrected revision described
in `CL5-B1-SEMANTIC-CORRECTION.md`. Absent or explicitly `#f` identity fields now require
`blocked/stale-identity`, and whitespace-only strings inside findings lists require
`blocked/missing-findings`. The durable finding validator delegates to the same normalized owner.
Refusal precedence, legacy compatibility and authoritative effect guards are unchanged. Historical
as-found behavior remains documented above and must not be rewritten as the intended contract.

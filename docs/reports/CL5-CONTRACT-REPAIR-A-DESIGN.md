# CL5 Contract Repair Pilot A — `delivery-outcome.rkt`

Status: **isolated pilot design and declaration**. No production selector, required CI, admission
table, scheduler, timeout, workflow, campaign or mutation execution is changed.

## Scope

- Provider: `extensions/gsd/delivery-outcome.rkt`.
- Direct dependent: `extensions/gsd/delivery-coordinator.rkt`.
- Re-provided accessors also consumed by: `extensions/gsd/go-orchestrator.rkt`,
  `extensions/gsd/delivery-finalize.rkt`.
- Admitted detector: `tests/test-gsd-delivery-stop-decision.rkt`.
- Non-registered executable negative controls: `tests/test-cl5-contract-repair-a-controls.rkt`.
- Decision checks: `tests/test-cl5-contract-repair-a.rkt`.

The declaration names the three semantic consumers above, not every transitive re-export edge.
Modules that only receive the public API through broader re-export chains are not claimed as
independently verified by this pilot.

## Behavioral contract

### Constructors and value semantics

- `(delivery-outcome kind [message ""] [data #f])` returns a pair whose `car` is `kind`.
- When `data` is `#f`, the value is the legacy cons pair `(kind . message-text)`.
- When `data` is non-`#f`, the value is the three-element list `(kind message-text data)`.
- A non-string `message` is rendered with `format "~a"`; message access always returns a string.
- `delivery-outcome?` checks only the shape that the accessors need: a pair whose `car` is a symbol
  and whose message position is a string. It deliberately does **not** validate the typed payload;
  payload validation belongs to the producing controller and consuming decision paths.

### Accessors and invariants

- `delivery-outcome-kind` returns the symbol tag.
- `delivery-outcome-message` returns the string at the message position.
- `delivery-outcome-data` returns the typed payload for the three-element form and `#f` for the
  legacy form. Retry authorization reads this hash, never the human-readable message.
- Values are plain immutable data; no I/O, parameters, clock, journal or repository state is read.

### Stop classification

`delivery-stop-outcome` is the single pure classifier for typed controller effect results:

| Kind | Result |
| --- | --- |
| `ok` | `#f`; the caller alone performs the authenticated journal advance |
| `awaiting-review` | outcome with payload `reason`, or the configured fallback/default reason |
| `review-rejected` | outcome whose typed payload is retained by identity and whose message is `review-rejected: <JSON>` |
| `review-infra` | outcome with payload `reason`, or the configured fallback/default reason |
| `retryable` | outcome with payload `reason`, or the configured fallback/default reason |
| any other kind | `blocked`; `#:blocked-message` wins verbatim when supplied, otherwise reason/fallback/default |

`#:reason-fallback` replaces defaults but never overrides an explicit payload `reason`. The classifier
returns a fresh outcome value and never mutates its payload.

### Display boundary

`review-rejected-message` renders the exact legacy external envelope `review-rejected: ` followed by
lossless `jsexpr->string` output. The admitted detector pins the prefix and lossless rendering, which
also protects the dated legacy reader in `extensions/gsd/review-checkpoint.rkt`. That reader is an
integration concern, not a declared `require` consumer; changes to it remain outside this contract.

## Executable verification

The admitted detector was extended with constructor/predicate/accessor and lossless-rendering tests.
It now has nine focused checks. A separate diagnostic test copies the detector and provider into a
temporary tree and proves that four realistic violations make the admitted detector fail:

1. `'ok` is classified as an outcome (would bypass the authenticated effect boundary).
2. `review-rejected` drops its typed payload (would force authorization through message parsing).
3. an explicit payload reason is ignored (would break preflight/operator diagnostics).
4. the legacy envelope prefix changes (would break the external operator contract).

Each control verifies that the mutation applies before asserting detector failure. Repository source
is never mutated.

## Provider and consumer obligations verified

- The provider emits only the value shapes and classifications above; all effects remain in the
  coordinator. `'ok` is deliberately not classified here.
- `delivery-coordinator.rkt` imports and re-provides the same identifiers, calls
  `delivery-stop-outcome` for typed controller stops, and constructs `'ok`/`'delivered` outcomes only
  after its own authenticated effects. Those effect guarantees remain in coordinator tests.
- `go-orchestrator.rkt` and `delivery-finalize.rkt` consume the re-provided accessors for control
  flow and retry decisions; their declared detectors are part of the contract's required set.
- Coordinator fence rechecks, journal writes, receipts, leases, remote publication and reviewer
  transport failures are **not** claimed by this pure contract and must remain in coordinator and
  integration tests.

## Declaration and shadow evaluation

A `protocol` entry was added to the isolated `scripts/cl5/contract-escalation.rkt` registry. Its
consumer set is the three modules above and its test is the admitted detector. For a provider-only
change the bridge reports `covered` with 18 existing required tests and no missing required files.
Changes to the coordinator, `review-checkpoint.rkt`, or shared-state modules continue to escalate.

The shadow script records both the bridge instruction and a conservative admission overlay. The
provider detector is freshly admitted; the coordinator/orchestration detectors are declared and
exist but are not in the admission table. The shadow lane therefore preserves the comprehensive
fallback for that unresolved admission effect. This is an evaluation-only observation, not a
production selection decision, efficiency result, safety claim or 40% claim.

## Limits

- The lexical `require` graph reports one direct dependent; semantic consumers were added by source
  inspection, not by a proof of all possible re-export users.
- The detector proves the listed boundary behaviors, not entire program correctness. Full W3.3
  mutation execution remains held.
- No repair is made to `delivery-coordinator.rkt`, scratch state, journals, leases or admission
  policy. Those remain separate architecture work.

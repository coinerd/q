# Wave-integrity permanence rehearsal — v1.02.04 W6

Issue #10191 · milestone #910 · plan-id
`96ff1ea7467a2edad72106b6429beba55e7919b04bbda6c422e7f0b088fc8a68`

## Purpose

Prove permanence of the frozen wave-delivery integrity register on the v1.02.04
tree: the defects that blocked v1.00.30 W4 are refused by shipped machinery on
injected inputs, with no injection passing silently. The verdict is
machine-checkable and bound, so it cannot be inherited by a later wave that edits
the register.

## Method

`scripts/ci/inject-wave-defect.rkt` is the injection harness. For every register
row F1–F13 it builds a scratch fixture and runs the shipped guard against the
injection. A row is `refused` only when the guard's own typed refusal is
observed, under the dispatch signal recorded in the matrix. Negative controls
require a clean synthetic wave to be accepted and a missing-guard run to report
`guard-missing` for every row.

`artifacts/wave-delivery-integrity/v1.02.04-w6/injection-matrix.json` is the
canonical generated record. `raw/injection-matrix-gen.py` regenerates it and the
directory's `SHA256SUMS` byte-identically, apart from the rehearsal head, which
is necessarily the generation-time tip rather than the commit that contains the
artifact.

## Result — verdict `PERMANENT`

Rehearsal head `cee65de2c22a1e1eb83a455dd3dda032ba18b507` (re-stamped by the
generator to its generation-time tip). Register digest
`4ce067d627506b3b…` over the frozen 13-row failure register; every released
version's `v*-w0` register is a byte-identical frozen copy. The v1.02.04
rehearsal was re-executed on this tree, not inherited: the harness, owner suites,
frozen register, reproduction artifact and generator inputs are byte-identical to
the v1.02.03 rehearsal inputs, so `rehearsal-inputs-digest` remains
`d331d46619e159af…` and the fresh run re-observed the same `PERMANENT` verdict.

| Row | Guard family | Observed outcome |
| --- | --- | --- |
| F1 | workflow/action invocation contract | `unknown-flag` refused |
| F2 | evidence digest bind | `digest-mismatch` refused |
| F3 | strict wave gate | `head-binding-mismatch` refused |
| F4 | evidence-only record commit | `impure-record-commit` refused |
| F5 | delivery receipt | unpublished branch reports `remote-pending` |
| F6 | native API / read-ladder owner suites | mutated routes refused |
| F7 | artifact provenance lint | `provenance-drift` refused |
| F8 | typed failure classification | `remote-ref-missing` classified |
| F9 | completion with delivery proof | `delivery-pending-cannot-complete` refused |
| F10 | completion outbox invariant | `outbox-leads-record` refused |
| F11 | merge approval owner suite | weakened approval refusal rejected |
| F12 | strict gate placeholders | `placeholder-evidence` refused |
| F13 | frozen snapshot binding | `frozen-contract-stale` refused |

All 13 rows are refused, every clean control is accepted, and the missing-guard
control is detected.

## Binding and invalidation

`injection-matrix.json` records the frozen register digest, reproduction digest,
row count, rehearsal head, every rehearsal input digest and both controls. The
adversarial test recomputes the matrix and requires byte-identity apart from the
head, verifies the report names that head, verifies the head is a full commit
SHA present in the repository, and checks the recorded input digests against the
current files. A stale matrix or stale report therefore fails rather than ships.

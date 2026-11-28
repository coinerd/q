# CL5 contract-coverage gap diagnosis — read-only report

Status: **diagnosis only**. No contract declaration, test, selector, scheduler, CI policy or run was
changed. The original selector-origin selections, escalations and classifications are preserved.

## Inputs

- Inspected revision: `6690a3c76cff250e7ca9a97eedfaf436b60c7872`.
- Frozen selector-origin workload SHA-256:
  `d3b805b219edca9066e1dad17b0e0f0306552d23ab5427366171194ffe9bc585`.
- Accepted selector-origin result SHA-256:
  `d9da1c710869b85425eefc4aa0da0eed2bf425126a4f489a3d25ac76a8aefd2d`.
- Machine-readable diagnosis SHA-256:
  `4309e50f264788c9dffd075d553fd06d312ccb7483666ab9ad01226425fe1b7a`.
- The diagnosis script (`scripts/cl5/contract-coverage-diagnosis.rkt`) reads the integrated contract
  layer, coverage manifest and quick-audit admission table. It invents no contract and selects no
  test. Dynamic-dependency evidence is a conservative lexical scan for actual call forms; no
  `dynamic-require`/`eval`/namespace call was found in the changed modules or their direct
  dependents.

## 1. Independently testable behavioral boundaries

| Module | Boundary assessment | Basis |
| --- | --- | --- |
| `extensions/gsd/wave-status.rkt` | **Strong, pure vocabulary boundary.** | Owns the canonical status/marker vocabulary and typed rejection of unknown spellings; no I/O. |
| `extensions/gsd/projection-kernel.rkt` | **Strong, pure transform boundary.** | Pure text transforms over plan/wave/state documents; intentionally no filesystem or runtime imports. It is the missing detector for D5's consumer set. |
| `extensions/gsd/supplemental-disposition-decision.rkt` | **Strong, pure decision boundary.** | Transitive closure is `{racket/base}`; purity test already declares the invariant. |
| `extensions/gsd/delivery-outcome.rkt` | **Strong, pure value boundary.** | Constructor/accessors plus pure stop classifier; authenticated effects explicitly remain in the coordinator. Existing detector is an admitted owner. |
| `extensions/gsd/responsibility-inventory.rkt` | **Data-consistency boundary, not runtime behavior.** | Machine-readable effect inventory consumed by static tests; changes alter audit evidence rather than a runtime provider contract. |
| `tools/scratch.rkt` | **Shared-state trust boundary, not component-local.** | Per-session allocation registry, canonical path containment, trusted IPC propagation and fail-closed symlink/mode checks span tools, runtime and sandbox. |
| `extensions/gsd/delivery-coordinator.rkt` | **Orchestration boundary with global state.** | Journal, campaign record, leases, fences, receipts and external controller effects; fan-in 3. |
| `extensions/gsd/supplemental-evidence-disposition.rkt` | **Adapter with global authority/lease state.** | Campaign lease, journal, receipt, evidence authority and controller effects around a pure decision core. |

## 2. Provider/consumer contracts that already exist

The integrated registry has only two declared contracts:

- `extensions/gsd/wave-status.rkt` — vocabulary contract with eight declared consumers and one
  contract test (`tests/test-gsd-wave-status.rkt`).
- `util/error/errors.rkt` — shared-state contract with two declared consumers and
  `tests/test-browser-errors.rkt`; it currently escalates for partial consumers and missing consumer
  detectors.

None of the other changed components has a registry entry. This is a **selector-applicability gap**:
several modules have `@covers` detectors in the coverage manifest, but the contract layer's decision
only derives `required` from registry entries, so unmatched modules emit `no-required-tests`.

## 3. Existing tests that could serve as executable detectors

Declared detectors are candidates, not proof of detection. The diagnosis records manifest source,
audited-owner status and admission state for each.

| Module | Declared detectors | Audited / admitted |
| --- | --- | --- |
| `wave-status.rkt` | `test-audit-v09945-w3-gsd.rkt`, `test-gsd-wave-status.rkt` | neither is a current admitted owner |
| `projection-kernel.rkt` | none | none |
| `responsibility-inventory.rkt` | `test-gsd-responsibility-inventory.rkt` | not admitted |
| `supplemental-disposition-decision.rkt` | `test-gsd-supplemental-disposition-decision-purity.rkt`, `test-gsd-supplemental-disposition-decision.rkt` | not admitted |
| `supplemental-evidence-disposition.rkt` | `test-gsd-supplemental-preserved-integration.rkt` | not admitted |
| `tools/scratch.rkt` | none | none |
| `delivery-coordinator.rkt` | five declared detectors including `test-gsd-delivery-coordinator.rkt` | none admitted |
| `delivery-outcome.rkt` | `test-gsd-delivery-stop-decision.rkt` | admitted |

Only an admitted, executable test can be proposed as a detector. Whether it detects a violation
still requires the W3.3 mutation challenge; it is not established by `@covers` metadata.

## 4. Why each frozen case escalated

- **D5 (`wave-status.rkt`).** Registry matched, fan-in 8, 23 required tests. Escalation is
  `no-consumer-detector`: declared consumer `projection-kernel.rkt` has no `@covers` detector. This
  is a missing metadata/detector gap on an otherwise genuine pure-vocabulary contract.
- **`ec88d463`.** Three changed modules, no registry entries. All three have declared detectors
  (one, two and one respectively), but none is a current admitted owner. The layer emits
  `no-required-tests`; this is primarily
  a registry/metadata applicability gap, with admission freshness a second gap.
- **`5a6dd759` (`tools/scratch.rkt`).** Fan-in 8, no registry entry, no declared detector. The layer
  records both `unmapped-contract` and `no-required-tests`. The module is a genuine per-session
  global trust boundary; adding a superficial declaration would not make it component-local.
- **`f264b06d`.** `delivery-coordinator.rkt` is an unmapped fan-in-3 orchestration module with five
  declared but unadmitted detectors; `delivery-outcome.rkt` has one admitted detector but no registry
  entry; `responsibility-inventory.rkt` has a declared but unadmitted detector. The result is mixed
  metadata applicability plus genuinely coupled orchestration.

No case escalated because of a dynamic dependency call or an unparseable graph. Missing/malformed
evidence and global coupling are the two distinct causes.

## 5. Candidates for a reviewed contract repair

These are **candidates only**; no declaration or test change is authorized by this report. Each
would require a concrete executable detector and independent review before adoption.

1. **`projection-kernel.rkt` as D5's missing consumer detector.** Natural owner:
   `tests/test-gsd-wave-status.rkt` or a dedicated pure projection-contract test. Must demonstrate
   that a wave-status vocabulary violation is detected through projection output.
2. **`delivery-outcome.rkt` as a component-local contract.** It already has an admitted detector
   (`test-gsd-delivery-stop-decision.rkt`) and a documented pure boundary. The open question is
   whether changes to the coordinator's outcome surface are genuinely local or always coupled to
   effect execution.
3. **`supplemental-disposition-decision.rkt` as a pure decision contract.** It has explicit purity
   invariants and two declared tests; admission and provider/consumer framing must be repaired
   before any reduced selection is considered.
4. **`responsibility-inventory.rkt` as a data-consistency contract.** Only if reviewers agree that
   the detector protects a real invariant, not merely that a generated artifact changed.

Not candidates for a metadata-only repair: `tools/scratch.rkt`, `delivery-coordinator.rkt` and
`supplemental-evidence-disposition.rkt`. They require architectural decomposition or explicit
cross-component contracts before local verification can be defensible.

## Scope and conclusion

This diagnosis supports the owner's distinction: making the selector choose fewer tests is not the
objective; making components independently verifiable is. The high escalation rate has two causes —
repairable contract/detector metadata on genuinely pure modules, and genuine cross-component coupling
on orchestration and shared-state modules. Do not add declarations merely to obtain `covered`
verdicts. W3.3 mutation execution remains held; any repair must first be independently reviewed and
then challenged by representative defects before a new cost measurement is considered.

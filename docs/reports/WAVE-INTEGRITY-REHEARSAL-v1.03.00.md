# Wave-integrity permanence rehearsal — v1.03.00 W6

Issue #10258 · milestone #917 · the wave-delivery integrity register remains
byte-identical to the frozen copy carried forward from historical v1.02.09
(see `docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.03.00.md`).

## Purpose

Re-execute the permanence rehearsal on the v1.03.00 tree: the thirteen frozen
register rows F1–F13 must still be refused by the shipped guards on injected
inputs, with no injection passing silently. The verdict is machine-checkable
and bound so it cannot be inherited silently by a later wave that edits the
register. This is a governance rehearsal with scratch fixtures, not a repeat
of the v1.03.00 activation readiness and controlled-campaign evaluation.

## Method

`scripts/ci/inject-wave-defect.rkt` is the injection harness; the committed
generator `artifacts/wave-delivery-integrity/v1.03.00-w6/raw/injection-matrix-gen.py`
runs it against this tree, verifies canonical JSON, writes
`artifacts/wave-delivery-integrity/v1.03.00-w6/injection-matrix.json`, and binds
the rehearsal head.

## Result

Verdict and row outcomes are recorded in
`artifacts/wave-delivery-integrity/v1.03.00-w6/injection-matrix.json`; the
generator syncs the rehearsal head below to the matrix.

Rehearsal head `6738dac31edbf828ab20f3d2d0388a1bd55a2db5` (synced by the
generator to the generation-time tip).

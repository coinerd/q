# Wave-integrity permanence rehearsal — v1.02.10 W6

Issue #10250 · milestone #916 · the wave-delivery integrity register remains
byte-identical to the frozen copy carried forward from historical v1.02.09
(see `docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.02.10.md`).

## Purpose

Re-execute the permanence rehearsal on the v1.02.10 tree: the thirteen frozen
register rows F1–F13 must still be refused by the shipped guards on injected
inputs, with no injection passing silently. The verdict is machine-checkable
and bound so it cannot be inherited silently by a later wave that edits the
register. This is a governance rehearsal with scratch fixtures, not a repeat
of the v1.02.10 native-tool adoption evaluation.

## Method

`scripts/ci/inject-wave-defect.rkt` is the injection harness; the committed
generator `artifacts/wave-delivery-integrity/v1.02.10-w6/raw/injection-matrix-gen.py`
runs it against this tree, verifies canonical JSON, writes
`artifacts/wave-delivery-integrity/v1.02.10-w6/injection-matrix.json`, and binds
the rehearsal head.

## Result

Verdict and row outcomes are recorded in
`artifacts/wave-delivery-integrity/v1.02.10-w6/injection-matrix.json`; the
generator syncs the rehearsal head below to the matrix.

Rehearsal head `24ed85140c9399090e83ee99f6f8f37e60aea718` (synced by the
generator to the generation-time tip).

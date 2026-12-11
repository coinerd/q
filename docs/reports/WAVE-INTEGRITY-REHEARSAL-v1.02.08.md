# Wave-integrity permanence rehearsal — v1.02.08 W6

Issue #10221 · milestone #914 · the wave-delivery integrity register remains
byte-identical to the frozen v1.02.06 copy (see
`docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.02.08.md`).

## Purpose

Re-execute the permanence rehearsal on the v1.02.08 tree: the thirteen frozen
register rows F1–F13 must still be refused by the shipped guards on injected
inputs, with no injection passing silently. The verdict is machine-checkable
and bound so it cannot be inherited silently by a later wave that edits the
register.

## Method

`scripts/ci/inject-wave-defect.rkt` is the injection harness; the committed
generator `artifacts/wave-delivery-integrity/v1.02.08-w6/raw/injection-matrix-gen.py`
runs it against this tree, verifies canonical JSON, writes
`artifacts/wave-delivery-integrity/v1.02.08-w6/injection-matrix.json`, and binds
the rehearsal head. The rehearsal was executed on the v1.02.08 release-candidate
tree (not inherited): the harness, frozen register and generator inputs follow
the byte-identical register convention of every released version.

## Result

Rehearsal head `e9ec3a6d670353ba36b879c4ecb4948b7e091abd` (synced by the
generator to the generation-time tip). Verdict and row outcomes are recorded in
`artifacts/wave-delivery-integrity/v1.02.08-w6/injection-matrix.json`.

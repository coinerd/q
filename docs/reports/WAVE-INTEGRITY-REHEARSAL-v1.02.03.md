# Wave-integrity permanence rehearsal — v1.02.03 W6

Issue #10183 · milestone #909 · plan-id
`fb67e0429ed155a4b4e3f31afe3ef3ca7748ee891c06247b11e5e2a86cfebd75`

## Purpose

Prove permanence for the frozen wave-delivery integrity register on the
v1.02.03 tree: the defects that blocked v1.00.30 W4 are refused by machinery,
on injected inputs, with no injection passing silently. The verdict is
machine-checkable and bound, so it cannot be inherited by a later wave that
edits the register.

## Method

`scripts/ci/inject-wave-defect.rkt` is the injection harness. For every
register row F1–F13 it builds a **scratch** fixture (a temporary directory, or
a temporary mini git repository with a fixed identity and fixed commit dates —
never a live branch) and runs the *shipped* guard against the injection. A row
is `refused` **only** when the guard's own typed refusal is observed, under one
of four dispatch signals:

| Signal | Meaning |
|---|---|
| `nonzero-exit+token` | the guard must BOTH exit non-zero and name the typed refusal; a warning-mode regression that prints the token and exits 0 is recorded as `ok`, never as `refused` |
| `token` | the guard prints a DECIDED typed verdict and exits 0 (verdict-printing CLI) |
| `suite-declares` | the guard is a native owner suite (`tests/**/*.rkt`); the row is refused only when every owner still *declares* the row (file exists, declared-case budget met, refusal vocabulary named) |
| `library` | the guard is an in-process API returning the typed outcome |

Two negative controls keep the rehearsal from proving nothing: a **clean
synthetic wave** (an un-injected variant of every row must be *accepted*) and
a **missing guard** control (with the guard files absent, every row must
report `guard-missing` — fail closed, never skipped).

The harness wrote
`artifacts/wave-delivery-integrity/v1.02.03-w6/injection-matrix.json`
(canonical JSON: sorted keys, 1-space indent, ASCII escapes, trailing
newline), and `raw/injection-matrix-gen.py` regenerates that matrix plus
`SHA256SUMS` byte-identically.

## Result — verdict `PERMANENT`

Rehearsal head `80eb6f819f3892e7ad9d42ea1bfa8202b21b36a5`. This head names the
generation-time tip of `release/v1.02.03` (the commit that carries this
tooling, merged from W3 #10186); a committed artifact cannot name its own
commit, so the operative content binding is `rehearsal-inputs-digest`, not the
anchor. Register digest `4ce067d627506b3b…` over
`artifacts/wave-delivery-integrity/v1.00.31-w0/failure-register.json`
(13 rows — the path the harness pins; every released version's `v*-w0`
register is a byte-identical frozen copy of it, including
`v1.02.03-w0/failure-register.json`), reproduction digest over
`w4-reproduction.json`.

| Row | Guard | Observed refusal | Exit |
|---|---|---|---|
| F1 | `scripts/ci/invocation-contract.rkt` | `invocation-contract status: unknown-flag` | 0 |
| F2 | `scripts/gsd-evidence-bind.rkt verify` | `digest-mismatch: evidence records 0000… but the computed excluded-evidence digest …` | 0 |
| F3 | `scripts/gsd-wave-gate.rkt` | `head-binding-mismatch: evidence implementation-sha aaaa… differs from the durable receipt head dddd…` | 1 |
| F4 | `scripts/gsd-evidence-bind.rkt record-commit` | `impure-record-commit: src/a.rkt (commit d82f97297257)` | 0 |
| F5 | `verify-with-delivery-receipt` | `journal=#f remote-pending=#t` (unpublished branch records only the typed remote-pending marker) | 0 |
| F6 | `tests/test-gsd-delivery-api-native.rkt` + `tests/test-gsd-delivery-read-ladder.rkt` | mutated owner copies rejected: `refusal vocabulary missing (…)` for the wrong `{owner}/{repo}` head filter and the de-typed API refusal | 0 |
| F7 | `scripts/ci/verify-artifact-provenance.rkt` | `provenance-drift: … recorded head 8299409c… does not resolve to a commit` | 2 |
| F8 | `scripts/gsd-delivery-git.rkt classify-failure` | `remote-ref-missing: refs/heads/campaign/x is not published on origin; push the verified head first (git, exit 128)` | 0 |
| F9 | `try-complete-wave! #:delivery-proof 'require-delivered` | `completion-result-status: delivery-pending-cannot-complete` | 0 |
| F10 | `completion-outbox-invariant?` + `reconcile-completion-outbox!` | `outbox-leads-record` then reconcile → `ok` | 0 |
| F11 | `tests/test-gsd-delivery-merge.rkt` | `weakened approval refusal string -> rejected` (`refusal vocabulary missing (no-operator-authorization)`) and `dropped approval case -> rejected` | 0 |
| F12 | `scripts/gsd-wave-gate.rkt` CLI + in-process minimum-content half | `placeholder-evidence: independent reviewer identity is a placeholder`; the terse trio yields `insufficient-review-content` | 1 |
| F13 | `seed-and-bind-plan-snapshot!` | `frozen-contract-stale` (frozen snapshot intact) | 0 |

All 13 rows are refused, every clean control is accepted, and the
missing-guard control is detected; the matrix carries `verdict: PERMANENT`
with an empty `failing-rows`.

## What was re-run for v1.02.03 (honest re-stamp history)

The rehearsal was **re-executed live on the v1.02.03 release tree**; it was
not inherited. The matrix was regenerated by the canonical generator
(`raw/injection-matrix-gen.py`) and the rehearsal head was re-stamped to the
generation-time tip (`80eb6f819f3892e7ad9d42ea1bfa8202b21b36a5`) for the
standing reason: a pre-squash branch tip becomes unfetchable once its branch
is deleted, which is precisely the failure the head field exists to prevent.

Every one of the ten recorded rehearsal inputs — the harness, the adversarial
and register tests, the three native owner suites, the two v1.00.31-w6
generator snapshots, and the frozen v1.00.31-w0 register and reproduction
artifacts — is **byte-identical** to the digests recorded by the previous
matrix (`v1.02.02-w6`), so `rehearsal-inputs-digest`
(`d331d46619e159af…`) is unchanged. That is the designed inheritance signal:
the verdict's inputs did not move, and the fresh run re-observed the same
`PERMANENT` verdict from them on this tree. No input was rewritten, no
register row text moved, and no guard changed dispatch signal.

## Binding and invalidation

`injection-matrix.json` records the digest of the frozen register and of the
reproduction artifact, the register row count, the rehearsal head, the digest
of every rehearsal input and both controls. The adversarial test
(`tests/test-wave-integrity-adversarial.rkt`) asserts that the recorded
digests equal the current file digests, that the recorded head is a full SHA
present in this repository, that a fresh rehearsal reproduces the committed
matrix byte-identically except for the rehearsal head, and that a mutated
register no longer matches the recorded digest — so editing the register, the
harness, either test or a generator invalidates the verdict instead of
silently inheriting `PERMANENT`.

## Reproduction

```bash
racket scripts/ci/inject-wave-defect.rkt --out /tmp/injection-matrix.json
python3 artifacts/wave-delivery-integrity/v1.02.03-w6/raw/injection-matrix-gen.py
raco test tests/test-wave-integrity-adversarial.rkt tests/test-wave-delivery-integrity-register.rkt
racket scripts/ci/verify-artifact-provenance.rkt --root . --current-wave v1.02.03-w6
```

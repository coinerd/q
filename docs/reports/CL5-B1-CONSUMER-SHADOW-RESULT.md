# CL5 B1 consumer-detector shadow — result

Dispatch head: `9095533937064da895c868d495baff7b3bef5af8`.
Successful run: `46446866888`, artifact `15393753748`, ZIP SHA-256
`a2081bba5573254a8d1ea869169c4b0fe349b28983d449791af598690726c061`.
Host: Ubuntu 26.04.1, image `20261122.9.1`, x86_64, 4 CPU, AMD EPYC 9V74, Racket 8.10. The prior
admitted-owner run used AMD EPYC 7763; the host class matches but the CPU model does not, so this is
a comparable-class repeat rather than an identical-machine repeat.

Two earlier attempts are preserved and are not results. `46435271245` was a `workflow_dispatch`
that failed in the bind/ancestry step because the pinned data commit was not an ancestor of the
dispatch head. `46440088114` was a `push` event at `05fc8cdf` with no jobs; that intermediate
workflow YAML had an invalid unindented `allowed` block. The successful run pins merged ancestor
`f00b5c7e…` and validates the selector code and authority files byte-identically.

## 1. Selection and surfaces

Frozen workload SHA-256: `ffe1e3dc560d7c3821e93645da36ea0378841ea3365aa11caca0894f32fff7bc`
(same workload as the previous admitted-owner shadow). Its inherited metadata fields
`expected_counts` (`6/14/9`) and `pinned_tree_sha` (`ac4f4665…`) describe the earlier admitted-owner
setup and are superseded by this design's hard-pinned `7/7/9` and `f00b5c7e…`; the selector consumes
only the case inputs and comprehensive surface, and the workflow validates the new values.
Frozen selection SHA-256: `e4dd1347e42ce4b09f26e169ffa1b171d6ede78a6297f096f4611e9cd48839bf`.
Selection digest: `bd24468d925527c63441b3fe181b7c597f779a155cc4bb5b57476fd08e366aaa`.

| Field | Observed |
|---|---|
| Case | `b1-retry-decision`, changed file `extensions/gsd/delivery-retry-decision.rkt` |
| Verdict / instruction | `covered` / `run-required` |
| Escalations | none |
| Fallback | `false` |
| Required detectors | 7 |
| Selected files | 7 |
| Comprehensive files | 9 |

The previously retained `no-consumer-detector` escalation is gone after the scoped reuse of
`tests/test-gsd-auto-review-integration.rkt` as detector for `extensions/gsd/review-checkpoint.rkt`.
No registry entry, authority table, CI policy, scheduler, selector code or production selection
changed in this repeat.

## 2. Measured arms

All four invocations exited 0. Selected runs passed 7/7 files and 83/83 tests; comprehensive runs
passed 9/9 files and 257/257 tests. Zero failures and zero timeouts.

| Pair | Arm | Files | Process wall ms | Selection overhead ms | Full cost ms |
|---|---|---:|---:|---:|---:|
| warm0 | selected | 7 | 274097 | 1612 | 275709 |
| warm0 | comprehensive | 9 | 210035 | 0 | 210035 |
| pair1 | comprehensive | 9 | 212689 | 0 | 212689 |
| pair1 | selected | 7 | 278028 | 1835 | 279863 |

Comparable full-cost ratio for the single scheduled pair:

`S = 1 − 279863 / 212689 = -0.31583203644758306`.

Outcome: **NO_SAVING** for this bounded case. The selected surface is smaller than the
comprehensive surface (7 vs 9) and all selected tests pass, but the measured selected pair is slower
than the comprehensive pair. Selection overhead is charged to the selected arm and the schedule is
reported verbatim. The warm0 schedule records `1,612 ms` overhead while the corresponding selection
record reports `1,641 ms`; the schedule's shell-measured value is what enters `S`, and the difference
is a sub-30 ms clock/convention boundary that does not change the sign or magnitude of the result.

The previous admitted-owner result is preserved and not overwritten: selected 14, comprehensive 9,
sole `no-consumer-detector`, `S = -1.1650134645562509`. The new result is a repeat at a later head
with one consumer detector qualified; it is still one case and cannot support a population saving,
a safety claim, a 40 % claim, production rollout or a verification-policy change.

## 3. Evidence

Raw evidence is in `CL5-B1-CONSUMER-SHADOW-EVIDENCE/`. Derived hashes include schedule
`e4beb85f2db15f0e40976a8a2a7cfa58b22803d898f43691bc1ce3dab2e55452`, selection-frozen
`1569cb7cec4a482c31631488428bf8b7774071cfa30a48007784729a379da2e3`, environment
`3a4034b3eea1da10d0175b06aaf7b9cc1388d71d208ca9f745493893c6a6dea0`, and selected-pair JSON
`1322a72c8221cf1b4c1364c06140afa38ab92a0d0ad7d5bd705cfe6b33c2d947`.

Independent review pending: `openrouter/~deepseek/deepseek-flash-latest`, high reasoning. The direct
`deepseek/deepseek-flash` provider remains unavailable with 402.

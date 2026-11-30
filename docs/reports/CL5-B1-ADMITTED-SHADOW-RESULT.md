# CL5 B1 admitted-owner real-selector shadow — result

Status: one bounded, fail-closed methodological case. The result is **NO SAVING** and is not a
production efficiency, safety, D5, GO, required-CI, scheduler, selector-policy or 40% decision.

Evaluated head: `2b79e610d7fcac0eacbd87b3d62049c7b2107fec`.
Pinned selector/admission revision: `ac4f46659b8056e5bb78f32431a49c7804b5b06c`.
CI run: `46357744690`, artifact id `15350945409`.
Artifact ZIP SHA-256: `c3edb295841fa5e812f883f7ce3ff58e39b3251e14d5aa318a2bc0ebfc0d6ff9`.
Result JSON SHA-256: `b4674c248bd84452bf8aa16140af279a78b31eb54fa4eddfeb74c67e6844fb87`.

## Real selector outcome

- Case: `b1-retry-decision`, changed file `extensions/gsd/delivery-retry-decision.rkt`.
- Selection digest: `17601f6cfb9abb1b286138bb779b55171799e166bf26b003b0f2581d9944dbdb`.
- State `present`, status `evaluated`, admission `admitted`, fallback `false`.
- Contract verdict `escalate`; instruction `run-comprehensive`.
- Sole escalation: `no-consumer-detector` for `extensions/gsd/review-checkpoint.rkt`.
- Provider owner: `tests/test-gsd-delivery-retry-decision.rkt`.
- Required detectors: 6 — delivery journal, delivery repair tail, retry decision, review rejection,
  supplemental evidence promotion, supplemental evidence publication.
- Comprehensive surface: 9 files.
- Selected surface: 14 files = required ∪ comprehensive (one file overlaps).
- Every selected and comprehensive invocation passed all files: 14/14 and 9/9.

Admission removed the earlier `unmapped-contract` and `no-required-tests` escalations, but the
remaining missing consumer detector keeps the conservative comprehensive union. This measurement
therefore cannot demonstrate a saving.

## Paired cost

Host: Ubuntu 26.04.1, image `20261122.9.1`, AMD EPYC 7763, 4 cores, 16,366,632 kB, Racket 8.10
SHA-256 `7674f178…873c`.

Warm-up order was selected → comprehensive. Measured pair order was comprehensive → selected.

| Arm | Process wall | Selection overhead | Full cost | Files |
| --- | ---: | ---: | ---: | ---: |
| comprehensive (pair1) | 206,468 ms | 0 ms | 206,468 ms | 9 |
| selected (pair1) | 445,158 ms | 1,848 ms | 447,006 ms | 14 |

`S = 1 - selected_full_cost / comprehensive_full_cost = -1.1650134645562509`.

Selection overhead is charged only to the selected arm. Negative `S` is a valid observation: the
selected arm is strictly larger than the bounded comprehensive surface.

## Interpretation

This is a reproducible no-saving observation for the admitted B1 boundary under the current
registry/admission inputs. It does not establish that selective verification is generally harmful;
it identifies the precise remaining obstruction (`no-consumer-detector`) and preserves the
comprehensive fallback. One pair is not a population estimate, and no repeated dispatch was
performed.

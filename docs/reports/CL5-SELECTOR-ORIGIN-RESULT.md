# CL5 selector-origin evaluation — observed result

Status: **observed**. Run `46165063027` completed successfully with complete provenance and all ten
scheduled invocations. This is a read-only measurement of the integrated contract-aware selector on
four predeclared cases. It is not a production change, a W3.2 campaign, a W3.3 safety result or a
40 % improvement claim.

## Evidence

- Dispatch head / workflow SHA: `2593bbc0399ad1620640a76d5da28e5d586f71cb`
- Pinned evaluated tree: `d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1`
- Workload SHA-256: `d3b805b219edca9066e1dad17b0e0f0306552d23ab5427366171194ffe9bc585`
- Frozen selection SHA-256: `825ee5923ad48b408245a53490c5a0b85a76556ceb3123a241f856a2ed99d88a`
- Selection digest: `2ee56969d51f940668085e1e0bee6597c73d98fa45ead108095685af00b3fde9`
- Artifact `cl5-selector-origin-pilot`, id `15273424139`, ZIP SHA-256
  `8eb349b7c49d89933f75bf57e689b204281e0852cd5558f3737b4326222c7503`
- Verbatim evidence: `docs/reports/CL5-SELECTOR-ORIGIN-EVIDENCE/`

Host: Ubuntu 26.04.1, image `ubuntu26:20261122.9.1`, AMD EPYC 7763, 4 cores, 16 366 632 kB,
Racket 8.10 digest `7674f178…873c`, warm cache, prepared environment off.

## What the real selector chose

All four cases produced `run-comprehensive` from the integrated layer. The frozen digest reproduced
in the downloaded artifact for the frozen record and all ten per-arm selection records.

| Case | Changed files | Instruction | Required | Selected | Escalation reason |
| --- | ---: | --- | ---: | ---: | --- |
| `d5` | 1 | run-comprehensive | 23 | 29 | `no-consumer-detector` |
| `ec88d463` | 3 | run-comprehensive | 0 | 8 | `no-required-tests` |
| `5a6dd759` | 1 | run-comprehensive | 0 | 8 | `unmapped-contract`, `no-required-tests` |
| `f264b06d` | 3 | run-comprehensive | 0 | 8 | `unmapped-contract`, `no-required-tests` |

For `d5`, the selected arm is `required ∪ comprehensive` = 29 files versus the eight-file reduced
comprehensive surface. For the other three cases, selected equals the comprehensive surface. Every
required test was present and every file executed with status `pass`.

## Full-cost paired results

`S = 1 - (selected process wall + selection overhead) / (comprehensive process wall + selection
overhead)`. Selection was invoked before both arms, so both pay the measured decision cost. Runner
preparation is included in process wall and recorded separately; it is not added twice.

| Pair | Case | Order | Selected full cost | Comprehensive full cost | `S` |
| --- | --- | --- | ---: | ---: | ---: |
| 1 | `d5` | selected → comprehensive | 866 011 ms | 212 305 ms | -3.079089046 |
| 2 | `ec88d463` | comprehensive → selected | 218 118 ms | 213 067 ms | -0.023706158 |
| 3 | `5a6dd759` | selected → comprehensive | 218 903 ms | 211 711 ms | -0.033970838 |
| 4 | `f264b06d` | comprehensive → selected | 211 618 ms | 210 109 ms | -0.007181986 |

Median `S` = `-0.028838498`. Warm-ups, excluded from `S`: selected `d5` `846 459 ms`, comprehensive
`d5` `211 998 ms`. All invocations exited 0; no failures, timeouts, retries or unavailable
observations occurred.

## Interpretation

The protocol worked and produced honest full-cost evidence. The substantive finding is that the
integrated selector escalated in **4/4** frozen cases. It did not select fewer tests. `d5` was much
more expensive because fail-closed escalation added its 23 required tests to the eight-file
comprehensive surface; the other three cases were slightly slower after paying selection overhead
for an identical surface.

This does not refute contract-aware selection in general: four cases under a rule that deliberately
includes both matched and unmatched strata are not a population, and the reduced comprehensive
surface is methodological. It does mean this pilot supplies no cost-saving evidence and no basis for
a production change. Safety remains a separate question for W3.3 mutation work, which remains held.
No further dispatch is authorized by this result.

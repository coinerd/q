# CL5 same-runner paired pilot — Revision 3 result

Status: **observed**. Run `46150524353` completed successfully and produced complete paired
observations. This is a methodological feasibility result only. It is not a 40 % improvement claim,
not a W3.2 campaign, and not evidence of general safety.

## Attempt history

| Attempt | Run | Result |
| --- | --- | --- |
| Paired pilot rev 1 | `46123138578` | Unavailable — shell arity error before execution |
| Paired pilot rev 2 | `46135865574` | Unavailable — frozen runner-image equality mismatch before execution |
| Paired pilot rev 3 | `46150524353` | Observed — complete measurements |

Attempts 1 and 2 retain their unavailable verdicts. Revision 3 changed only the host-identity rule
prospectively; the workload, pin, case, reduced surfaces, concurrency, order, timing calculations,
selection-overhead treatment and M1–M5 evaluation intent were unchanged.

## Evidence

- Dispatch head / workflow SHA: `a50b0387353fa205c8a4039650f8f40d9a32446f`
- Pinned tree: `ecb92a5e846a48ee710d9e5b9bed9ca0b0631d5b`
- Workload SHA-256: `f4f557ef3a646c0977bb52683670586d848f02212b6d5aa837a831d6841cf0d8`
- Decision SHA-256: `9fbdaef393654416434d1c85127e1f9a4ff54e848e189785da5f0df022862c94` (23 required tests)
- Artifact `cl5-w3-paired-pilot`, id `15266182895`, ZIP SHA-256
  `4ebb358f4e3e29fd495bfa0ab356d67b8404dc1dfb43ade3f32aa2acc41b4290`
- Verbatim evidence: `docs/reports/CL5-W3-PAIRED-PILOT-REV3-EVIDENCE/`

Host: Ubuntu 26.04.1 LTS, `ubuntu26:20261122.9.1`, x86_64/X64, AMD EPYC 7763, 4 cores,
16 366 628 kB memory, kernel `7.0.0-1020-azure`, Racket 8.10 executable SHA-256
`7674f17865fa795b21641828d839e689e01a2f17bbdd2b7d71cc59cceafa873c`, warm package cache,
prepared environment off. The image build is recorded as evidence; no historical equality gate was
applied in Revision 3.

## Criteria

- **M1 host — pass.** All class/resource/Racket gates passed. Image build present and recorded.
- **M2 integrity — pass.** Eight invocations exited 0; selected JSONs contain exactly the two
  projected files, comprehensive JSONs exactly the eight reduced files; all file statuses are `pass`;
  zero failures, timeouts or missing results.
- **M3 pairing — pass.** One warm-up per arm, then `selected → comprehensive`,
  `comprehensive → selected`, `selected → comprehensive`. Every invocation recorded process wall,
  selection overhead, file count and status.
- **M4 isolation/provenance — pass.** One runner process per invocation, `shard=none`, `suite=all`,
  `profile=local`, `execution-mode=subprocess`; argv fixed by the reviewed workflow; cache,
  preparation, load, host identity and decision digest recorded.
- **M5 analysis — pass.** `S` computed per pair from recorded values, with no threshold or GO rule.

## Measurements

`S = 1 - (selected process wall + workflow-measured selection overhead) / comprehensive process
wall`. Process-wall overhead is authoritative; the in-process selection JSON value is supplementary.

| Pair | Order | Selected wall (ms) | Overhead (ms) | Selected total (ms) | Comprehensive wall (ms) | `S` |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| 1 | selected → comprehensive | 39 000 | 1 429 | 40 429 | 205 387 | 0.803156967 |
| 2 | comprehensive → selected | 38 452 | 514 | 38 966 | 202 916 | 0.807969800 |
| 3 | selected → comprehensive | 38 543 | 1 374 | 39 917 | 202 441 | 0.802821563 |

Median `S` = `0.803156967`. Selected wall spread = `0.014173`; comprehensive wall spread =
`0.014471`, where spread is `(max-min)/mean` over the three pair walls.

Warm-ups, excluded from `S`: selected `38 744 ms` (overhead `1 396 ms`), comprehensive
`202 844 ms`. All selected invocations passed 84 tests; all comprehensive invocations passed
245 tests. Supplementary in-process selection overheads were `1 173`, `1 188`, `1 146` and
`1 158 ms`; the authoritative process-wall values are in `schedule.txt`.

## Interpretation

The measurement protocol is feasible: both arms executed on one host in one session, all sets were
verified, all observations are present, and paired costs are stable enough for comparison. The
optional `workload_sha256` field in selection JSON is false and is not authoritative; the workflow's
`sha256sum -c` check is authoritative.

This does **not** establish that contract-aware selection delivers a 40 % production improvement.
The comprehensive arm is an eight-file reduced methodological surface, and the selected arm is only
the two-file intersection of the frozen decision with that surface. No production selector, CI
configuration, admission rule, scheduler or timeout was changed. No further dispatch is authorized
by this result; selector evaluation requires a separate owner decision.

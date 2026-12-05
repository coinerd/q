# v1.02.00 integrated networking benchmark evidence

**Post-`8f0fa768d` correction:** see `PERFORMANCE-RECOVERY-FINAL.md` for the staged bridge,
first loss mechanism, production correction, and the three-round full-matrix results that
meet the frozen gate. The historical `results-racket93-v102.json` disposition below remains
the record of the earlier uncorrected transport.

This directory records the local-mock benchmark evidence for the integrated
`net/http-client`/`http-conn`-backed q connection pool. It is prototype/local evidence,
**not** live-provider evidence and **not** a claim that the frozen benchmark gate passed.

## Source identity and command

- Baseline commit: `8d8bae609dcbc02454a82ba685a5a5636cfb081d` (PR 1/4 merge).
- Integrated pool branch head: `a7eaef976795b625e04f5f4124c66c6382224ca7` (tree identical to merge `b03534af890dd3974e198fae4a52f59a3d30cfff`).
- Runtime: Racket 9.3 CS (`/tmp/rkt93/bin/racket`).
- Harness: `.planning/v102-network-bench/bench.rkt`, local mock HTTP/1.1 server only, no provider traffic and no network egress.
- Command: `env PLTUSERHOME=/tmp/rkt93-user /tmp/rkt93/bin/racket -y bench.rkt --all --iterations 12 --delay-ms 30 --cancel-after-ms 30 --label integrated --out results-racket93-v102.json`.
- Matrix: echo, ttfb, sse, close, malformed, cancel × q-pool, sendrecv, http-conn, http123 × concurrency 1/4/8/16/32 = 120 rows.
- The corrected JSON uses `"prototype"` for every non-q-pool row and `"integrated-q-pool"` only for the 30 q-pool rows.

Provenance: this artifact carries committed, byte-identical harness copies at
`bench.rkt.txt` and `diagnostics/bench-paired.rkt.txt` (rename to `.rkt` before running), with paired and diagnostic results
under `diagnostics/results/`. The disposition of those diagnostics is recorded in
the `PERFORMANCE-RECOVERY.md` file.

## Frozen threshold comparison

Thresholds are from `.planning/V1.02.00-BENCH-THRESHOLDS.md`, frozen before implementation.
No threshold was adjusted after observing these results.

| Scenario | c | integrated p50 (ms) | frozen p50 (ms) | integrated req/s | frozen req/s | disposition |
|---|---:|---:|---:|---:|---:|---|
| echo | 1 | 1 | 1 | 1718 | 1427 | PASS |
| echo | 4 | 2 | 2 | 2267 | 1450 | PASS |
| echo | 8 | 3 | 4 | 2368 | 1760 | PASS |
| echo | 16 | 8 | 5 | 1880 | 2678 | FAIL |
| echo | 32 | 13 | 10 | 2396 | 2803 | FAIL |
| ttfb | 1 | 31 | 31 | 31 | 29 | PASS |
| ttfb | 4 | 32 | 34 | 122 | 112 | PASS |
| ttfb | 8 | 33 | 37 | 235 | 205 | PASS |
| ttfb | 16 | 32 | 35 | 460 | 422 | PASS |
| ttfb | 32 | 47 | 46 | 648 | 674 | FAIL |

The gate is **NOT MET**: echo p50 and throughput fail at c=16 and c=32, and TTFB
throughput fails at c=32. A same-host legacy re-run also failed several frozen absolute
throughput values, indicating host/scheduling drift, but no threshold was retroactively changed.

## Integrated q-pool measurements

| Scenario | c | p50 ms | p95 ms | req/s | successes | errors | CPU ms | peak MB | connections |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| echo | 1 | 1 | 2 | 1718 | 12 | 0 | 7 | 127 | 1 |
| ttfb | 1 | 31 | 40 | 31 | 12 | 0 | 316 | 128 | 0 |
| sse | 1 | 83 | 84 | 12 | 8 | 0 | 564 | 127 | 7 |
| close | 1 | 1 | 2 | 1115 | 0 | 8 | 8 | 125 | 8 |
| malformed | 1 | 1 | 1 | 872 | 0 | 8 | 10 | 127 | 8 |
| cancel | 1 | - | - | - | 8 | 0 | 195 | 127 | - |
| echo | 4 | 2 | 3 | 2267 | 48 | 0 | 21 | 127 | 4 |
| ttfb | 4 | 32 | 35 | 122 | 48 | 0 | 335 | 128 | 0 |
| sse | 4 | 83 | 124 | 45 | 32 | 0 | 616 | 127 | 28 |
| close | 4 | 2 | 3 | 1993 | 0 | 32 | 18 | 124 | 32 |
| malformed | 4 | 2 | 4 | 1597 | 0 | 32 | 21 | 124 | 32 |
| cancel | 4 | - | - | - | 8 | 0 | 223 | 128 | - |
| echo | 8 | 3 | 5 | 2368 | 96 | 0 | 41 | 128 | 8 |
| ttfb | 8 | 33 | 38 | 235 | 96 | 0 | 369 | 129 | 0 |
| sse | 8 | 97 | 105 | 82 | 64 | 0 | 757 | 130 | 56 |
| close | 8 | 4 | 7 | 1802 | 0 | 64 | 37 | 120 | 64 |
| malformed | 8 | 6 | 9 | 1237 | 0 | 64 | 54 | 126 | 64 |
| cancel | 8 | - | - | - | 8 | 0 | 321 | 126 | - |
| echo | 16 | 8 | 12 | 1880 | 192 | 0 | 103 | 128 | 16 |
| ttfb | 16 | 32 | 43 | 460 | 192 | 0 | 375 | 130 | 8 |
| sse | 16 | 95 | 102 | 167 | 128 | 0 | 681 | 130 | 120 |
| close | 16 | 5 | 9 | 2729 | 0 | 128 | 50 | 127 | 128 |
| malformed | 16 | 9 | 12 | 1696 | 0 | 128 | 80 | 127 | 128 |
| cancel | 16 | - | - | - | 8 | 0 | 321 | 128 | - |
| echo | 32 | 13 | 24 | 2396 | 384 | 0 | 161 | 133 | 32 |
| ttfb | 32 | 47 | 54 | 648 | 384 | 0 | 590 | 134 | 24 |
| sse | 32 | 121 | 150 | 255 | 256 | 0 | 996 | 137 | 248 |
| close | 32 | 10 | 14 | 3026 | 0 | 256 | 91 | 137 | 256 |
| malformed | 32 | 18 | 24 | 1746 | 0 | 256 | 156 | 134 | 256 |
| cancel | 32 | - | - | - | 8 | 0 | 502 | 141 | - |

Cancellation rows record `clean-cancels`/`stuck-cancels` instead of request latency:

| c | cancelled | clean | stuck | cleanup p50 ms | CPU ms | peak MB |
|---:|---:|---:|---:|---:|---:|---:|
| 1 | 8 | 8 | 0 | 31 | 195 | 127 |
| 4 | 32 | 32 | 0 | 31 | 223 | 128 |
| 8 | 64 | 64 | 0 | 38 | 321 | 126 |
| 16 | 128 | 128 | 0 | 38 | 321 | 128 |
| 32 | 256 | 256 | 0 | 62 | 502 | 141 |

## Reliability observations

- SSE: 100% completion at every concurrency; 60 body bytes per response, zero errors.
- Malformed responses: 100% detected at every concurrency; zero malformed bodies accepted.
- Cancellation: 100% clean worker-thread cancels with zero stuck workers at every concurrency; connection retirement was not instrumented in this harness.
- Peer close and stale-reuse retry are covered by focused q unit tests, not by provider traffic.
- Integrated pool uses `#:auto-reconnect? #f`; q retains sole request-replay authority.

## Disposition

This artifact is evidence for review only. Because frozen throughput/latency criteria fail,
the W3 benchmark acceptance gate is unresolved and must not be described as passed.
An owner decision is required to accept the measured variance, revise the implementation,
or revise the frozen criteria through an explicit governance change.

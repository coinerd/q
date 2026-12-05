# v1.02.00 performance recovery disposition

This is a review-only disposition of local-mock diagnostics. It is not benchmark
acceptance, a threshold waiver, or permission to merge, publish, or close the
milestone.

Exact source identities: baseline v1.01.04 `7d05681b4de5250c64fa6f925a25e40f29159562`,
PR1 `8d8bae609dcbc02454a82ba685a5a5636cfb081d`, PR2
`b03534af890dd3974e198fae4a52f59a3d30cfff`, PR3 head
`e0096e2a7e8358b0b015cf71ba0357f41b70972f`.

## Paired results

Three interleaved rounds were run with the committed `diagnostics/bench-paired.rkt.txt`
harness against a local mock only: echo and ttfb at c=1/4/8/16/32, 12 iterations,
2 warmups, and a fresh pool per leg. No provider traffic or network egress was
involved. Mean req/s / median p50 (ms) from `diagnostics/results/paired/paired-r*.json`:

| Scenario | c | legacy 8.10 | legacy 9.3 | prototype | integrated |
|---|---:|---:|---:|---:|---:|
| echo | 4 | 2284 / 1 | 3137 / 1 | 7097 / 0 | 1983 / 2 |
| echo | 8 | 2866 / 3 | 3696 / 2 | 7239 / 1 | 2795 / 3 |
| echo | 16 | 2662 / 6 | 2579 / 5 | 8065 / 2 | 1857 / 7 |
| echo | 32 | 1917 / 12 | 2873 / 10 | 9497 / 3 | 2827 / 10 |

TTFB ratios across the interleaved rounds stayed within about 3%, with p50 within
about 1 ms. Echo mean-req/s ratios: integrated/legacy9.3 = 0.63 / 0.76 / 0.72 /
0.98 for c=4/8/16/32; prototype/integrated = 3.58 / 2.59 / 4.34 / 3.36 for the
same concurrencies.

## Variability and causes

The rounds share one host, so scheduler and process-placement drift remains a
plausible cause of absolute-throughput spread; no threshold was changed in
response. The instrumented 800-request sequential echo run places mean time in
header-read (0.178 ms) and status-line-read (0.121 ms), then http-conn-send!
(0.037 ms), body-framing wrapper (0.009 ms), pool-acquire! (0.006 ms), and
pool-release! (0.004 ms), with 800/800 counts for every phase and 0 pool faults
or retries. No measured extra connection establishments and no fault evictions
were observed. Stale-reuse retry stayed explicitly zero-byte and q-owned, and
auto-reconnect remained disabled in the integrated pool. The observed
throughput ordering is therefore not evidence of a measured pool-path overhead.

## Corrections and effects

The machine-readable label defect is corrected in `results-racket93-v102.json`:
all 90 non-q-pool rows now use `prototype`, and only the 30 q-pool rows use
`integrated-q-pool`. The README now states that labeling, carries a provenance
paragraph naming the committed `bench.rkt.txt` and `diagnostics/bench-paired.rkt.txt` copies plus this disposition file, and discloses the cancellation-retirement
evidence gap in the reliability bullet. The frozen threshold table and the
`NOT MET` gate disposition are unchanged. These corrections change evidence
labels and disclosure only; they do not add a passing measurement.

## Is integrated genuinely better?

No. On these paired local-mock runs the integrated pool is slower than the
prototype at every reported echo concurrency (about 2.6x-4.3x prototype
advantage in mean req/s), and it is below legacy 9.3 at c=4/8/16, reaching rough
parity only at c=32. TTFB is essentially comparable. The phase instrumentation
does not identify a pool operation amenable to a small optimization; it mainly
records mock-server/status-line and header-read time. Nothing here demonstrates
that integrated is genuinely better than the alternatives.

Isolated prototype characterization of optional auto-reconnect found that
`auto-reconnect=never` produced contract violations for SSE with
`Connection: close` on 11/12 (c=1) and 176/192 (c=16) requests, while
`auto-reconnect=always` completed 12/12 and 192/192. Cancel cleanup was
equivalent in both modes (8/8 and 128/128 clean, 0 stuck). Automatic replay is
still unsafe as a general policy; do not enable it.

## Gate proposal

Retain the frozen thresholds unchanged. There is no approval and no waiver. The
outcome requires an owner decision on the unresolved gate, or a later
implementation with its own fresh paired rerun. Do not merge, publish, or close
the milestone on this evidence.

An independent review of the exact PR3 head returned `REQUEST_CHANGES`, not
`APPROVED`, and identified three gaps: machine-readable mislabeling, a
cancellation-retirement evidence gap, and a provenance gap. The mislabeling and
provenance gaps are corrected here. The connection-retirement instrumentation
gap remains explicitly disclosed and unclosed: this harness measured clean
worker-thread cancels and stuck workers, not retirement of pooled connections.

## Next authorized action

Owner decision on the frozen gate. If implementation is retried, limit work to
minimal evidence-backed changes with preserved request-replay and cancellation
contracts, and require fresh paired runs for that implementation before any new
acceptance claim.

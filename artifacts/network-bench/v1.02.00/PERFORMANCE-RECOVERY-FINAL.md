# v1.02.00 performance bridge — final disposition

This document records the bounded alternative-integration experiment requested after
`8f0fa768dfed0d64e126595ee1928c295e8ba502`. The frozen thresholds in
`.planning/V1.02.00-BENCH-THRESHOLDS.md` were not changed. All measurements use a
local mock HTTP server; no provider traffic or network egress was used.

## Per-stage bridge results

Diagnostic harness: `bridge/harness/bridge-bench.rkt.txt`. Raw results:
`bridge/results/bridge-echo/`. Mean req/s / median p50 over three interleaved rounds:

| stage | c4 | c16 | c32 |
|---|---:|---:|---:|
| legacy (q pool, Racket 9.3) | 1387 / 1 ms | 3272 / 5 ms | 2820 / 11 ms |
| a — minimal `http-conn` prototype | 882 / 1 ms | 4216 / 2 ms | 5136 / 5 ms |
| b — explicit retry authority, auto-reconnect off | 723 / 0 ms | 6718 / 2 ms | 6117 / 5 ms |
| c — connection ownership/reuse/fault eviction | 864 / 1 ms | 5482 / 2 ms | 5602 / 6 ms |
| d — request-policy timeout integration | 1940 / 2 ms | 2425 / 6 ms | 2546 / 11 ms |
| e — framing/body lifecycle/SSE completion | 1507 / 2 ms | 1680 / 8 ms | 2056 / 14 ms |
| f — full q-compatible transport integration | 2228 / 2 ms | 1767 / 8 ms | 1918 / 15 ms |

Only stages `e` and `f` with `counterfactual=none` are complete contract-bearing
stages; stages `a`–`d` and all counterfactuals are diagnostic transitions and are not
candidates. Workload equivalence was asserted across complete stages on every
round; malformed bodies and `[DONE]`/body-byte controls matched.

## First demonstrated performance-loss mechanism

The first material collapse is **C → D** at high concurrency: c16 fell from 5482
to 2425 req/s and c32 from 5602 to 2546 req/s. Stage D introduced six
`sync/timeout (read-line-evt)` events per response head. Earlier elapsed phase
timings were descriptive only; the causal evidence is the three-round
counterfactual in `bridge/results/bridge-counterfactual/`:

| stage / variant | c16 req/s | c32 req/s | sync attempts/request |
|---|---:|---:|---:|
| c, none | 2695 | 6228 | 0 |
| d, none | 2104 | 1901 | 6 |
| d, no-timeout | 4468 | 6445 | 0 |
| e, none | 2117 | 1792 | 6 |
| e, no-timeout | 4223 | 4457 | 0 |

`no-timeout` is diagnostic-only and was never proposed as the correction: it
removes the request-policy head deadline.

## Exact correction and measured effect

Production change (`llm/conn-pool.rkt`): replace per-line head reads with one
worker thread that reads the complete status line and header block using blocking
reads, and apply the existing `head-timeout` once via a single channel
`sync/timeout`. The worker custodian is a child of the request custodian, so q
cancellation still reaches it; the worker is shut down and joined on success,
timeout, and cancellation. The status-EOF result remains distinct so the existing
zero-byte, one-shot stale-reuse retry is unchanged. Header EOF and head timeout
keep their existing surfaced errors. No automatic reconnection or replay was added.

Regression tests (`tests/test-conn-pool.rkt`): a silent response-head server proves
that a 0.2 s `head-timeout` bounds the exchange, raises the existing status-line
failure, and does not consume stale-reuse retry authority. The tests also assert that
the worker custodian has no remaining managed threads, the entry is marked single-use,
fault release closes its socket and increments fault-closes, and a cancelled requester
leaves no worker behind. Existing stale-reuse, header-EOF, framing, cancellation, and
fd-leak tests remain in force.

Candidate bridge evidence (`bridge/results/bridge-candidates/SUMMARY.md`), mean
req/s over three interleaved rounds: legacy 3404 / 2915 at c16/c32; uncorrected
stage e 2007 / 2230; stage f 1911 / 1924; single-deadline candidate g 4474 / 4518;
single-head-worker candidate h 4151 / 4007. Candidate g showed a small number of
uncaught user-break stderr lines on its watchdog termination path, so the cleaner
single-head-worker strategy h was selected for production.

Final frozen-matrix results with the production correction are in
`final-deadline/r0.json`–`r2.json` (three interleaved full runs, each with legacy
and prototype controls in the same harness). Command: `env PLTUSERHOME=/tmp/rkt93-user
/tmp/rkt93/bin/racket -y .planning/v102-network-bench/bench.rkt --all --label integrated
--iterations 12 --out <rN.json>`. The exact harness copy is
`final-deadline/bench.rkt.txt` (SHA-256 `a7292d034b2f60b91752343d58981c1ecc9789493df01b9361d7bece84f6142a`);
its only change from the committed `bench.rkt.txt` is the worktree runtime path
`../../llm/conn-pool.rkt` in place of `../../q/llm/conn-pool.rkt`. Integrated q-pool means:

| scenario | c | req/s | p50 | frozen req/s | frozen p50 |
|---|---:|---:|---:|---:|---:|
| echo | 1 | 2231 | 0 | 1427 | 1 |
| echo | 4 | 4059 | 1 | 1450 | 2 |
| echo | 8 | 4789 | 1 | 1760 | 4 |
| echo | 16 | 5172 | 3 | 2678 | 5 |
| echo | 32 | 5044 | 5 | 2803 | 10 |
| ttfb | 1 | 32 | 31 | 29 | 31 |
| ttfb | 4 | 126 | 31 | 112 | 34 |
| ttfb | 8 | 250 | 31 | 205 | 37 |
| ttfb | 16 | 453 | 33 | 422 | 35 |
| ttfb | 32 | 757 | 40 | 674 | 46 |

Reliability rows: SSE 15/15 rows with zero errors and 60 body bytes per response;
cancellation 15/15 rows with all cancels clean and zero stuck; malformed 15/15 rows
detected; peer-close 15/15 rows surfaced the existing no-status-line error. The
focused `tests/test-conn-pool.rkt` owner reports 31 passing tests after the change.

## Reviewer finding dispositions

The complete retained `REQUEST_CHANGES` review of `e0096e2a7` is classified in
`bridge/REVIEW-FINDINGS.md`:

1. Frozen W3 gate not met — **performance objection**. Previously unresolved; now
   addressed by the evidence-backed correction and the full frozen matrix above.
2. Misleading machine-readable prototype/integrated labels — **evidence
   deficiency**, fixed at `8f0fa768d` with zero non-label data changes.
3. Cancellation evidence gap — **evidence deficiency**. The earlier harness
   disclosed that connection retirement was not instrumented. The new focused tests
   now assert worker-custodian cleanup, fault marking, socket closure, and fault-close
   accounting after both timeout and cancellation; the final matrix retains 100% clean
   worker cancels with zero stuck cancels. This closes the evidence gap; socket-level
   retirement is no longer inferred from benchmark rows alone.
4. Provenance gap — **evidence deficiency**, fixed at `8f0fa768d` by committing
   harness and result copies. This document extends that provenance to the bridge
   and correction campaign.

The same review found no confirmed production transport defect and confirmed the
auto-reconnect-off, one-shot stale retry, no-silent-replay, and adapter fault-release
behaviors. A subsequent independent exact-head review of `88a6dd075` returned
`REQUEST_CHANGES` for (a) the then-missing connection-retirement evidence, and (b)
non-terminal GitHub checks. The evidence gap is closed by the regression tests above;
mandatory CI must still reach a terminal passing state before acceptance.

## Final integrated outcome and recommendation

The corrected integrated `http-conn` q-pool transport now meets every frozen
throughput and echo-p50 threshold in three interleaved same-host full-matrix runs
and retains the reliability invariants. Recommendation: retain the corrected
integrated transport, not the uncorrected integrated transport and not the
prototype. The minimal prototype is faster in isolation but lacks request-policy
timeout/cancellation, framing, ownership, and retry authority; auto-reconnect
`always` was measured but is rejected because it performs unsafe automatic replay.

Fallback proposal, **not executed**: if the exact-head review or mandatory CI
fails, keep the merged Racket 9.3 migration and compatibility improvements, revert
only the transport integration to the legacy q pool for v1.02.00, and return the
frozen gate to the owner without redefining acceptance.

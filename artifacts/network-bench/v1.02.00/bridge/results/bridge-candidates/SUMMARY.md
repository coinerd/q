# Bridge candidate benchmark summary (diagnostic only)

Scope: `.planning/v102-network-bench/diagnostics/bridge/bridge-bench.rkt` only.
No production q `.rkt` file, q test, PR branch, commit, or push was touched.
Stages **g** and **h** are candidate complete stages under evaluation; they are
**not accepted changes** to production code.

## Commands and environment

Compile gate (pass, exit 0):

```
raco make .planning/v102-network-bench/diagnostics/bridge/bridge-bench.rkt
env PLTUSERHOME=/tmp/rkt93-user /tmp/rkt93/bin/raco make .planning/v102-network-bench/diagnostics/bridge/bridge-bench.rkt
```

Focused assertion test (pass, exit 0):

```
raco test .planning/v102-network-bench/diagnostics/bridge/equivalence-test.rkt
# WORKLOAD-EQUIVALENCE OK: 10 complete rows (e/f/g/h, counterfactual none)
# 8 tests passed
```

Smoke (Racket 9.3, pass, exit 0):

```
env PLTUSERHOME=/tmp/rkt93-user /tmp/rkt93/bin/racket -y \
  .planning/v102-network-bench/diagnostics/bridge/bridge-bench.rkt \
  --stage g --stage h --concurrency 4 --iterations 4 --warmup 1 \
  --leg smoke --out .../results/bridge-candidates/smoke.json
# WORKLOAD-EQUIVALENCE OK: 12 complete rows (e/f/g/h, counterfactual none)
# 0 unexpected errors/faults in either candidate
```

Single benchmark campaign (Racket 9.3, `PLTUSERHOME=/tmp/rkt93-user`):
stages `legacy,e,f,g,h`; concurrencies `4,16,32`; iterations 12; warmup 2;
`--counterfactual none`; all scenarios (`echo ttfb sse close malformed cancel`);
three interleaved rounds with `--repeat 0/1/2` written to `r0.json`, `r1.json`,
`r2.json`. Every round wrote 90 rows and printed
`WORKLOAD-EQUIVALENCE OK: 72 complete rows (e/f/g/h, counterfactual none)`.
All three rounds exited 0. No other benchmark campaign was run.

## Echo throughput (mean req/s across 3 rounds; median of per-round p50)

| stage | c4 | c16 | c32 |
|---|---|---|---|
| legacy | 2331 req/s, p50 2 ms | 3404 req/s, p50 5 ms | 2915 req/s, p50 11 ms |
| e | 1990 req/s, p50 2 ms | 2007 req/s, p50 8 ms | 2230 req/s, p50 14 ms |
| f | 1825 req/s, p50 2 ms | 1911 req/s, p50 8 ms | 1924 req/s, p50 15 ms |
| **g** | **3198 req/s, p50 1 ms** | **4474 req/s, p50 3 ms** | **4518 req/s, p50 6 ms** |
| **h** | **3500 req/s, p50 1 ms** | **4151 req/s, p50 4 ms** | **4007 req/s, p50 6 ms** |

These are single-machine, local-mock-server diagnostic numbers; no threshold
was changed and no result is a production acceptance decision.

## Errors and invariant counts (summed over all rounds/concurrencies; 1872 requests per stage/scenario)

| stage | echo/ttfb/sse/cancel errors | close errors (expected rejection) | malformed errors (expected rejection) |
|---|---:|---:|---:|
| legacy | 0 | 1872 | 0 |
| e | 0 | 1872 | 1872 |
| f | 0 | 1872 | 1872 |
| **g** | 0 | 1872 | 1872 |
| **h** | 0 | 1872 | 1872 |

`/close` has no status line, and `/malformed` has invalid `Content-Length`;
complete stages reject both with no accepted body bytes. g/h error messages are
the same as e's (`peer closed before status line` / `ambiguous framing`).

- **Cancellation clean counts:** g 1872/1872, h 1872/1872 cancel requests had
  `cancel-cleaned` set. No cancel errors and no worker hangs were observed for
  the head-worker strategy under the custodian-based cancellation shell.
- **SSE completeness:** g/h each parsed 7488 `data:` events over 1872 SSE
  requests (`4` per request) with zero errors and all terminating chunks seen.
- **Malformed rejection:** g/h rejected 1872/1872 malformed requests, zero
  body bytes accepted; `parse-rejections` matched.
- **Framing/body lifecycle:** g/h use the same `read-complete-body!` helper as
  e; echo c16 rows show 48 opens/48 closes and 576 reuses with zero
  fault-closes, evictions, or stale retries for each complete stage.
- **Auto-reconnect/replay:** disabled for g/h; no retry counters were bumped.

## Head-wait accounting (echo c16, one representative round)

| stage | `sync-attempts` / request | strategy counter / request | head timeouts |
|---|---:|---:|---:|
| e | 6 | n/a (per-line `sync/timeout`) | 0 |
| f | 6 | n/a (per-line count inferred from API) | 0 |
| **g** | 1 | `deadline-attempts` = 1 (one watchdog deadline) | 0 |
| **h** | 1 | `head-worker-attempts` = 1 (one channel wait) | 0 |

Cancel rows add one shell-level `sync-attempt` per request, so g/h cancel rows
show 2. Stage d/e per-line sync counts remain unchanged because they are the
behavior under investigation. `status-reads`/`header-reads` still count line
reads, not deadlines. No head deadline actually expired in the campaign.

## Candidate design notes

- **g:** a single watchdog thread sleeps for the request-policy head timeout,
  sets a private flag under a semaphore, and calls `break-thread` on the reader
  thread. Blocking `read-bytes-line` head reads replace per-line
  `sync/timeout (read-line-evt)`. A caught timeout is converted to stage d's
  `'timeout` head status, then to the same `response head timed out` error.
  The handler re-raises breaks that are not its own. No custom break tags are
  used. The watchdog is broken and joined in `dynamic-wind`. A standalone
  probe (not a benchmark) verified timeout conversion, successful-read
  cleanup with no late break, and re-raising of an unrelated break.
- **h:** one worker thread reads the entire head with blocking reads; the
  requester waits once on a channel with `sync/timeout`. On timeout the worker
  custodian is shut down, the worker is broken/joined, the connection is
  closed/evicted as faulty, and the same stage-d timeout error is raised. No
  stale-reuse replay is attempted. Worker errors are re-raised in the requester
  thread.
- The second `raco make` and all benchmark runs used Racket 9.3 with
  `PLTUSERHOME=/tmp/rkt93-user`; rows record `"racket": "9.3"`.

## Honest defects / caveats

- Stage g emitted a small number of uncaught `user break` stderr lines during
  the campaign (near close/malformed rows). They did **not** appear in row
  `error-messages`, did not change error/fault/deadline counters, and did not
  fail any invariant, but the watchdog termination path is noisy and the root
  cause was not isolated in this task. Treat this as an open diagnostic defect
  in candidate g, not a clean bill of health.
- The mock workload never delays the response head beyond the 5.0 s policy
  deadline, so the g watchdog-timeout and h worker-timeout paths were verified
  structurally/by probe for g, but were not exercised by the campaign rows.
- Stage h adds one custodian and one thread per request; `threads-started` and
  `custodians-created/shutdown` counts are higher than stage e by construction.
  No cancellation hang was observed, but broader custodian interaction is not
  proven by this local workload.

# Exact-head REQUEST_CHANGES disposition

Review target: PR #10148 head `e0096e2a7e8358b0b015cf71ba0357f41b70972f` against
base `b03534af890dd3974e198fae4a52f59a3d30cfff`. Decision: **REQUEST_CHANGES**,
not APPROVED. No formal GitHub review was submitted; this is the independent
exact-head review record retained from the prior investigation.

| # | Requested correction | Classification | Disposition at `8f0fa768d` |
|---:|---|---|---|
| 1 | Frozen W3 gate not met: echo c16 p50 8 > 5 ms and 1880 < 2678 req/s; echo c32 p50 13 > 10 ms and 2396 < 2803 req/s; TTFB c32 648 < 674 req/s. README honestly says NOT MET, so it cannot support acceptance. | Performance objection | Retained. Thresholds unchanged; no waiver; PR #10148 remains open and W3 acceptance is unresolved. |
| 2 | Machine-readable labels contradicted README: 90/120 rows used `implementation:integrated`, including silent-replay prototype legs; only 30 were `integrated-q-pool`. | Evidence deficiency | Fixed: 90 rows now `prototype`, 30 `integrated-q-pool`; README states the distinction. |
| 3 | Cancellation evidence did not cover full criterion 6: `stuck-cancels` measured worker-thread termination, not pooled-connection retirement; README claim of “zero stuck operations” was stronger than evidence. | Evidence deficiency | Partially fixed: README now says clean worker-thread cancels with zero stuck workers and explicitly discloses that connection retirement was not instrumented. Instrumentation gap remains open. |
| 4 | Provenance gap: the frozen results path and executed harness were untracked; PR contained only the artifacts copy, so exact evidence was not reproducible from PR head. | Evidence deficiency | Fixed: committed `bench.rkt.txt`, `diagnostics/bench-paired.rkt.txt`, paired/auto-reconnect/phase results, and `PERFORMANCE-RECOVERY.md`. |

## Reviewer-confirmed items

The review found no production transport defect. It confirmed source identity
(tree of `a7eaef97` equals `b03534af`), `#:auto-reconnect? #f` at
`llm/conn-pool.rkt:297`, q-owned one-shot stale-reuse retry at lines 649–692,
no-silent-replay tests at `tests/test-conn-pool.rkt:1044–1077`, and adapter
fault release on break/error at `llm/openai-compatible.rkt:402–414,551–560`.
No committed file claimed the gate passed.

REQUEST_CHANGES is not approval. Finding 1 remains unresolved; findings 2 and
4 are corrected; finding 3 is disclosed with narrowed language but remains an
evidence limitation, not a confirmed production defect.

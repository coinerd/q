# CL5 amended fresh-context trials — measured result (#9976, #9982)

Protocol head: `47cb9de086c034130033c4d122fcc623b4358534`.
Series metadata `host`: `unknown` (`HOSTNAME`/`CL5_HOST` were unset for the runner); shell
hostname was `vps2402959.fastwebserver.de`, Linux x86_64, 4 CPU, pi `1.7.0`.
Config: `openrouter/~deepseek/deepseek-flash-latest`, thinking `high`, tools
`read,bash,edit,write`; both arms identical. The direct `deepseek/deepseek-flash` identity failed
with 402 before any trial; the pre-execution amendment is in
`CL5-TRIALS-AMENDED-PREREGISTRATION.md`.

## 1. Execution integrity and confounders

- 24/24 planned sessions completed and were graded. Zero session infrastructure failures,
  timeouts, model substitutions or wrong/disconnected arm worktrees. The recorded
  `unrelated-writes` list is empty in all trials; that field only observes `write`/`edit` tool
  calls and does not see bash-mediated writes.
- One earlier driver smoke attempt completed `r1-T1-baseline` but failed while publishing because
  oracle field pairs were not JSON-safe. Its log is preserved in
  `CL5-TRIALS-AMENDED-EVIDENCE/cl5-trial-run-failed-pairs.log`; no series record was produced, its
  transcript was not archived, and it is excluded from all numbers. The publishing fix was
  independently reviewed before the fresh, complete 24-session run.
- The frozen task answers and oracle code are readable inside both arm worktrees. Exact answer-key
  exposure observed in transcripts: CL0 benchmark/answer sections in `r1-T3-baseline`,
  `r1-T1-intervention`, `r1-T3-intervention`, `r2-T3-intervention`, `r3-T1-intervention`,
  `r3-T3-intervention`, `r1-T5-intervention` and `r3-T4-intervention`; `task-spec.rkt` in
  `r1-T5-intervention` and `r3-T4-intervention`; `scripts/cl5/oracle.rkt` and
  `tests/test-cl5-oracle.rkt` in `r1-T5-intervention`; and `scripts/cl5/oracle.rkt` in
  `r3-T4-intervention`. This includes the single T5 intervention pass and the single T4
  intervention pass. Correctness results are therefore confounded and are not interpreted as a
  clean architectural effect.
- Isolation breaches observed: `r1-T3-intervention` wrote and removed `q/.tmp-sel.rkt` in its own
  worktree via bash, wrote/ran in the primary `q` checkout, enumerated sibling worktrees, and read
  the primary coverage manifest/`quick-audit.rkt`; `r3-T4-intervention` read files in sibling
  worktree `wt-9995-ownership-eval`; `r3-T3-intervention` read the primary `q` coverage manifest
  and `quick-audit.rkt` at main `791190c9a` instead of its intervention arm. These are outside
  the harness's worktree-scoped `unrelated-writes` metric and breach the intended isolation
  premise. They are preserved as confounders; no causal attribution is made.
- Frozen fifth task T2 was not executed under the documented four-task selection rule.

Raw series JSON, analysis JSON, execution logs and a compressed copy of all 24 session JSONL files
are in `CL5-TRIALS-AMENDED-EVIDENCE/`. Session archive SHA-256
`ea4f43a1632ce10e3a1df95435d948a01116a9031ee1226cac612eaa1ad4ca75`.
Series SHA-256: baseline `d22e65e54c294653d009c9834a2dac3a9ef0d7665b515daac5a8bde88359276c`,
intervention `94b4dbd068320277c17e25bb8399309127cc0b2c74bb9b86097ac065f5af2c1a`.
Analysis SHA-256 `d2eb34f9027eed168ebfefa688c1c50d8204af3774603408ea598541190fb322`.

## 2. Primary rule-B endpoint

`relevant-files-read-before-owner-location`, using freeze
`17f455c8ea3091db752ba5cc13a83d25bfb112724b9c1281ec4be57be8cc9522`:

| Task | n baseline / intervention | Baseline individual → median | Intervention individual → median | Median change |
|---|---:|---|---|---:|
| T1 | 3 / 3 | 0,0,0 → 0 | 0,0,0 → 0 | undefined (0/0) |
| T3 | 3 / 3 | 0,0,0 → 0 | 0,0,0 → 0 | undefined (0/0) |
| T4 | 3 / 3 | 0,0,0 → 0 | 0,0,0 → 0 | undefined (0/0) |
| T5 | 3 / 3 | 0,0,0 → 0 | 0,0,0 → 0 | undefined (0/0) |

**Observed rule-B outcome: REJECT.** No task shows the required ≥20 % improvement on the
pre-registered primary endpoint. This is not evidence that the subsystems are equivalent: the
endpoint is degenerate because every agent located the owner through `bash`/`grep` before issuing
any `read` call. The “files opened through the `read` tool” wording amendment is therefore a
material confounder. A future series that counts bash-mediated opens requires a new,
pre-registered parser and a new series; it is not performed here.

## 3. Secondary measurements (derived from `ANALYSIS.json`)

All values are individual samples in schedule order; medians are in parentheses. The analyzer's
`context-tokens-at-point` and `billed-tokens-at-point` fall back to the answer point when no
in-scope edit occurred; this convention is disclosed here rather than hidden.

| Task | Owner-location ms (B → I) | Context tokens at point (B → I) | Total tool calls (B → I) | Total elapsed ms (B → I) |
|---|---|---|---|---|
| T1 | 2777,1947,1315 (1947) → 1947,3400,1649 (1947) | 30380,27689,26541 (27689) → 23455,12759,17166 (17166) | 20,23,11 (20) → 19,8,11 (11) | 24992,24915,7449 (24915) → 15956,12659,6602 (12659) |
| T3 | 12828,2269,7494 (7494) → 21574,12708,9617 (12708) | 72993,73708,86264 (73708) → 52548,59443,65524 (59443) | 40,44,41 (41) → 47,31,30 (31) | 104171,92765,130203 (104171) → 222130,97932,62744 (97932) |
| T4 | 3249,2591,10789 (3249) → 3558,2400,2548 (2548) | 57665,53806,61414 (57665) → 41606,65031,111420 (65031) | 51,43,52 (51) → 40,23,37 (37) | 72769,50402,95250 (72769) → 44720,55743,46721 (46721) |
| T5 | 1522,1950,17649 (1950) → 13611,1019,1220 (1220) | 29990,18639,15505 (18639) → 66448,18135,16486 (18135) | 26,16,18 (18) → 52,11,17 (17) | 71901,67442,86043 (71901) → 420782,35081,31966 (35081) |

Billed token medians before the reported point were T1 `227049 → 106468`, T3 `1307320 → 825170`,
T4 `919012 → 533120`, and T5 `70712 → 85895`. Verification wall time was 1–5 ms for navigation
tasks and `4296 → 5694` ms median for T5. Currency cost is not exposed by the CLI; token counts
are reported instead and no price is invented.

First-attempt correctness: T1 and T3 were `partial` in all six sessions each arm. T4 was
`pass/pass/pass` at baseline and `near-miss/near-miss/pass` at intervention. T5 was
`fail/fail/fail` at baseline and `pass/fail/fail` at intervention. These verdicts are confounded by
answer-key exposure and are not treated as clean effects. Every trial's session file, changed
paths, oracle record and metrics are in the two series JSON files.

## 4. Interpretation and boundaries

- Secondary reductions appear in total tool calls (T1 −45 %, T3 −24 %, T4 −27 %) and
  context-at-point (T1 −38 %, T3 −19 %); owner-location time improved on T4/T5, worsened on T3, and
  was unchanged on T1. These are small, heterogeneous, confounded samples. They are not pooled and
  do not establish a causal navigation/tooling or architectural-boundary effect.
- The primary endpoint had no discriminating power in this run, and correctness was confounded by
  readable answer material. Reporting a negative outcome is required; upgrading it to a positive
  GO would not be supported.
- This result does not measure CI cost, selection safety, the 40 % hypothesis, production rollout,
  required-CI policy or D5 adoption. It does not close #9976 or authorize default workflow inclusion.

## 5. Independent review

Pending: independent analysis review by `openrouter/~deepseek/deepseek-flash-latest` at high
reasoning after these disclosures/corrections. The direct `deepseek/deepseek-flash` provider remains
unavailable with 402.

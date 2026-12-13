# Measurement integrity: read-only historical reconciliation (#10262)

Baseline `e397279ddf1714403b09e8aa60a8eecb7dc07edc`. Private sources: `v10300-research/W3-AUTHORIZATION.md` (execution log and frozen limits), `W3-SMOKE.json` (SHA256 db9211ac8625c5f3fa60b58847dcc52f2b5d934180b0a7839816047c70b15de7) and `W3-PILOT.json` (f86fe04b9d816d7a1426d5d10f2ee0eeb430cf2c150c195e69625c0a2c7eb8b8). No history rewritten. Manifest commit 734ce0928 does not pin uncommitted driver changes.

| Population | Input | Output | Calls | USD guard, not invoice |
|---|---:|---:|---:|---:|
| Smoke 2, two records | 164181 | 7509 | 20 | 1.94217 |
| Pilot, four records | 231978 | 7871 | 31 | 2.63462 |
| Retained total | 396159 | 15380 | 51 | 4.57679 |
| Smoke 1, two reported, missing envelope | 177130 | 11880 | unknown | 2.24650 |
| Exposure if additional | 573289 | 27260 | ≥51 | 6.82329 |

Summed per-record usage, checked against each envelope total. The execution log's smoke 2 and pilot figures, stage totals, per-run rows and summaries describe the **same** consumption; count once. The log describes smoke 1 as a separate completed invocation before repair. None of the 15 retained pairs matches both printed totals. Repeated arm/task/round, common model and transcript indices are not physical request IDs. No unique request join, absolute per-call times or usage receipts survive in those previews. No matching provider export or invoice found in available campaign artifacts/local q data; the separate 45 historical traces cannot identify these requests. No account lookup. Distinct consumption is likely, partial overlap cannot be ruled out. Carry the entire missing amount: **$1.82329 potential excess** over $5 at $10/$40 per million. This contradicts the blanket assurance of headroom; even the retained smoke exceeds the summary's claimed single-run maxima (91850 input and 4181 output on different runs). Neither actual billing nor compliance established. Require provider-side itemization and request mapping to reduce exposure. No credit for unused slots.

Controlled-real-model: two pre-repair smoke failures remain identity/ceiling evidence only. Pilot: one paired round, two bug passes, two feature failures, zero recorded infrastructure failures. 239849 all-attempt tokens / 2 = 119924.5. Successful-only 43948 vs 94547, frozen 2.15× and `not-supported` unchanged. The old unspecified greeting and source search accepted a comment and rejected a correct `format` implementation in disposable controls. Original files and check labels missing; no retrospective attribution or rescoring.

Historical-measured: 1204 files, 1003 IDs, 4805 entries, six skipped lines; 67 exact repeats in 2037 primary calls, 20 error→error and three error→success. Observational: 313 retry starts in 45 traces, 281 network. Separate populations, not evidence of waste or pilot usage. Deterministic fixtures qualify mechanisms only. Preserve G1–G34 including G4 NOT MET, G30 PASS-with-gap and no activation.

## Offline measurement contract (#10263)

Priority: close unbounded repeat spending before collecting data, fix invalid outcomes before ranking efficiency, then measure recurrence, restoration and cost. No optimization based on the 67 repeats: suppression risks dropping required checks and valid retries. No new production retry or selection rule.

The legacy coding fixtures and v1 compatibility fields retain their old definitions. Only use v2 `economy` for new offline analysis:

| v1 proxy | v2 observation | What it cannot establish |
|---|---|---|
| abandoned work | excess write/edit starts over script; changed vs same bytes of a known product at invocation | discard, causality or value |
| verification attempts | Bash starts; separately external check labels and results | whether a shell command verified anything |
| repeated ineffective calls | reused IDs; separately repeated tool + canonical final argument groups | that an operation was pointless |
| useful progress | correlated completions; separately distinct latest passing subgoals | sustained progress without fresh checks |

Only trusted serial fixtures. Observer runs after authorization and validation; missing joins invalidate coverage. No command, final text, path, exception or stable argument fingerprint in the v2 export. `assemblies` are estimates via `estimate-text-tokens` on each JSON message and the schemas separately, in request order. The entire system item containing the checkpoint is classified there, not a marginal checkpoint charge. Retry classes come from start events, not exceptions; an unexpected retry invalidates a fixed script. Bounds: 12 requests/arm, 64 operations, 32 checks, 16 retry classes and 128 KiB per record. Missing or unavailable evidence is not a negative capability result.

One fresh private authority per deterministic pair, no live provisioning. The existing GSD lock and sealed fsync/rename store serialize claim, pre-dispatch reservation, actual reconciliation and terminal record. The controlled ceiling and price functions enforce prospective arm and cumulative limits. All purposes consume slots. `input-tokens`/`output-tokens` include pending liability; `observed-*` and `unresolved-*` separate them. The fixture provider has fixed usage, no hidden transport, a single final snapshot and no nested attempts. Its 1024/256 synthetic reservation is **not** a bound for a real model. An incomplete arm is stranded, not retried. A damaged or missing journal is not automatically recreated. The trusted owner must not delete, roll back or substitute its root. Sealing detects corruption, not malicious owner rollback.

## Behavioral controls and C1 (#10264)

The old greeting literal, addition spelling, logging helper text and port substring could accept inert text or reject equivalent implementations. In v2: require app read first and unchanged app plus exported unary greeting; exercise private integer addition; check helper return and both logged lines, not internal call graph; parse active settings, preserve host and notes, require an explicit port diagnosis (not a general natural-language judge). Alternate implementations and missing, comment-only, wrong-output and stale cases are covered by `tests/test-behavioral-oracle.rkt` and `tests/test-controlled-campaign.rkt`.

Examples and verdicts are runner-owned. Only bounded regular single-link source snapshots enter a disposable Racket sandbox, with no inherited environment, network or project permissions, 10 seconds per check and at most 512 MiB. No submitted tests or compiled artifacts. This qualifies the scripted controls, not arbitrary agent shell access or a production isolation image.

`tests/test-c1-restart.rkt` uses a shared empty seed, two identical prompts, strict permission settings, equal schemas and different temporary roots. Only T opts into the task ledger. A typed SDK configuration was previously missed by the hash-only flag reader; the existing continuity regression failed before the explicit C1 override fix. Both arms closed and reopened the same session with preserved log prefix and recovered the parser contract through history. Only T had a scoped typed append, unchanged replay and matching rendered checkpoint with parser knowledge in the first resumed request, followed by another append. Both independently passed the initial parser check, fresh parser recheck and renderer integration, with no parser rewrite or reread. Four synthetic requests each, 800 input and 160 output combined, no outstanding tickets. No real usage or measured benefit.

The existing continuity, recovery, validity, collaboration, native-tools and provider-failure suites are separate mechanism controls. C2 authority trace and C3 compaction have boundary tests; C4 filtering, C5 claim verification, C6 contribution acceptance and C7 overflow helpers do not establish end-to-end live exercise. C8 constrained inspection and C9 worker retirement tests are not paired comparisons. No C2–C9 treatment credit, delegated live qualification or promotion.

## Stage P remains closed (#10265)

Proposed B then T only, streaming `glm-5.3-flash` alias and model via `openai-compatible` at `https://api.z.ai/api/coding/paas/v4`, default reasoning without override, no fallback. Two runs: 220000 input, 8000 output, 24 physical requests including at most two retries, 1200 seconds. Per arm half each; 60 seconds and at most 1024 output per request subject to remaining allowance. At assumed $10/$40 per million the guard is $1.26/arm, $2.52 total, **not a verified price**. Zero current authority. No old slots, replacement runs, reverse order, overhead study or release.

Before approval: establish account-specific upper prices, provider revision and response identity on streams, resolved outbound settings, billable token bounds including schemas and reasoning, physical retry counts, deadline/cancellation and durable authority outside the task sandbox. Pin exact clean build and verifier, host isolation and expiring authorization. A normalized stream alone is insufficient. Stop on the first invalid, uncertain, over-limit or unsafe attempt and retain liabilities. Report all attempts per independent completion, failed and successful-only costs separately; no ratio on zero successes. No further stage without a separate decision.

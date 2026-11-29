# CL5 Admission-Gap Assessment A1 — read-only

Status: **assessment only**. No admission-table change, detector deletion, contract weakening,
selector modification, CI change or dispatch was made. Reduced verification remains unauthorized.

## Scope and evidence

- Pinned revision: `c240d70245ad783546e58a2d97cdd081ba5b9cd8`.
- Input shadow record: `docs/reports/CL5-CONTRACT-REPAIR-A-SHADOW.json`, SHA-256
  `0b3f7edb07548af01349130a57d0de866b596ff1e52c25190f4b511173754265`.
- Machine-readable assessment: `docs/reports/CL5-ADMISSION-GAP-A1.json`, SHA-256
  `eda4140d6ead7846b93f27de62bf7db65e12240b57129f139d9ccb7f324c2c7b`.
- Generator: `scripts/cl5/admission-gap-a1.rkt`. It recomputes admission state, owner membership,
  capability hits, closure sizes, CI lane metadata and the source identifier scan; hand-reviewed
  obligation/detection classifications are explicit constants in the script.

## Summary

All 17 tests exist and execute or are scheduled in authoritative suites, but none is in the reviewed
quick-admission owner table. The gap is **missing ownership plus capability-heavy closures**, not a
stale generated record: `refresh-record!` only regenerates entries for table members, and every one
of these files has a capability hit on its own executed path. No amount of refresh adds them.

| Property | Count |
| --- | ---: |
| Unadmitted required tests assessed | 17 |
| Run in required PR fast lane | 14 |
| Scheduled/full-regression only | 3 |
| Focused boundary intent but effectful | 1 |
| Effect-boundary integration | 4 |
| Broad integration/security | 12 |
| Strong detection of a delivery-outcome obligation | 1 |
| Partial/indirect detection | 7 |
| No meaningful detection | 9 |
| Recommended detector-repair candidates | 2 |

CI execution is therefore not the primary gap. The missing link is between contract ownership,
`@covers` declarations and the reviewed admission universe.

## Classification of all 17

| Test | CI lane | Admission cause | Detection | Class |
| --- | --- | --- | --- | --- |
| `test-gsd-author-repair-go.rkt` | required fast | missing owner + own capability hit | none | broad integration |
| `test-gsd-author-session-reclaim.rkt` | required fast | missing owner + own capability hit | none | effect-boundary integration |
| `test-gsd-auto-review-integration.rkt` | required fast | missing owner + own capability hit | strong | focused boundary intent, effectful |
| `test-gsd-auto-review-loop-contract.rkt` | required fast | missing owner + own capability hit | indirect | broad integration |
| `test-gsd-auto-review-loop.rkt` | scheduled only | missing owner + slow/integration | partial | broad integration |
| `test-gsd-auto-review-production-contract.rkt` | required fast | missing owner + own capability hit | partial | broad integration |
| `test-gsd-auto-review-production.rkt` | scheduled only | missing owner + slow/integration | partial | broad integration |
| `test-gsd-campaign-decision.rkt` | required fast | missing owner + own capability hit | none | broad integration |
| `test-gsd-delivery-coordinator.rkt` | required fast | missing owner + dynamic-require hit | partial | effect-boundary integration |
| `test-gsd-delivery-finalize.rkt` | required fast | missing owner + own capability hit | none | effect-boundary integration |
| `test-gsd-delivery-ladder-wiring.rkt` | required fast | missing owner + own capability hit | indirect | broad integration |
| `test-gsd-delivery-runtime.rkt` | required fast | missing owner + own capability hit | partial | broad integration |
| `test-gsd-go-orchestrator.rkt` | required fast | missing owner + own capability hit | none | broad integration |
| `test-gsd-lost-author-finish-contract.rkt` | required fast | missing owner + own capability hit | none | effect-boundary integration |
| `test-gsd-lost-author-finish.rkt` | scheduled only | missing owner + slow/integration | none | broad integration |
| `test-gsd-proactive-red-cancellation.rkt` | required fast | missing owner + own capability hit | none | broad integration |
| `test-gsd-proactive-red-go.rkt` | required fast | missing owner + own capability hit | none | broad integration |

Full obligations, owners, closures, capability facts and file:line evidence are in the JSON record.

## Why most must remain broad

The 12 broad integration tests protect authenticated effects: journals, durable campaign records,
leases, Git receipt identity, owned Verify exit truth, process reaping and replay. Their value is the
real boundary, and their closures contain 240–283 modules with dozens of capability hits. Admitting
them would require dispositions for capabilities on their own executed paths; that would change the
meaning of the quick-admission gate rather than repair evidence.

The effect-boundary tests are also not candidates as written: they assert coordinator/finalize
effects, `campaign-result`/`campaign-outcome` values, or `delivery-effect-result` inputs, not the
pure `delivery-outcome` value contract. The admitted pure owner
`tests/test-gsd-delivery-stop-decision.rkt` already pins constructor shapes, predicate limits,
accessors, reason precedence and lossless review-rejection rendering.

## Semantic consumer verification

The require graph alone reports only `delivery-coordinator.rkt` as a direct dependent. A source
identifier scan for the six exported outcome identifiers found exactly four production modules:

- `extensions/gsd/delivery-outcome.rkt` (provider)
- `extensions/gsd/delivery-coordinator.rkt` (direct dependent and re-provider)
- `extensions/gsd/delivery-finalize.rkt` (typed retry authorization)
- `extensions/gsd/go-orchestrator.rkt` (outcome kind/message control flow)

The coordinator re-provides the identifiers at `extensions/gsd/delivery-coordinator.rkt:61-68` and
`:74-78`. `extensions/gsd/review-checkpoint.rkt` has a separate local prefix named
`review-rejected-message-prefix`; it is not a call consumer of the provider and is excluded by the
exact identifier scan. This is stronger than the lexical require graph but is still not a whole-program
proof; the contract declaration remains narrowly scoped to the three semantic consumers named in
Pilot A.

## Two candidate repairs, not authorizations

At most three were allowed; two are justified.

1. **`test-gsd-auto-review-integration.rkt` — extract a pure retry-authorization detector.**
   Exact predicate:

   ```racket
   (delivery-retry-decision kind data receipt)
   ;; => 'advance only when kind is 'review-rejected, data is a hash whose
   ;;    head/branch/attempt-id/attempt-fence match receipt and postmerge is #f;
   ;;    otherwise 'blocked
   ```

   Required failures: mutated message text still advances; stale typed identity blocks; `data #f`
   with message fallback blocks; an accessor returning the message instead of the typed hash blocks.
   The new detector must have no journal, temp-dir, subprocess, Git, parameter or clock in its
   closure. This repairs the strongest real gap without admitting an effectful integration test.

2. **`test-gsd-delivery-runtime.rkt` — extract a pure loop-outcome mapping detector.**
   Exact predicate:

   ```racket
   (loop-outcome-decision outcome durable-progress?)
   ;; => 'wave-blocked with delivery-outcome-message for any non-#f outcome;
   ;;    'ok/'delivered without durable readback never advances
   ```

   Required failures: kind/message accessor swap; constructor loses typed payload identity;
   fabricated `'ok` after no durable progress. The decision consumes an already-observed
   `durable-progress?` value, not campaign-loop effects.

No admission-table change or contract/selector change is proposed here. Each candidate needs a
fresh review and its own authorization before implementation.

## Conclusion

The 17-to-1 gap is explained by separate ownership and admission systems meeting a deliberately
small reviewed table. Most tests are correctly broad and should keep requiring comprehensive
coverage. The two proposed repairs would add focused pure detectors; they do not authorize reduced
verification. W3.3 mutation execution, W3.2, D5 adoption, additional contract registrations,
production selection and the 40% claim remain held.

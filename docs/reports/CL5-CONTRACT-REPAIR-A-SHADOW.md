# CL5 Contract Repair Pilot A — reproducible shadow result

Status: **shadow observation only**. No runner dispatch, production selection, required CI change,
admission policy change, scheduler change, campaign, W3.3 mutation execution, safety claim or 40%
claim was made.

## Pinned evidence

- Evaluated revision: `019dd5b9fc36115103f98a708a785f5304de0620` (merge of PR #10033).
- Command:

  ```sh
  racket scripts/cl5/contract-repair-a-shadow.rkt \
    --root . \
    --revision 019dd5b9fc36115103f98a708a785f5304de0620 \
    --out docs/reports/CL5-CONTRACT-REPAIR-A-SHADOW.json
  ```

- Record schema: `cl5-contract-repair-a-shadow/1`.
- Record SHA-256: `0b3f7edb07548af01349130a57d0de866b596ff1e52c25190f4b511173754265`.
- Comprehensive test surface: 1,542 files, digest
  `b8fd32efb97081d66818ed25626fa65746cd34934b25602fe33e6939b6f9173f`.

## Cases

| Case | Changed module | Contract verdict | Bridge instruction | Required | Missing required | Unadmitted required | Guard | Shadow instruction |
| --- | --- | --- | --- | ---: | ---: | ---: | --- | --- |
| provider | `extensions/gsd/delivery-outcome.rkt` | `covered` | `run-required` | 18 | 0 | 17 | `selected` | `run-comprehensive` |
| consumer | `extensions/gsd/delivery-coordinator.rkt` | `escalate` | `run-comprehensive` | 0 | 0 | 0 | `escalate` | `run-comprehensive` |
| hidden coupling | `extensions/gsd/review-checkpoint.rkt` | `escalate` | `run-comprehensive` | 0 | 0 | 0 | `escalate` | `run-comprehensive` |

Provider required-set digest:
`33fbd10a6e98c8ecf9639e1535a44ee598d658e2af0e569c1020391e64539eab`.
The 18 required tests all exist; none is missing. The admitted provider detector is
`tests/test-gsd-delivery-stop-decision.rkt`. The other 17 are declared consumer/orchestration
detectors that are not freshly admitted, so the shadow lane deliberately keeps the full
1,542-file comprehensive fallback.

## Acceptance criteria

- **Independently reviewed behavioral contract**: yes, PR #10033 design document and reviewed
  declaration.
- **Executable tests detect realistic violations**: yes, nine detector tests plus four negative
  controls that made the copied admitted detector fail in the implementation review.
- **Provider and consumer obligations verified**: yes, direct provider/dependent boundary plus
  re-provided accessor consumers; authenticated effects remain in the coordinator.
- **No missing required detectors**: yes, zero missing required files for the provider case.
- **Conservative escalation outside the proven boundary**: yes, coordinator and hidden-coupling
  cases both escalate and retain comprehensive fallback.
- **Reproducible shadow result**: yes, the committed JSON regenerates byte-for-byte from the pinned
  revision; the focused result test enforces the key invariants.
- **No production claims**: yes. The bridge's `run-required` verdict is recorded only as a shadow
  observation; the effective shadow instruction remains `run-comprehensive` for unresolved admission
  effects.

## Interpretation

Pilot A shows that the pure delivery-outcome value/decision boundary can be modeled with a genuine
contract and a detector that detects realistic violations. It does **not** yet demonstrate safe cost
saving: 17 of 18 required tests lack fresh admission, and the shadow lane therefore retains the
comprehensive fallback. This is the conservative outcome required by the pilot, not a reduced-verification
approval. Further work on consumer admission or architectural coupling needs a separate decision.

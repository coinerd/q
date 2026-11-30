# CL5 Contract Repair B1 — corrected shadow result

Status: reproducible shadow evidence at the corrected revision. This does **not** admit the detector,
register a contract, change required CI, change the selector/scheduler, authorize production
selection, or establish efficiency, safety or the 40% claim.

Evaluated revision: `b1410006eda9a2a2f08eea84137af3c20599e5e6`.

Record: `CL5-CONTRACT-REPAIR-B1-CORRECTED-SHADOW.json`.
SHA-256: `7e68cacdd82541356e7dc696d2673c9d321987b7314f2368a68dd9d07cd5855d`.

## Corrections covered

- absent or explicitly `#f` identity fields now produce `blocked/stale-identity`;
- whitespace-only strings inside findings lists now produce `blocked/missing-findings`;
- the durable findings validator delegates to the same normalized owner;
- historical as-found behavior is retained in `CL5-B1-QUALIFICATION.md`, with the intentional delta
  in `CL5-B1-SEMANTIC-CORRECTION.md`.

## Detected boundary

| Property | Result |
| --- | --- |
| Decision module SHA-256 | `721e83d8614fd35fdfecd2927aa8b156020841f11868c93b89582e460a1cbf62` |
| Detector SHA-256 | `41c9adebd98551a41a07fe6f9c6b004339878525c9f42ff536393af9930d708b` |
| Pure closure files | 3 |
| Capability hits | none |
| Production call site | `extensions/gsd/review-checkpoint.rkt` |
| Real route | `extensions/gsd/delivery-finalize.rkt` |
| Typed-source guard | present |
| A1 negatives | all five have executable owners |
| Admission | `rejected` / `not an admitted owner` |
| Classification | `focused-unit`, `strong` at the pure boundary |
| Shadow lane | `run-comprehensive` |
| Contract verdict | `escalate` with `unmapped-contract` and `no-required-tests` |
| Comprehensive surface | 1,544 files |
| Comprehensive digest | `e079daad8c6066a945981aba60ace9328eb23f73f47f72df04927bcf9f25c5b8` |

## Policy consequence

`tests/.quick-admission.rktd` is the evidence half of `./qt quick` admission: it can refuse an owner
but cannot admit one absent from the reviewed owner table in `scripts/testing/quick-audit.rkt`. It
does not control CI lanes or required checks. The detector is already in the CI fast lane, so
admission would not reduce or change authoritative verification.

A complete contract-registry entry still escalates with `no-consumer-detector` because no detector
currently declares `@covers extensions/gsd/review-checkpoint.rkt`. That conservative escalation is
retained; no consumer is omitted to manufacture coverage.

## History

The prior shadow result at `3e5deff4` with SHA-256
`37ea69c6e690ee248160afe3686c006622f1a2007b1da1afd0d0bb23eabeef8a` remains preserved. This corrected
record supersedes it for admission consideration only.

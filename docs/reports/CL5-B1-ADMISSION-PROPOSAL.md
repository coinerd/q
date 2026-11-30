# CL5 B1 minimal contract-registration and admission proposal

Status: **scoped admission applied under the supervisor's conditional GO**. This document preserves
the original proposal and records the reviewed post-admission state. It does not authorize production
selection, required-CI change, scheduler change or reduced verification.

## Historical proposal state

At the original `3e5deff4` shadow revision:

- `scripts/cl5/contract-escalation.rkt` had no entry for
  `extensions/gsd/delivery-retry-decision.rkt`.
- `tests/.quick-admission.rktd` had no owner record for
  `tests/test-gsd-delivery-retry-decision.rkt`.
- Shadow verdict was `escalate`, `new_module_registered? #f`, admission `rejected`, shadow lane
  `run-comprehensive`.
- Authority-table SHA-256 pins were
  `869317acc9e48462295e9c29ae551bd91977162d64ae759d9d188bf73d463b4f` and
  `d7b58e08e2faeb868e72ab8e8882a5a40b7ba13eb6ddc5581faf3db524e4b88b`.

## Applied authority state

After the scoped patch, authority-table SHA-256 pins are:

- `scripts/cl5/contract-escalation.rkt`:
  `f2e69c664e5ffe984efc252e2ab69c257450a7d243fd8844aa117c1705688d23`;
- `tests/.quick-admission.rktd`:
  `49d0bee47922a3225455cb7f3aed6c66b0d169498475c1f882e27e0cdffeb634`.

The registry entry and admission owner below are now applied. No required CI lane, workflow,
selector or scheduler was changed.

## Proposed contract registration (applied as scoped)

Add exactly one registry entry to `default-registry`:

```racket
(hasheq 'module
        "extensions/gsd/delivery-retry-decision.rkt"
        'kind
        'protocol
        'consumers
        (list "extensions/gsd/review-checkpoint.rkt"
              "extensions/gsd/review-rejection.rkt"
              "extensions/gsd/delivery-journal.rkt")
        'tests
        (list "tests/test-gsd-delivery-retry-decision.rkt"))
```

Rationale:

- `review-checkpoint.rkt` is the real production consumer of the decision;
- `review-rejection.rkt` consumes the shared findings normalization owner;
- `delivery-journal.rkt` is a graph-known dependent after the durable validator was aligned with the
  same normalization owner; omitting it would fail `partial-consumers`;
- `delivery-finalize.rkt` is the real route into the checkpoint but is not a direct importer, so it
  remains a consumer obligation in the qualification package rather than a registry consumer;
- no broad integration test is reclassified as a lightweight detector.

## Proposed admission change (applied as scoped)

Admit only `tests/test-gsd-delivery-retry-decision.rkt`, with a freshly generated record at the
approved head. The record must contain the test plus its pure closure
(`extensions/gsd/delivery-outcome.rkt`, `extensions/gsd/delivery-retry-decision.rkt`) and zero
capability hits. Do not copy the historical hashes from the `3e5deff4` shadow record because the
qualification tests changed the detector file.

## Preconditions before this proposal may be applied

1. Owner decision on the two latent semantic gaps in `CL5-B1-QUALIFICATION.md`:
   - absent/`#f` identity equality;
   - whitespace-only strings inside findings lists.
2. Regenerate the B1 shadow record at the exact approved head and verify decision digest, detector
   digest, pure closure and comprehensive fallback.
3. Independent review of the regenerated record and the two authority-table patches.
4. Green exact-head CI for the authority-table change.
5. Only after admission is separately authorized: repeat the real-selector shadow and measure
   whether the repaired boundary avoids unnecessary comprehensive escalation.

## Non-goals

This proposal does not admit the coordinator-checkpoint classifier, register additional contracts,
change required CI, change the selector or scheduler, execute W3.3/W3.2, adopt D5, change the 40%
claim, or weaken any authenticated-effect integration test.

---

## Post-correction note

The semantic correction in `CL5-B1-SEMANTIC-CORRECTION.md` changes the detector bytes, so the
admission record must be regenerated at the corrected head rather than copied from the historical
`3e5deff4` shadow. The applied registry entry is `'protocol` with all three graph-known consumers
(`review-checkpoint.rkt`, `review-rejection.rkt`, `delivery-journal.rkt`). Current coverage manifest data still has no
detector declaring `@covers extensions/gsd/review-checkpoint.rkt`, so a complete declaration is
expected to escalate with `no-consumer-detector`; that is conservative and must be reported in the
corrected shadow rather than hidden by omitting a consumer.

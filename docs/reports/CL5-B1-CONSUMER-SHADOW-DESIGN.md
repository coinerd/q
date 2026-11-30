# CL5 B1 consumer-detector shadow — design

Evaluation-only repeat of the admitted-owner shadow after qualifying the `review-checkpoint.rkt`
consumer detector. No production selection, CI, scheduler or verification-policy change.

Pinned source tree: `f00b5c7ecdbbec593f11561779a059b617b7e58d` (data commit containing the frozen
workload and selection). Dispatch head differs only by this workflow and design document.

- Workload SHA-256: `ffe1e3dc560d7c3821e93645da36ea0378841ea3365aa11caca0894f32fff7bc` (same
  workload as the previous admitted-owner shadow).
- Selection file SHA-256: `e4dd1347e42ce4b09f26e169ffa1b171d6ede78a6297f096f4611e9cd48839bf`.
- Selection digest: `bd24468d925527c63441b3fe181b7c597f779a155cc4bb5b57476fd08e366aaa`.
- Expected case verdict: `covered`, instruction `run-required`, zero escalations.
- Expected surfaces: required 7, selected 7, comprehensive 9.
- Authority pins unchanged: registry `f2e69c66…`, admission `49d0bee4…`.
- Selector code unchanged from the pinned authority.

The previous admitted-owner result (selected 14, comprehensive 9, sole `no-consumer-detector`,
`S = -1.1650134645562509`) remains preserved and is not overwritten. This repeat asks only whether
the consumer qualification removes the escalation and reduces the selected surface under comparable
host and workload conditions. Any saving is still one bounded case and cannot support a general
efficiency or safety claim.

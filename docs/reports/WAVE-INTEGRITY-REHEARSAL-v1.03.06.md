# Wave-integrity permanence rehearsal — v1.03.06

Milestone #923, integrity harness convention. The W6 directory denotes the
integrity harness, not an additional milestone wave. See
`WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.03.06.md`.

Run `python3 artifacts/wave-delivery-integrity/v1.03.06-w6/raw/injection-matrix-gen.py`
from the repository root. It runs `scripts/ci/inject-wave-defect.rkt` in
scratch fixtures, writes `artifacts/wave-delivery-integrity/v1.03.06-w6/injection-matrix.json`
and binds the generator, matrix and report in SHA256SUMS. Acceptance requires
all F1–F13 refused, not merely a successful generator exit. This is not a
provider exercise.

Rehearsal head `7b3ca485de90d83d133ee6bae41d0aacbb1c9ce6` (generation-time tip).

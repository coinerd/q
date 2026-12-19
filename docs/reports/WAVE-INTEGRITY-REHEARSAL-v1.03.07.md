# Wave-integrity permanence rehearsal — v1.03.07

Milestone #923, integrity harness convention. The W6 directory denotes the
integrity harness, not an additional milestone wave. See
`WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.03.07.md`.

Run `python3 artifacts/wave-delivery-integrity/v1.03.07-w6/raw/injection-matrix-gen.py`
from the repository root. It runs `scripts/ci/inject-wave-defect.rkt` in
scratch fixtures, writes `artifacts/wave-delivery-integrity/v1.03.07-w6/injection-matrix.json`
and binds the generator, matrix and report in SHA256SUMS. Acceptance requires
all F1–F13 refused, not merely a successful generator exit. This is not a
provider exercise.

Rehearsal head `ca708af44cb5b19cf5b933c06293c444707e69fa` (generation-time tip).

# Wave-integrity permanence rehearsal — v1.03.05

Milestone #922, integrity harness convention. The W6 directory denotes the
integrity harness, not an additional milestone wave. See
`WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.03.05.md`.

Run `python3 artifacts/wave-delivery-integrity/v1.03.05-w6/raw/injection-matrix-gen.py`
from the repository root. It runs `scripts/ci/inject-wave-defect.rkt` in
scratch fixtures, writes `artifacts/wave-delivery-integrity/v1.03.05-w6/injection-matrix.json`
and binds the generator, matrix and report in SHA256SUMS. Acceptance requires
all F1–F13 refused, not merely a successful generator exit. This is not a
provider exercise.

Rehearsal head `e3040bab7c80c0dcb3b8149632ad6bfe7d5b281a` (generation-time tip).

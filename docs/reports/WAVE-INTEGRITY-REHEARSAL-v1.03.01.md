# Wave-integrity permanence rehearsal — v1.03.01

Milestone #918, #10266. The W6 directory denotes the integrity harness,
not an additional milestone wave. See `WAVE-DELIVERY-INTEGRITY-CONTRACT-v1.03.01.md`.

Run `python3 artifacts/wave-delivery-integrity/v1.03.01-w6/raw/injection-matrix-gen.py`
from the repository root. It runs `scripts/ci/inject-wave-defect.rkt` in
scratch fixtures, writes `artifacts/wave-delivery-integrity/v1.03.01-w6/injection-matrix.json`
and binds the generator, matrix and report in SHA256SUMS. Acceptance requires
all F1–F13 refused, not merely a successful generator exit. This is not a
provider exercise.

Rehearsal head `3976f04f4cef1e30ec9a4f7a606ab7dba8f2bee1` (generation-time tip).

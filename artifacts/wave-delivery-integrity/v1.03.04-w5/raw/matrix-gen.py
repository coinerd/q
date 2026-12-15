#!/usr/bin/env python3
"""v1.03.04 W5 artifact generator (deterministic, re-runnable).

Default mode: regenerate provenance-matrix.json and SHA256SUMS for this
artifact directory byte-identically.

Determinism contract: sorted keys, 1-space indent, trailing newline; no
timestamps; recorded git identities are stable pinned inputs. The milestone's
raw gate-evidence files are digested as committed inputs; the plan binding is
the frozen sha256 of `.planning/PLAN-V1.03.02.md` (external original plan;
owner revised the release scope to offline only, see the bound evidence),
recorded as a constant — the same binding convention as earlier release
generators. No live git state is read on regeneration.
"""
import hashlib
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ARTDIR = os.path.dirname(HERE)
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(ARTDIR)))

PLAN_SHA256 = "67001f652b5f548163ad4f8c90192f1a72c48d18e97e6ba7ce95206751f8578c"
RECORDED_HEAD = "59803ea1c9e0808c07ce15735f3c2be37c5948f1"


def canon(obj):
    return json.dumps(obj, indent=1, sort_keys=True, ensure_ascii=True) + "\n"


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def main():
    raw_dir = os.path.join(ARTDIR, "raw")
    raw_files = sorted(f for f in os.listdir(raw_dir) if f != "matrix-gen.py")

    raw_entries = []
    for f in raw_files:
        p = os.path.join(raw_dir, f)
        raw_entries.append({
            "path": os.path.relpath(p, ROOT),
            "sha256": sha256_file(p),
        })

    matrix = {
        "schema": "artifact-provenance-matrix/1",
        "plan": PLAN_SHA256,
        "milestone": 921,
        "wave": "W5",
        "issue": 10292,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "current-wave head/sha/commit/tree fields must resolve and be ancestors of the wave tip",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required for the current wave",
        },
        "artifacts": raw_entries,
        "generator": {
            "path": os.path.relpath(os.path.join(raw_dir, "matrix-gen.py"), ROOT),
            "sha256": sha256_file(os.path.join(raw_dir, "matrix-gen.py")),
        },
    }
    matrix_path = os.path.join(ARTDIR, "provenance-matrix.json")
    with open(matrix_path, "w", encoding="utf-8") as f:
        f.write(canon(matrix))

    sums_targets = [matrix_path, os.path.join(raw_dir, "matrix-gen.py")] + [
        os.path.join(raw_dir, f) for f in raw_files
    ]
    sums_lines = []
    for p in sorted(sums_targets):
        rel = os.path.relpath(p, ROOT)
        sums_lines.append(f"{sha256_file(p)}  {rel}")
    with open(os.path.join(ARTDIR, "SHA256SUMS"), "w", encoding="utf-8") as f:
        f.write("\n".join(sums_lines) + "\n")
    print(matrix_path)
    return 0


if __name__ == "__main__":
    sys.exit(main())

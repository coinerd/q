#!/usr/bin/env python3
"""v1.02.06 W5 artifact generator (deterministic, re-runnable).

Default mode: regenerate provenance-matrix.json and SHA256SUMS for this
artifact directory byte-identically.

Determinism contract: sorted keys, 1-space indent, trailing newline; no
timestamps; recorded git identities are stable inputs. The milestone's raw
benchmark evidence files are digested as committed inputs; the plan binding
is the frozen sha256 of `.planning/v10206-research/PLAN-V1.02.06-W4.md`
(outside this repository, the plan that authorizes v1.02.06 W4 integrated
qualification and release preparation), recorded as a constant — the same
binding convention as the v1.00.31 campaign's register and the
v1.02.05 generator.
"""
import argparse
import hashlib
import json
import os
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ARTDIR = os.path.dirname(HERE)
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(ARTDIR)))

PLAN_SHA256 = "745cfaf44faf2a1fec8f59bed83f5eba50fee9267b0787af057af15835240e61"


def canon(obj):
    return json.dumps(obj, indent=1, sort_keys=True, ensure_ascii=True) + "\n"


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def git(*args):
    return subprocess.run(["git", *args], capture_output=True, text=True, check=True).stdout.strip()


def main():
    parser = argparse.ArgumentParser()
    parser.parse_args()

    raw_dir = os.path.join(ARTDIR, "raw")
    raw_files = sorted(f for f in os.listdir(raw_dir) if f != "matrix-gen.py")

    raw_entries = []
    for f in raw_files:
        p = os.path.join(raw_dir, f)
        raw_entries.append({
            "path": os.path.relpath(p, ROOT),
            "sha256": sha256_file(p),
        })

    # R2: the recorded head is a PINNED OBSERVATION, not a live input.
    # Regeneration reads it from the committed matrix (when present) so the
    # artifact stays byte-identical at any later commit; a fresh matrix
    # records the generating head once.
    matrix_path_check = os.path.join(ARTDIR, "provenance-matrix.json")
    if os.path.exists(matrix_path_check):
        with open(matrix_path_check) as f:
            existing = json.load(f)
        head = existing["recorded-head"]
    else:
        head = git("rev-parse", "HEAD")
    matrix = {
        "schema": "artifact-provenance-matrix/1",
        "plan": PLAN_SHA256,
        "milestone": 912,
        "wave": "W5",
        "issue": 10209,
        "recorded-head": head,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "current-wave head/sha/commit/tree fields must resolve and be ancestors of the wave tip",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required for the current wave",
        },
        "artifacts": raw_entries,
        "generator": {
            "path": os.path.relpath(os.path.join(raw_dir, "matrix-gen.py"), ROOT),
            "sha256": sha256_file(os.path.join(raw_dir, "matrix-gen.py"))
        }
    }
    matrix_path = os.path.join(ARTDIR, "provenance-matrix.json")
    with open(matrix_path, "w") as f:
        f.write(canon(matrix))

    sums_targets = [matrix_path, os.path.join(raw_dir, "matrix-gen.py")] + [
        os.path.join(raw_dir, f) for f in raw_files
    ]
    sums_lines = []
    for p in sorted(sums_targets):
        rel = os.path.relpath(p, ROOT)
        sums_lines.append(f"{sha256_file(p)}  {rel}")
    with open(os.path.join(ARTDIR, "SHA256SUMS"), "w") as f:
        f.write("\n".join(sums_lines) + "\n")
    print(matrix_path)
    return 0


if __name__ == "__main__":
    sys.exit(main())

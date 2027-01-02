#!/usr/bin/env python3
"""Generate the canonical W5 provenance matrix for v1.03.13.

Run from the repository root:
    python3 artifacts/wave-delivery-integrity/v1.03.13-w5/raw/matrix-gen.py

All constants below are pinned observations from independently reviewed records;
this generator never recommends or authorizes a version.
"""
import hashlib
import json
import os
import sys

VERSION = "1.03.13"
BASELINE = "3fad0caad5e6344cd87588ee5d470b9f58236e72"
REVIEWED = "1e625b09168789723a42cc0cf9520755df8c8db3"
MERGE = "b1ebedb9a66a1e947fc290ded3d4e37ea95875f9"
RECORDED_HEAD = "b1ebedb9a66a1e947fc290ded3d4e37ea95875f9"
RAW_FILES = [
    "w1-gate-evidence.txt",
    "w2-gate-evidence.txt",
    "w3-gate-evidence.txt",
    "w4-gate-evidence.txt",
    "w5-gate-evidence.txt",
]
ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", "..", ".."))
ARTDIR = os.path.join(ROOT, "artifacts", "wave-delivery-integrity", "v%s-w5" % VERSION)
RAW_DIR = os.path.join(ARTDIR, "raw")


def sha256_file(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for block in iter(lambda: handle.read(65536), b""):
            digest.update(block)
    return digest.hexdigest()


def canon(obj):
    return json.dumps(obj, sort_keys=True, indent=1, ensure_ascii=False) + "\n"


def main():
    raw_entries = []
    for name in RAW_FILES:
        path = os.path.join(RAW_DIR, name)
        raw_entries.append({
            "path": os.path.relpath(path, ROOT),
            "sha256": sha256_file(path),
        })
    matrix = {
        "version": VERSION,
        "milestone": 930,
        "wave": "W5",
        "issue": 10416,
        "baseline": BASELINE,
        "reviewed": REVIEWED,
        "merge": MERGE,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "The accepted #10432 squash is the observation head. Its tree equals the reviewed PR tree.",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required",
            "gate-honesty": "Independent research review and offline acceptance only. W17, r16 and r17 ABSTAIN. No activation.",
        },
        "artifacts": raw_entries,
        "generator": {
            "path": os.path.relpath(os.path.join(RAW_DIR, "matrix-gen.py"), ROOT),
            "sha256": sha256_file(os.path.join(RAW_DIR, "matrix-gen.py")),
        },
    }
    matrix_path = os.path.join(ARTDIR, "provenance-matrix.json")
    with open(matrix_path, "w", encoding="utf-8") as handle:
        handle.write(canon(matrix))
    targets = [matrix_path, os.path.join(RAW_DIR, "matrix-gen.py")] + [
        os.path.join(RAW_DIR, name) for name in RAW_FILES
    ]
    with open(os.path.join(ARTDIR, "SHA256SUMS"), "w", encoding="utf-8") as handle:
        handle.write("\n".join(
            "%s  %s" % (sha256_file(path), os.path.relpath(path, ROOT))
            for path in sorted(targets)
        ) + "\n")
    print(matrix_path)
    return 0


if __name__ == "__main__":
    sys.exit(main())

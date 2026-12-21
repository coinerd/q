#!/usr/bin/env python3
"""Generate the canonical W5 provenance matrix for v1.03.09.

Run from the repository root:
    python3 artifacts/wave-delivery-integrity/v1.03.09-w5/raw/matrix-gen.py

All constants below are pinned observations from independently reviewed records;
this generator never recommends or authorizes a version.
"""
import hashlib
import json
import os
import sys

VERSION = "1.03.09"
BASELINE = "a970ca16c5e8fde17ea7e78b4132d6fb16224d9d"
REVIEWED = "e317f0241"
MERGE = "bd7fa120351284002e7b6642b6caebe42df37b4f"
RECORDED_HEAD = "bd7fa120351284002e7b6642b6caebe42df37b4f"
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
        "milestone": 926,
        "wave": "W5",
        "issue": 10354,
        "baseline": BASELINE,
        "reviewed-head": REVIEWED,
        "merge": MERGE,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "evidence/CI survey head is an ancestor of the final head; reviewed tree d8edc3bf69cd02d489a49652033c1d48d4c3d622 equals merge tree; protected CI clean at exact W1-W5 head; final RC qualification recorded in .planning/PLAN-V1.03.09-RELEASE.md",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required",
            "gate-honesty": "ABSTAIN, 0/4 paired evidence and frozen metrics retained; no new performance claim; protected CI authoritative",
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

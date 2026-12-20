#!/usr/bin/env python3
"""Generate the canonical W5 provenance matrix for v1.03.08.

Run from the repository root:
    python3 artifacts/wave-delivery-integrity/v1.03.08-w5/raw/matrix-gen.py

All constants below are pinned observations from independently reviewed records;
this generator never recommends or authorizes a version.
"""
import hashlib
import json
import os
import sys

VERSION = "1.03.08"
BASELINE = "f678da0a12bc75633031b54e2a744b0b4463c253"
REVIEWED = "f678da0a12bc75633031b54e2a744b0b4463c253"
MERGE = "f678da0a12bc75633031b54e2a744b0b4463c253"
RECORDED_HEAD = "f678da0a12bc75633031b54e2a744b0b4463c253"
RAW_FILES = [
    "w1-gate-evidence.txt",
    "w2-gate-evidence.txt",
    "w3-gate-evidence.txt",
    "w4-gate-evidence.txt",
    "w5-gate-evidence.txt",
    "w6-gate-evidence.txt",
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
        "milestone": 925,
        "wave": "W5",
        "issue": 10341,
        "baseline": BASELINE,
        "reviewed-head": REVIEWED,
        "merge": MERGE,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "evidence/CI survey head is an ancestor of the final head; W6 reviewed tree 50f58e351d176d8fcf834a89907b877e9c03f618 equals W6 merge tree; protected CI clean at exact W1-W6 head; final RC qualification recorded in .planning/PLAN-V1.03.08-RELEASE.md",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required",
            "gate-honesty": "ABSTAIN and 0/4 retained; offline-only W6 scaling claims; protected CI authoritative",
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

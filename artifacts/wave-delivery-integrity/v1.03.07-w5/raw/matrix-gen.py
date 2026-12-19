#!/usr/bin/env python3
"""Generate the canonical W5 provenance matrix for v1.03.07.

Run from the repository root:
    python3 artifacts/wave-delivery-integrity/v1.03.07-w5/raw/matrix-gen.py

All constants below are pinned observations from independently reviewed records;
this generator never recommends or authorizes a version.
"""
import hashlib
import json
import os
import sys

VERSION = "1.03.07"
BASELINE = "731e94e501fd36c51580823483841f55c064ad16"
REVIEWED = "e06be71ff3d7281f3cdb2327593d06c4b1496ab2"
MERGE = "ca708af44cb5b19cf5b933c06293c444707e69fa"
RECORDED_HEAD = "ca708af44cb5b19cf5b933c06293c444707e69fa"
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
        "milestone": 924,
        "wave": "W5",
        "issue": 10317,
        "baseline": BASELINE,
        "reviewed-head": REVIEWED,
        "merge": MERGE,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "evidence/CI survey head is an ancestor of the final head; PR #10335 reviewed tree 9cf3e233433e1a5683375671d1fdf9b66e8e7ae6 equals merge tree; protected CI clean at exact head (release-readiness skipped)",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required",
            "gate-honesty": "ABSTAIN and 0/4 retained; local toolchain limits recorded; protected CI authoritative",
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

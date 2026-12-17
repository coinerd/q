#!/usr/bin/env python3
"""v1.03.06 W5 artifact generator (deterministic, re-runnable).

Default mode: regenerate provenance-matrix.json and SHA256SUMS for this
artifact directory byte-identically.

Determinism contract: sorted keys, 1-space indent, trailing newline; no
timestamps; recorded git identities are stable pinned inputs. The wave raw
gate-evidence files are digested as committed inputs; the plan binding is the
sha256 of `.planning/PLAN-V1.03.06.md` (external original plan; repo-external so
only the coordinator can re-verify), recorded as a constant. No live git state
is read on regeneration. All raw evidence is genuine output recorded in
.planning/VALIDATION-V1.03.06.md; no result is fabricated.
"""
import hashlib
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ARTDIR = os.path.dirname(HERE)
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(ARTDIR)))

PLAN_SHA256 = "5f61960956b28e809a54ea945f62c82387994d1a32cb654c1d619db26a485595"
ACCEPTANCE_SHA256 = "91d5aa06ebe8aa66a5d2a32a514eb83c76819f7c420fadb0b8113c6b596f9160"
VALIDATION_SHA256 = "9f4c248f886402ce9bede69919e78ee0d204ce2894e63cca52e96f5911c43327"
RECORDED_HEAD = "RC-FREEZE-HEAD"
BASELINE = "cd5374df617ac8a6a922a731bd7ff97f971ba164"
REVIEWED = "ec7c85d8a"
MERGE = "7b3ca485de90d83d133ee6bae41d0aacbb1c9ce6"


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
    raw_entries = [{"path": os.path.relpath(os.path.join(raw_dir, f), ROOT),
                    "sha256": sha256_file(os.path.join(raw_dir, f))} for f in raw_files]
    matrix = {
        "schema": "artifact-provenance-matrix/1",
        "plan": PLAN_SHA256,
        "acceptance-criteria-sha256": ACCEPTANCE_SHA256,
        "validation-sha256": VALIDATION_SHA256,
        "baseline": BASELINE,
        "reviewed-head": REVIEWED,
        "merge": MERGE,
        "milestone": 923,
        "wave": "W5",
        "issue": 10310,
        "recorded-head": RECORDED_HEAD,
        "checks": {
            "sha256sums-binding": "per-line digest comparison plus directory coverage",
            "provenance-heads": "reviewed tree equals merge tree (0f2dd25e3820f774e6f5529d11356d8b229c8711); post-merge CI success",
            "canonical-json": "sorted keys, 1-space indent, trailing newline; byte-identity required",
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
    targets = [matrix_path, os.path.join(raw_dir, "matrix-gen.py")] + [
        os.path.join(raw_dir, f) for f in raw_files]
    with open(os.path.join(ARTDIR, "SHA256SUMS"), "w", encoding="utf-8") as f:
        f.write("\n".join(f"{sha256_file(p)}  {os.path.relpath(p, ROOT)}" for p in sorted(targets)) + "\n")
    print(matrix_path)
    return 0


if __name__ == "__main__":
    sys.exit(main())

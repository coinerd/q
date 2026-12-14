# Local reproducible qualification (v1.03.02 W1)

`scripts/ci/qualify-local.sh` is a thin local wrapper around the *existing*
canonical qualification tooling. It does not replace CI/PR verification and it
never publishes anything: it is a rehearsal/gate harness for a reviewed commit.

Two subcommands:

- `preflight` — fast, read-only, no sudo and no mount namespace. Prints a
  deterministic, alphabetically sorted `key=value` identity/verdict record.
- `qualify` — full isolated rehearsal: preflight, then a private mount
  namespace, an unprivileged 9.3 environment, the four **unsharded** gate
  suites, strict readiness and `release_preflight`.

## Prerequisites

- A chosen `racket` 9.3 `[cs]` x64 full distribution whose `bin/racket` and
  `bin/raco` are executable (`--racket-root`).
- A host 8.10 Racket executable for identity recording (`--host-racket`).
- A **fresh detached git worktree at the exact reviewed commit**, with a clean
  tree (`--commit`, `--worktree`).
- For `qualify` only: non-interactive `sudo -n`, `unshare`, `setpriv`, `tar`,
  `sha256sum`, and a pre-staged reviewed locked user package store
  (`Q_QUALIFY_LOCKED_STORE`, default
  `$HOME/.cache/q-racket-addon/<version>`). No network install is attempted.
- The canonical scripts in the worktree (`./qt`,
  `ci/verify-racket-package-lock.rkt`, `scripts/lint-release-readiness.rkt`)
  and the `release_preflight` tool via `scripts/zcode/qtool` (looked up in the
  repo, its parent workspace, or `PATH`).

## Usage

```bash
# Fast, non-mutating identity/checkout record (exit 0 = pass):
bash scripts/ci/qualify-local.sh preflight \
  --commit <full-sha> --worktree <fresh-detached-worktree> \
  --racket-root /tmp/rkt93 --host-racket /usr/bin/racket

# Explicit 8.10 preflight lane (diagnostic capability only, not a release lane):
bash scripts/ci/qualify-local.sh preflight --racket-version 8.10 \
  --commit <sha> --worktree <dir> --racket-root <8.10-root> --host-racket <8.10>

# Full isolated rehearsal (requires sudo -n / unshare / setpriv):
bash scripts/ci/qualify-local.sh qualify \
  --commit <full-sha> --worktree <fresh-detached-worktree> \
  --racket-root /tmp/rkt93 --host-racket /usr/bin/racket
```

| Flag | Meaning |
|---|---|
| `--commit SHA` | Exact reviewed commit; HEAD must equal it. Required. |
| `--worktree DIR` | Fresh detached, clean checkout. Required. |
| `--racket-root DIR` | Chosen Racket installation (`DIR/bin/{racket,raco}`). |
| `--host-racket PATH` | Host 8.10 Racket executable (identity only). |
| `--racket-version 9.3\|8.10` | Requested lane; `qualify` requires 9.3. |
| `--allow-shard` | **Negative-control only.** Always refused; never allows sharded evidence. |

There is no shard flag in the gate path: every shard marker is refused before
any mutation, and no `--shard-index`/`--shard-total` is ever passed to `./qt`.

### Output and exit codes

The record is sorted with `LC_ALL=C sort`, so it is byte-identical across runs
on the same inputs. Representative lines:

```text
chosen_racket_version=9.3
commit_match=true
host_racket_version=8.10
shard_parameterization=none
status=pass
worktree_clean=true
worktree_detached=true
```

On any mismatch the record gains `error=<actionable message>` lines,
`status=fail`, and the script exits nonzero (usage errors exit 2). Diagnostics
name the flag or file to fix, e.g. `chosen racket reports '8.10' via
'racket -v', expected 9.3; point --racket-root at the reviewed installation`.

## What `qualify` does (in order)

1. Re-runs preflight; refuses `--racket-version 8.10` for the release path.
2. Checks `sudo -n`, `unshare` and `setpriv` **before any mutation**. If any is
   missing/unusable it fails loudly and never falls back to host 8.10.
3. `sudo -n unshare --mount --propagation private`, then bind-mounts the chosen
   9.3 `racket`/`raco` over `/usr/bin/{racket,raco}`. The host runtime is
   untouched outside the namespace.
4. Re-verifies identity inside the namespace for both normal and sanitized
   (`env -i PATH=/usr/bin:/bin`) PATH; records both versions.
5. Creates an isolated `HOME` and `PLTADDONDIR`; copies the reviewed locked
   store with `compiled/` and `*.zo` excluded; unsets `PLTCOMPILEDROOTS` and
   never sets a foreign root.
6. Runs everything unprivileged via `setpriv`; links/installs q with
   `--no-setup --no-docs` (or the canonical `--link` update when q is present).
7. Verifies the runtime-scoped lock, runs
   `raco setup --no-docs --jobs 4 --pkgs q fmt`, verifies the lock again and
   checks the expected 9.3 digest (`Q_QUALIFY_EXPECTED_LOCK_DIGEST` override).
8. Purges stale `*.zo`/`compiled/` in the scratch worktree only (outside the
   frozen `tests/metadata-discovery/fixture/`), then verifies zero remain.
9. Runs four **unsharded** canonical suites via `./qt` with
   `--record-gate-evidence`: `fast`, `arch`, `workflows`, `tui`. Copies the raw
   records unchanged and records their SHA-256 hashes.
10. Runs strict `scripts/lint-release-readiness.rkt --strict --context
    tag-publish` and the canonical `release_preflight` tool.

No tag, release, network or workflow mutation is performed. Existing package
installations, worktrees and user files are never deleted; only the scratch
worktree's compiled bytecode is purged.

## A1–A7 mapping

| Criterion | Where satisfied |
|---|---|
| **A1 version** | Preflight chosen/host version + digests; namespace normal and sanitized `racket -v` must both report 9.3; host 8.10 recorded. |
| **A2 lock** | `ci/verify-racket-package-lock.rkt --racket-version 9.3` before and after `raco setup`; exact digest asserted; no fallback. |
| **A3 bytecode** | Locked store copied with `--exclude=compiled --exclude='*.zo'`; `PLTCOMPILEDROOTS` unset; BUG-0065 purge + zero-`.zo` verification in the worktree. |
| **A4 checkout** | Worktree is a detached, clean git checkout with `HEAD == --commit`; all user steps run via `setpriv`. |
| **A5 evidence** | Four unsharded `./qt` lanes with `--record-gate-evidence`, raw copies + hashes; strict readiness and `release_preflight`. |
| **A6 negative control** | `--allow-shard`, wrong commit, dirty/attached tree, missing/incompatible Racket, 8.10 release lane and unavailable namespace all fail closed (covered by tests). |
| **A7 no side effects** | No tag/release/network writes, no host runtime change, no install/worktree/user-file deletion; recorded as `tag_release_network_mutation=none`. |

## Tests and gates

```bash
raco test tests/test-qualify-local.rkt   # 11 offline subprocess cases
bash -n scripts/ci/qualify-local.sh      # bash syntax (also asserted by the test)
git diff --check
```

The tests use fake `racket`/`raco` scripts and a temp git repo/worktree to
prove A1/A2/A3/A6 controls and the loud, mutation-free namespace failure. They
do **not** run real gate suites: the full qualify path is exercised only on a
host that actually has non-interactive sudo plus mount-namespace support.

### Known limitations

- A full green rehearsal (real suites, ~2 h freshness window) is not part of
  this wave; it must be run manually at the reviewed commit.
- The locked dependency store must already be staged locally; `qualify` never
  fetches packages.
- `release_preflight` requires the qtool extension in the repo or parent
  workspace; the wrapper fails loudly rather than reimplementing that gate.

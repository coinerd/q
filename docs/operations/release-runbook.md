# Release Runbook

Operational runbook for cutting a release of `q`. Sections follow the order a
release actually proceeds in: local pre-flight, then the tag-driven CI pipeline.

## 1. Pre-flight (one command, seconds — run BEFORE pushing a tag)

From the repository root:

```
racket scripts/release-preflight.rkt v<X>.<Y>.<Z> --readiness
```

The same invariants the Release workflow checks first in CI. Fails fast on the
**first** violated invariant and prints a remediation command:

1. **Tag exists and is annotated** — `git cat-file -t <tag>` must print `tag`.
   A lightweight tag prints `commit` and is rejected. Remediation:
   `git tag -fa <tag> -m "<tag>" && git push origin <tag> --force`
2. **Tag ↔ version consistency** — the version encoded in the tag must equal the
   canonical `q-version` (`util/version.rkt`) and the package version (`info.rkt`).
   After bumping `util/version.rkt`, run `racket scripts/sync-version.rkt --write`.
3. **Manifest dry-run** — `racket scripts/gen-release-manifest.rkt --dry-run <tag>`
   must validate inputs and render the manifest that would be generated (no
   tarball required, nothing published).
4. **Release readiness** (`--readiness`, BUG-0008) — every fix *required* for this
   release version is verifiably contained in the tagged commit (see §4).

Without `--readiness` only the structural invariants (1–3) run.

Exit codes: `0` ready · `1` invariant violated (fix as printed) · `2` usage error.

## 2. CI wiring (fail-fast job ordering)

`.github/workflows/release.yml` (trigger: `push: tags: v*`) runs the same command
as its **first** job:

```yaml
preflight:
  ...
  - run: racket scripts/release-preflight.rkt ${{ github.ref_name }} --readiness
```

Every expensive job declares `needs: preflight` (starting with the full test
suite), so a structurally invalid tag fails the run in seconds instead of after
an hour-long pipeline.

Note: the `preflight` job checks out with `fetch-tags: true` (the tag *object*
must be present locally for `git cat-file -t` to distinguish annotated from
lightweight tags) and `fetch-depth: 0` (readiness ancestry checks need the
history that contains the required fixes' landing commits). It also gets
`GITHUB_TOKEN` with `issues: read` for the milestone part of the readiness
derivation.

## 3. Manifest generator dry-run (secondary tool)

```
racket scripts/gen-release-manifest.rkt --dry-run v<X>.<Y>.<Z>
```

Validates inputs (annotated tag object, full 40-char SHAs, tag version ==
canonical q-version) and prints the manifest that *would* be generated, with
placeholder asset size/checksum until the real tarball exists. Nothing is
published. When HEAD is not the tagged commit, the dry-run notes it and
describes the tagged commit.

## 4. Release-readiness gate (BUG-0008)

The readiness stage answers one question before anything expensive runs: **does
the tagged commit verifiably contain every fix this release is required to
ship?** Without it, a tag cut on a commit that predates a required fix is
guaranteed to run RED, and remediation means force-moving the tag.

### How the required-fix list is derived (single source of truth, no per-release hand list)

1. **Bug registry** (`.planning/bugs/INDEX.md`): every row whose **Fixed in**
   column targets this release version becomes a required fix for it.
2. **Cross-checked against the tracker**: BUG-NNNN issues on the
   `v<version>` GitHub milestone (via the same helpers as
   `q/scripts/milestone-gate.rkt`) are merged into the same list.

The override `Q_BUG_REGISTRY=<path-to-INDEX.md>` points the derivation at an
alternative registry (used by tests/dry-runs).

### How containment is proven

Each fix's **landing commit SHA** is resolved (in order) from:

1. a `Landing commit:` line in the fix's `.planning/bugs/BUG-NNNN-*.md` report, or
2. the squashed merge commit of the fix's PR cross-referenced on its tracker issue.

Then, for every required fix:

```
git merge-base --is-ancestor <landing-sha> <tagged-sha>
```

must succeed. Missing SHA, unknown SHA, or non-ancestor → the stage **fails**,
naming exactly which BUG-ID/issue is missing, the SHA that would satisfy it,
and the remediation (merge the fix PR and/or record the landing SHA, then
re-point the tag at a commit that contains it). A required fix whose landing
SHA cannot be resolved from *either* source also hard-fails — readiness must be
provable, not assumed.

### The "record landing SHA on merge" convention

When a fix PR merges, record the squashed landing commit SHA on a
`Landing commit:` line in the fix's bug report
(`.planning/bugs/BUG-NNNN-*.md`, companion section). This is what the gate
consumes first; see `.planning/bugs/README.md` for the registry-side rules.
In CI the registry lives outside the repo, so the milestone fallback resolves
landing SHAs there — locally the registry is authoritative.

## One-operation derived-artifact regeneration (v1.02.03 W3)

After bumping the version (`racket scripts/bump-version.rkt <new>`) and running
the wave flows, ONE operation regenerates every version-derived artifact and
verifies the result:

```
racket scripts/sync-version.rkt --regenerate-derived   # or: racket scripts/release-prep.rkt --regenerate-derived
racket scripts/sync-version.rkt --verify-derived       # read-only re-check, CI/exit-code friendly
```

Regenerated (derived, structural/version content only): version surfaces
(info.rkt, README badge/install snippet), docs/*.md version references, README
metrics and merge-conflict markers, the current version's tier-ownership matrix
+ SHA256SUMS (via `scripts/run-tests/inventory.rkt --tier-matrix`), the
quick-admission record (`refresh-record!`) and its CL5-B1 hash pins, and the
canonical SHA256SUMS for `artifacts/wave-delivery-integrity/v<version>-w{0,5,6}`.

Guarantees: idempotent (running it twice leaves a byte-identical tree),
deterministic (sorted keys/paths, no timestamps), offline, and evidence-safe —
wave provenance, the release entry's prose/activation language and every raw
evidence file must already exist in the tree; missing sources fail the run with
the exact path list and nothing is synthesized. The W5 provenance matrix keeps
its own committed generator (byte-identity pinned by
tests/test-artifact-provenance.rkt); release preparation binds and verifies it.

CI and the release gates still own the final verification: `lint-all`, the
tier-ownership drift check, the artifact-provenance lint and
`release_preflight` run independently and nothing here bypasses them. The
historical v1.02.02 repair cycle (four version-derived-artifact repair commits)
is the failure mode this operation exists to prevent.

## Development derived-surface preparation (v1.03.02 W2)

The same single entry point serves development waves, before any version bump
or release action:

```
racket scripts/preflight-derived.rkt --check                 # read-only; default
racket scripts/preflight-derived.rkt --check --base <sha>     # only surfaces affected by tracked changes
racket scripts/preflight-derived.rkt --regenerate             # canonical generators only
```

`--check` runs six read-only canonical verifiers: README metrics, release
derived artifacts, metadata classification, the subsystem manifest, the
current tier-ownership matrix, and the parameter-inventory architecture test
(via `raco test`, so a test failure is an exit-code failure). It never writes:
hosted CI uses only this mode. `--base SHA` narrows the check to the surfaces
whose tracked inputs changed; an unrecognised change set falls back to the
full report, so a selection failure can never look like a zero-check pass.

`--regenerate` runs only the canonical generators (the same five operations as
sync-version's derived regeneration, plus `--out` for the subsystem manifest
and `generate` for the tracked current tier matrix). It is idempotent and
deterministic; it does not author evidence, apply source edits, or touch the
network. The new `--check` path of `scripts/subsystem-manifest.rkt` compares
rendered output byte-for-byte with the committed manifest and names the exact
regeneration command on drift. This closes the recurring drift cycle where a
README or manifest change forced a full re-gate and an exact-head re-review.

## Process conventions (v1.03.02 W3)

**Watch verdicts are advisory until reconciled.** A background watch that
reaches its timeout is neither a pass nor a fail. Read `gh_watch_status` for
the recorded progress, then query the live workflow run / check runs at
terminal state with `gh_checks`; record the live conclusion and each job state.
A rerun of the watcher is not a second verification. This is a recording
convention only; no GitHub helper behaviour changes here.

**Front-load local gates before exact-head review.** Run `racket
scripts/lint-all.rkt` and the applicable `./qt` impact lanes locally before
requesting review. A quota-limited, unavailable or timed-out review is **not**
an approval; use an independent exact-head reviewer and protected CI. Nothing
is cached or skipped: this only moves discoverable failures earlier.

**Non-publication lanes are labelled, not deleted.** See
`docs/operations/workflow-index.md` for the `historical:` and `measurement:`
labels. A result from those lanes never substitutes for the four mandatory
unsharded gate suites or protected CI.

**Quick-maintenance ("il") release contract — proposal only.** A future
reviewed maintenance profile could bind a single-change release to one named
qualified baseline version and that baseline's genuine register digests. It
would be accepted only when (1) the named baseline registers exist and
hash-match, (2) a mechanical check confirms the change set introduces no new
or altered wave artifacts, and (3) the profile carries recorded owner approval
in its own reviewed PR. Any change touching wave content keeps the full
W0/W5/W6 path byte-for-byte. This profile changes a release invariant: it is
**not implemented, activated or assumed** by this wave, and no saved-minutes
claim is made because local CI wall time is not measurable under #9998.

## 5. Close-out (one command, full audit trail)

After the readiness gate passes and the tag exists, the entire close-out runs as:

```
racket scripts/release-closeout.rkt v1.00.01
```

Dry mode (prints every stage and its sources, makes **no** writes):

```
racket scripts/release-closeout.rkt v1.00.01 --dry-run
```

(The flags are order-independent; both `v1.03.09 --dry-run` and
`--dry-run v1.03.09` behave identically.)

### Stages and what each verifies

| # | Stage | Verifies |
|---|-------|----------|
| 1 | NOTES | release-note input assembled from the closed issues in the version's milestone (`gh-issue list state=closed milestone_number=…`) **plus** fixed registry rows for that version; feeds `gen-release-notes.rkt` / `lint-release-notes.rkt` |
| 2 | READINESS | one final `release-preflight.rkt <tag> --readiness` run — the W2 gate, re-proven at close-out time |
| 3 | TAG | annotated tag created and pushed (idempotent: existing tag is verified, not duplicated) |
| 4 | WORKFLOW | `.github/workflows/release.yml` run for the tag goes green end-to-end (preflight → full suite → build → publish) |
| 5 | ARCHIVE | shipped planning/registry artifacts archived via `scripts/archive-planning.rkt` |
| 6 | REGISTRY | `scripts/check-registry.rkt` re-run so INDEX counts stay truthful post-archive (exit 0 required) |
| 7 | MILESTONE | the version's milestone is closed (`gh-milestone action=close`) |

The run ends with a `close-out report` listing `ok`/`FAIL` per stage and
`ALL STAGES GREEN` only when every stage succeeded. Any failure names the stage
and the remediation; the command is safe to re-run — every stage is idempotent
or lookup-first, so an interrupted close-out resumes without double side
effects.

If the `gh` CLI is unavailable, issue/milestone sources are reported as
skipped with a warning instead of failing the run; tag push and workflow
stages require `git`/`gh` respectively and fail loudly when missing.

<!-- reconciled-for: milestone #904 / audit IDs #10126-#10129 -->
# Architecture gate scope, policy and metric predicates (#10109, #10126-#10129)

This document records the *live* architecture checks after the milestone #904
reconciliation. The earlier characterization is retained in the per-item
disposition notes; each item now states what was corrected and which gate
enforces it. Reproduce the claims with

```
raco test tests/test-arch-extraction.rkt tests/test-arch-boundaries.rkt
raco test tests/test-arch-fitness.rkt tests/test-arch-gate-characterization.rkt
raco test tests/test-arch-reconciliation-r2.rkt
Q_DIR=. racket scripts/arch-report.rkt --json
```

The fixtures in `tests/test-arch-reconciliation-r2.rkt` drive the real
`scripts/arch-report.rkt` gate against a temporary `Q_DIR`; they do not rely
on a helper-only assertion.

## Owner-approved rule for ambiguous policy

The historical rule documented disagreements without changing topology. That
rule is superseded only for the narrow Agent→LLM contract decision approved
for milestone #904 / issue #10128: stable public contract modules may be
imported by `agent/`, plus one named pure helper from `llm/stream.rkt` through
`only-in`. Concrete provider implementations remain forbidden and no stable
interface was relocated for a metric. The approval and exact allowlists are
in `docs/architecture/dependency-policy.rktd` under `agent-llm-contracts`.
All other ambiguities remain bounded as described below; no blanket waiver
was added.

## Gate inventory

| Check | Source | Selection | Predicate kind |
|-------|--------|-----------|----------------|
| CI `arch` check | `scripts/arch-report.rkt` | Recursive under `Q_DIR` | Shared read-based parser; coarse internal layer table |
| Shared extraction | `scripts/arch-extract.rkt` via `tests/helpers/arch-utils.rkt` | All supported require forms, `begin`/`module`/`module+` | Reader-based; fail-closed |
| Boundary suite | `tests/test-arch-boundaries.rkt` | Recursive browser/runtime/TUI; flat aggregate metrics | Shared parser; textual relative-path prefixes |
| Fitness suite | `tests/test-arch-fitness.rkt` | Recursive cycle graph; recursive TUI/extensions/LLM boundary scans | Shared parser, semantic dependency graph, line/regex counts |
| Baseline graph | `scripts/architecture-baseline-helpers.rkt` | Tracked sources | Deduplicated static require graph |

`Q_DIR` overrides `scripts/arch-report.rkt`'s root; policy lookup is anchored
to the script so the gate works from any cwd. The coarse `arch-report` layer
table is **not** authoritative: its `..` target resolution remains bounded to
historical cwd-relative behavior and it is not used to decide Agent→LLM
policy. Authoritative boundary and Agent→LLM enforcement is in the test gates
listed above.

## Per-item disposition

### 1. ARC-F01-R1/R2 (#10126): nested nodes and semantic extraction

The cycle gate now enumerates nodes with `rkt-files-in-recursive` and extracts
dependencies with `scripts/arch-extract.rkt`. Two real-gate fixtures prove a
nested two-file cycle is rejected while an acyclic control passes, and that
filename-looking comments/quoted data do not create edges while a genuine
`require` does. Reader errors propagate (fail-closed); no current production
cycle claim is made.

### 2. ARC-F02/F03-R1 (#10127): reader and scan convergence

`tests/helpers/arch-utils.rkt`, `scripts/arch-report.rkt`, and the cycle gate
share `scripts/arch-extract.rkt`. Supported cases now include
`only-in`/`except-in`/`rename-in`/`prefix-in`, `require/typed`,
`require/typed/contract`, phase wrappers, and requires in `begin`/`module`/
`module+` bodies. TUI, extension and LLM boundary scans are recursive. The
temporary fixture gate proves all three require forms are seen and that a
nested agent node is scanned. Unsupported dynamic/expansion-generated requires
remain explicitly out of scope: extraction is static and read-based, and a
source file that cannot be read fails the gate instead of being treated as
dependency-free.

### 3. Inbound module count versus textual require count (#10129)

`dependency-fan-in` in an architecture-baseline snapshot counts distinct
inbound *modules* after dependency deduplication. `count-requires` counts
textual `(require ...)` occurrences in one file. The fixture keeps two scores
for the same three require lines: baseline fan-in `2` for `b.rkt` versus three
textual occurrences. No metric definition was conflated.

### 4. Top-ten hotspot threshold (#10129)

`dependency-policy.rktd` declares `block-threshold . 20000`. The fitness gate
now tests **every scanned file** against the threshold and requires a
risk-note for each score above it; top-ten ranking is diagnostic only. Existing
over-threshold files outside the old window received explicit risk notes. No
source module was refactored to reduce a metric.

### 5. Agent to LLM contract imports (#10128)

Live Agent imports were inventoried with the shared parser. `model.rkt`,
`provider.rkt`, `provider-errors.rkt` and `token-budget.rkt` are allowed as
stable contracts. `llm/stream.rkt` is admitted only through
`(only-in ... accumulate-tool-call-deltas)`; a whole-module import or any
concrete provider import is a violation. `scripts/arch-report.rkt` reports
`agent-llm-violations` and fails `--ci` on them. Temporary fixture cases cover
allowed, narrow, broad and concrete imports, and the real tree has zero
violations. No interface was moved merely to satisfy a metric.

### 6. Obsolete root, interpreter and layout prose

Earlier prose corrections remain source-anchored; no historical stale module
name was reintroduced. No topology change is claimed here.

### 7. ARC-F01 nested breadth

The graph extractor now uses recursive enumeration; the quoted-path capture
defect is not reopened. The gate does not assert that the production graph is
cycle-free, only that the corrected pipeline detects the deterministic
fixture cycles.

## Limits

This is a reconciliation of named predicates at the milestone #904 baseline. It does
not establish that the coarse `arch-report` layer table agrees with
`dependency-policy.rktd`, that any layer is cycle-free, or that dynamic
requires generated through expansion are statically visible. Those questions
remain outside the approved scope.

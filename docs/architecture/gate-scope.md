<!-- verified-against: 02005e0b3 -->
# Architecture gate scope, policy and metric predicates (#10109)

This document characterizes what the *live* architecture checks do at the
current base commit (verified-against marker above). It is not a new policy, a compliance verdict, or an
authorization to change topology. Reproduce the claims with

```
raco test tests/test-arch-gate-characterization.rkt
raco test tests/test-arch-extraction.rkt tests/test-arch-boundaries.rkt tests/test-arch-fitness.rkt
```

The fixtures in `tests/test-arch-gate-characterization.rkt` pin the observed
behavior; no result here depends on an invented red gate.

## Owner-approved rule for ambiguous policy

When a policy declaration and a live predicate disagree, this issue records
the disagreement and keeps the current topology. It does not add exceptions,
widen scans, tighten scans, or mandate a dependency change on partial
evidence. Reconciling a declaration with enforcement is a separate,
explicitly authorized change. This rule also applies to the quoted-path
defect repaired under ARC-F01: that fix is not reopened here. No cycle verdict
is asserted by this document or its fixtures.

## Gate inventory

| Check | Source | Selection | Predicate kind |
|-------|--------|-----------|----------------|
| CI `arch` check | `scripts/arch-report.rkt` | Recursive under `Q_DIR` | Private reader; coarse internal layer table |
| Shared extraction | `tests/helpers/arch-utils.rkt` | Explicit file paths | Reader-based require specs; fail-closed |
| Boundary suite | `tests/test-arch-boundaries.rkt` | Recursive browser/runtime; flat TUI | Textual relative-path prefixes |
| Fitness suite | `tests/test-arch-fitness.rkt` | Flat TUI/extensions/LLM/budgets | Textual, line/regex counts, top-ten, flat graph |
| Baseline graph | `scripts/architecture-baseline-helpers.rkt` | Tracked sources | Deduplicated static require graph |

`Q_DIR` overrides `scripts/arch-report.rkt`'s root; otherwise it derives the
root from the current directory. The shared test helper instead anchors its
root to its own file location, so the two checks do not have the same
cwd/collection behavior.

## Per-item disposition

### 1. ARC-F02/F03 residual: nested nodes, collections, private parser

- The CI `arch` check's file walk is recursive: a nested fixture such as
  `llm/sub/nested.rkt` is counted and appears in `unannotated-details`.
- Its boundary predicate only considers require strings beginning with `..`.
  `simplify-path` resolves those relative paths against the current directory
  into absolute paths, so `layer-of` does not match a layer prefix and the
  observed `boundary-violations` remains `0` even for a direct
  `../tools/x.rkt` require. This is characterized, not repaired.
- Its private `require-spec->paths` handles plain strings and treats collection
  identifiers as non-paths. It does not recurse through `only-in`/`except-in`/
  `rename-in` module paths, reads `prefix-in`'s prefix rather than its module
  path, does not recognize `require/typed` specs, and uses
  `with-safe-fallback` so reader errors yield no edges. These are latent
  omissions while the boundary predicate is inert; the ARC-F02 correction is
  scoped to `tests/helpers/arch-utils.rkt`, which does handle those forms and
  raises on unreadable source.
- ARC-F03's browser gate uses the recursive helper and three literal relative
  depth patterns (`../`, `../../`, `../../../`). It is textual, not a resolved
  module graph; it is not widened here.

Disposition: documented and fixture-pinned. No gate code was changed.

### 2. Flat TUI, Extension and LLM scans

`rkt-files-in` reads one directory level. The boundary and fitness suites use
it for `tui/`, `extensions/` and `llm/`; the same repository has nested `.rkt`
nodes under those directories, which the recursive helper finds. By contrast,
browser, runtime and agent-iteration checks use `rkt-files-in-recursive`.

Disposition: documented and fixture-pinned. No scan was silently widened.

### 3. Inbound module count versus textual require count

`dependency-fan-in` in an architecture-baseline snapshot counts distinct
inbound *modules* after dependency deduplication. The fitness suite's
`count-requires` counts textual `(require` occurrences in one file. A fixture
with two requires of `b.rkt` in `a.rkt` and one in `c.rkt` yields baseline
fan-in `2` for `b.rkt` and three textual require lines. These numbers answer
different questions and must not be compared as the same metric.

Disposition: documented and fixture-pinned. No metric definition changed.

### 4. Top-ten hotspot threshold

`dependency-policy.rktd` declares `block-threshold . 20000`. The blocking
fitness case sorts files by a LOC x structural-token heuristic, takes only the
first ten, and rejects unnoted entries in that window. The threshold appears
in its failure message but is not part of the selection predicate: files above
20000 without a risk note exist outside the top ten while the gate passes.

Disposition: documented and fixture-pinned. The threshold and top-ten window
were not changed.

### 5. Agent to LLM contract imports

Live agent modules import `../llm/model.rkt`, `../llm/provider.rkt`,
`../llm/provider-errors.rkt`, `../llm/stream.rkt` and
`../llm/token-budget.rkt`. Meanwhile `dependency-policy.rktd` declares
`agent.forbidden-from = (llm)`, `agent.max-exceptions = 2`, and an empty
`agent` entry under `known-exceptions`. No live gate enforces that declaration
for the agent layer. The layer diagram places LLM providers below agent core,
so the text admits more than one reading.

Disposition: under the owner-approved rule above, characterize both facts and
change neither imports nor policy. A durable reconciliation needs an explicit
owner decision; this issue does not claim compliance or add an exception.

### 6. Obsolete root, interpreter and layout prose

`docs/architecture/overview.md` said `agent/loop.rkt` was a composition root
that should not be imported by production modules; its source says the
opposite and names `runtime/turn-orchestrator.rkt` as an importer. It named
`agent/iteration/step-interpreter.rkt`, which does not exist; the live
`interpret-step` definition is in `runtime/iteration/step-executor.rkt`. Its
module-count heading and per-directory counts were frozen historical values,
and its runtime row named a top-level `session-lifecycle.rkt` that does not
exist. Those statements were corrected to source-anchored descriptions and a
coarse layout table without substituting invented counts.

Disposition: prose-only correction; no topology or gate change.

### 7. ARC-F01 nested breadth

The ARC-F01 fixture repair changed the graph extractor to select capture
groups with `#:match-select cadr` and to strip comment lines. It did not change
`build-require-graph`, which still enumerates nodes through the flat
`rkt-files-in` helper. Nested nodes under runtime, agent and tools are
therefore outside that graph's node set. This is a breadth limitation, not a
reopened quoted-path defect, and this issue makes no claim about the presence
or absence of cycles.

Disposition: documented and fixture-pinned; no graph or cycle change.

## Limits

This is a characterization of named predicates at one base commit. It does not
establish that the coarse `arch` layer table agrees with
`dependency-policy.rktd`, that any layer is cycle-free, or that an untested
require form is handled by every reader. Those questions remain outside the
approved scope of #10109.

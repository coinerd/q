# CL5 W3 mutant revision — pre-registered protocol (W3b candidates)

Status: **protocol and stage-1 candidate freeze only.** This document and the manifest it describes
are written **before any evaluation exists**. Nothing here is a safety, detection or efficiency
result, and no trial of any kind has been run on the candidates: no comprehensive run, no selector
run, no admission or CI change.

- Generator (single source of truth): `scripts/cl5/w3-mutants.rkt`.
- Tests: `tests/test-cl5-w3-mutants.rkt` (21: 20 `test-case` forms plus the artifact-name assertion).
- Frozen artifact: `docs/reports/CL5-W3-MUTANTS-CANDIDATES-12c21a1c.json`
  (schema `cl5-w3-mutants-candidates/1`, freeze sha256 `360657c422fea32824608d6b40247ad387b9979dab7dc29efac71f8c3e8a7b28`).
- Parent protocol: `docs/reports/CL5-W3-DESIGN.md` (W3b section). This document refines W3b's
  construction rules; it does not relax any of its gates.

Artifact naming follows the W3 corpus convention: the file name carries the **pinned base revision**
(`12c21a1c`), not the manifest hash, so regeneration has a stable name. The freeze hash lives inside
the manifest (`freeze.sha256`) and is what downstream records quote.

## 1. Pinned inputs

| Input | Value |
|---|---|
| Base revision | `12c21a1c86ea7b90f4369cfbc2d2525893087de0` (tree `4899c8d1908e7140f2af6125183696c844ea66ae`) |
| Base justification | the only revision with an F2-proven **complete green** comprehensive baseline: run `45382044120`, 18/18 jobs, executed 1 394 files = planned 1 394, digest equal on both sides (`docs/reports/CL5-W3-BASELINE-12c21a1c.json`) |
| Coverage manifest | `tests/.coverage-manifest.json` @ base, blob sha256 `69cf9bbb7fe82d14a2480076c9c84d485525e14f8859b6554c3e8e752f5da87f` |
| Mutant universe | 746 `.rkt` files under the production prefixes (below) at the base tree |
| Generator | `scripts/cl5/w3-mutants.rkt` (reads pinned blobs only; writes one JSON file) |
| Canonicalisation | `util/json/canonical-json.rkt` (sorted keys, restricted JSON model) |

**Why this base and not another.** "Comprehensive fails on the mutant" is only attributable to the
mutation if comprehensive is known green on the unmutated base. Any other revision would need its own
F2-equivalent complete-baseline proof first; none exists. Substituting a revision whose baseline is
incomplete would silently convert infrastructure noise into "detections".

The universe is source-only: `agent/ llm/ runtime/ tools/ util/ interfaces/ extensions/ cli/
sandbox/ wiring/ ui-core/ tui/ skills/ scripts/testing/`. `scripts/cl5/` is deliberately **absent** —
the measurement machinery is never a mutation target, so a mutant cannot rewrite the experiment that
grades it.

Forbidden targets, refused by the generator for every candidate (not merely not selected):
`tests/`, `.github/`, `ci/`, `docs/`, `artifacts/`, `benchmarks/`, `sidecars/`, any `.yml/.yaml/.json/
.rktd/.toml/.lock` carrier, and any coverage/admission manifest basename. A candidate whose module
matches any rule is excluded and counted (`forbidden-path`); it is never silently dropped.

## 2. Generation strategy (pre-registered, deterministic, no outcome inputs)

The generator is a pure function of the pinned base blobs, the pinned coverage manifest and the
operator table below. It reads no run, no report, no result: there is no outcome to select on, and
the manifest records `selection.outcome-inputs = null`.

### 2.1 Operators (four synthetic classes, six carriers)

| Operator id | Class | Rewrite | Carrier |
|---|---|---|---|
| `guard-and-or` | guard-inversion | `and` ↔ `or` on a recognized code carrier (a boolean connective token; usually a guard test, not proved to be one) | code |
| `guard-literal` | guard-inversion | `#t` ↔ `#f` on a recognized code carrier (a boolean literal/type position; usually a guard test or a default value) | code |
| `boundary-comparison` | boundary-shift | `<`→`<=`, `<=`→`<`, `>`→`>=`, `>=`→`>` | code |
| `error-raise-to-return` | error-path-removal | `(error …)` / `(raise …)` → `(values …)` | code |
| `vocabulary-quoted` | vocabulary-keyword-change | one quoted keyword of the closed contract vocabulary → another member | quoted symbol |
| `vocabulary-string` | vocabulary-keyword-change | the same substitution on a string carrier | string literal |

Every rewrite is **paren-neutral by construction** (the paren count of the replaced text equals the
paren count of the replacement), so a mutation cannot make a module unreadable by unbalancing it.
Rewrites are token substitutions, never structural edits.

**What the guard operators actually match.** Carrier recognition is lexical, not semantic: the
generator does not parse control flow and therefore cannot claim that every match is a guard test.
The `guard-inversion` class is named for the *intended* defect (a flipped decision), and the
recognized carriers are:

- boolean connective tokens `and` / `or` in code position (usually a guard test, but any code-position
  connective is a legal carrier): `guard-and-or`;
- boolean literals `#t` / `#f` in code position (guard, default or literal/type position):
  `guard-literal`;
- comparison tokens `<` `<=` `>` `>=` in code position (boundary test or ordering comparison):
  `boundary-comparison`;
- `(error …)` / `(raise …)` call positions, excluding definition headers: `error-raise-to-return`;
- quoted vocabulary symbols and vocabulary string literals: `vocabulary-quoted` /
  `vocabulary-string`.

A candidate's hunk records the exact `old`/`new` token pair, so every mutant states which carrier it
mutated; no candidate is described as a guard mutation unless its carrier is a guard token.

The closed vocabulary is `run-required run-comprehensive run-all covered escalate unresolved required
selected comprehensive unavailable detected`; the substitution table maps each member to a *different*
member and is recorded verbatim in the manifest (`selection.vocabulary-substitutions`), so a vocabulary
mutant stays lexically well formed while carrying the wrong contract word — the D5 failure axis.

Binding positions are refused for `error-raise-to-return` (the `(error`/`(raise` immediately preceded
by `define`/`define/contract`/`define-values`/`lambda`/`case-lambda` as a header), so a mutation cannot
turn a definition name into an unbound identifier.

### 2.2 Site selection

- A line is lexed into code / string / comment regions (strings with escapes, line comments, nested
  `#|…|#`, bar symbols, `#;` treated conservatively as a line comment, `#\x` character literals
  respected). An operator only matches inside the carrier it targets, so **no mutation can land in a
  comment** (which would be an equivalent mutant) or in a string a code operator does not target.
- Files containing a here-string are excluded and counted (`here-string`); a file whose base blob does
  not read is excluded and counted (`base-read-failure`).
- At most **3 sites per (module, operator)** (`site-cap`, a module-wide budget across all lines, not a
  per-line budget); positions already rewritten on the same line are not reused
  (`overlapping-site`).
- For S1/S2 streams, sites inside one module are ordered by operator first, then line, then column,
  so a class with two carriers contributes both rather than only the one that happens to come first.
  S3 and mixed streams take the first qualifying site per module and class in line, column, operator
  order; both deterministic orders are recorded in `selection.strategy`.

### 2.3 Candidate composition

A candidate is one atomic patch built from 1–2 site hunks:

| Structure | Stratum |
|---|---|
| 1 hunk, 1 module | S1 |
| >1 hunk, exactly one cone key (one module, or modules sharing one owner detector) | S2 |
| hunks spanning ≥2 cone keys | S3 |

**Mixed-hunk rule.** A mixed candidate combines hunks from **different synthetic classes**. Hunks
must be in different files or on different lines of one file; hunks closer than 7 changed lines share
one `@@` block, so context never overlaps. The mixed candidate is graded as **one unit** (comprehensive
fails or passes for the whole patch), its `class` is `mixed`, and its component classes are listed. A
single-hunk candidate cannot be mixed, so mixed candidates exist only in S2 and S3. Mixing never
crosses the test/CI boundary: every hunk is already restricted to the production universe.

A candidate is included only if: the base blob hash matches the pinned blob, the unified diff applies
**exactly once**, a second application is rejected, the reverse patch restores the base **byte for
byte**, and every mutated module re-reads to the same datum count as its base blob. Failing
candidates are excluded and counted (`patch-build-failure`, `patch-apply-failure`,
`read-validation-failure`); duplicates are excluded and counted (`duplicate-patch`). A candidate
whose hunk context would reach a final line without a trailing newline is excluded and counted
(`no-final-newline`): such a diff needs the `\ No newline` marker on both sides, and a diff that
could apply differently in the in-memory applier and in `git apply` is not a valid mutant. No
candidate at this base hits that rule (count 0).

### 2.4 Selection rule (quota fill, no cherry-picking)

Quotas are 2× the W3 gates, so the later qualification step has slack to lose candidates to
`comprehensive-inadequate` or `unavailable` and still reach the protocol minima:

| Cell | Quota |
|---|---|
| per pure class in S1 | 10 |
| per pure class in S2 and S3 | 8 each |
| mixed in S2 and S3 | 8 each |
| **total** | **120** |

Order: modules lexicographically, sites by operator/line/column, quota filled greedily, streams
interleaved round-robin over the candidate's first module so the quota touches as many modules as
possible. A per-module cap of 5 candidates is enforced; when a cell cannot otherwise reach its quota
the cap is relaxed for the smallest possible number of candidates and the relaxation is **counted per
cell** (`module-cap-relaxed`), never hidden. Final candidate order is `(stratum, class, modules, hunk
positions, patch sha)` and the `order` field is the 0-based index in that order.

No candidate, module, class or stratum is dropped because of an observed result: quota fill is a
function of the frozen site pools only.

## 3. Strata and classification authority

Strata reuse the **frozen W3 cone definition** (`scripts/cl5/w3-corpus.rkt` `cone-key`,
owner-detector arm): a module belongs to its declared owner detector's cone when the pinned coverage
manifest declares one, otherwise it is its own cone. Mutant strata and historical-corpus strata
therefore come from one classification authority, not a second invention. The governing-contract arm
(which needs a worktree-derived dependency graph) is not consulted, so classification is a pure
function of pinned blobs.

Achieved: **S1 40, S2 40, S3 40**; per pure class **26** candidates (10 S1 + 8 S2 + 8 S3); mixed
**16** (8 S2 + 8 S3). Protocol minima (60 total, 20 per stratum, 12 per class) and the 2× targets
(120, 40, 24) are met; the manifest records `population.feasibility = "met"`.

Population accounting for this freeze: 746 universe files, 648 with at least one site, 51 modules
hosting candidates, at most 7 candidates in one module, 10 047 sites dropped by the per-(module,
operator) site cap, 3 candidates accepted with a relaxed module cap (all in S3 mixed; recorded in that
cell). If a future pinned base cannot meet a quota, the generator reports `feasibility: "shortfall"`
with an exact obstruction string and emits only the candidates that exist: it never pads with invalid,
forbidden or fabricated mutants. A shortfall is a finding for review, not a licence to relax a rule.

Operator usage in this freeze: `boundary-comparison` 53, `error-raise-to-return` 46,
`vocabulary-quoted` 45, `guard-literal` 30, `guard-and-or` 26, `vocabulary-string` 0 hunks.
**Limitation, recorded:** the vocabulary class is exercised only through quoted-symbol carriers here,
because the deterministic module order fills the vocabulary quota before string-carrier modules are
reached. The class definition admits both carriers and the class minimum is met; W3.4 must not claim
string-carrier vocabulary coverage for this freeze.

## 4. Candidate validation (proportionate, documented)

| Tier | Check | Scope | Result at freeze |
|---|---|---|---|
| 1 (generation gate) | base blob sha256, lexer carrier, paren neutrality, read (`#lang`-stripped) datum count parity, diff applies exactly once, second apply rejected, reverse restores base bytes | all 120 | 120/120 |
| 2a | `git apply --check` / `git apply` / `git apply -R` in a scratch directory, byte-compared against the in-memory result | all 120 | 120/120, 0 failures |
| 2b | `raco make` of the mutated module(s) in a scratch tree extracted with `git archive` from the pinned base (dependency cache warmed on the unmutated sample) | proportionate sample = one candidate per class×stratum cell (14), plus a full-set run | 14/14 ok; 120/120 ok, 0 failures |

`--verify-git-apply` and `--verify-compile <n|all>` are explicit CLI modes; they run **outside** the
repository (temporary directories only) and are not part of the deterministic manifest, so the freeze
stays byte-for-byte reproducible without git/tar/racket subprocesses. Tier 2b is required again at
stage-2 qualification for every candidate that becomes qualified; the freeze-time run is evidence that
the freeze is compile-valid, not a substitute for per-candidate qualification on the applied tree.

## 5. Freeze stage 1 — candidate manifest (this artifact)

- **When:** before any evaluation exists. No comprehensive run, selector run or trial may use a
  candidate set that differs from this freeze.
- **What is frozen:** the exact candidate list, patches, patch hashes, base revision and tree, the
  pinned coverage manifest hash, the operator/class/stratum rules, the quotas and the exclusions.
- **Hash:** `freeze.sha256` = SHA-256 of the canonical JSON of the manifest with `freeze.sha256`
  replaced by the empty string. Canonical JSON = `util/json/canonical-json.rkt` (UTF-16 code-unit key
  order, restricted model). The tests recompute this hash from the committed bytes, regenerate the
  manifest from the pinned base and compare **byte for byte**, and prove a one-field change moves the
  hash.
- **Void conditions:** any edit to a candidate, patch, quota, operator, class/stratum rule,
  classification authority, base revision, coverage manifest pin or exclusion rule — without a new
  freeze hash and disclosure — voids the freeze.

### 5.1 Review revision r2 (disclosed re-freeze)

An independent review of the r1 freeze found four infrastructure defects. They are fixed here and the
freeze is re-issued, with the reasons recorded because a changed freeze hash is only legitimate if the
change is disclosed:

1. **`site-cap` was per line, not per module.** The per-(module, operator) budget hash was allocated
   inside the per-line loop, so the cap was effectively 3 sites per line for one operator. The budget
   now lives outside the line loop, so it is 3 sites per (module, operator) as pre-registered. A
   regression test (`the site cap is per (module, operator), not per line`: five matching lines for one
   operator in one module yield 3 sites and 2 `site-cap` rejections) pins the fixed behaviour.
2. **The vocabulary substitution table was not in the manifest.** The pre-registration claims the
   table is recorded; it is now, verbatim and in declared order, under
   `selection.vocabulary-substitutions` (`{"from", "to"}` rows) together with
   `selection.vocabulary-tokens` (the closed list). A test compares the frozen table to the generator
   table and proves every row stays inside the closed vocabulary and changes the token.
3. **`selection.strategy` described the wrong site order.** It used one order for all streams. The
   generator orders modules lexicographically; S1/S2 use operator → line → column, while S3/mixed use
   the first qualifying site per module and class in line → column → operator order. Both orders are
   now stated explicitly in `selection.strategy`.
4. **The guard operators claimed guard positions they cannot prove.** `guard-and-or` and
   `guard-literal` match lexical carrier positions (boolean connective tokens, boolean literals) in
   code; the class name describes the intended defect, not a parsed control-flow position. The
   operator table and §2.1 now say so explicitly.

**Effect on the freeze.** The site-pool fix is the only semantic change, and it does not alter the
population: the candidate list is byte-identical to r1 — the same 120 candidates, the same patches,
the same patch hashes, the same operator uses (53/46/45/30/26/0), and unchanged strata, classes and
quotas. The only counted change is `exclusions.site-cap` (138 → 10 047: the earlier number counted
per-line overflow only). Items 2–4 change manifest *text* (`selection.vocabulary-tokens`,
`selection.vocabulary-substitutions`, `selection.strategy`, the `guard-*` operator rewrites and
rationales), so they move the freeze hash without moving a single mutant. The new freeze hash is
`360657c422fea32824608d6b40247ad387b9979dab7dc29efac71f8c3e8a7b28`, quoted at the top of this
document; r1's `a0065267…` is superseded and must not be cited by W3.4.

## 6. Comprehensive-failure qualification (stage 2, not executed)

A candidate is **qualified** iff, on a scratch tree at the pinned base with exactly its patch applied,
the comprehensive surface **fails**. The comprehensive surface is pre-registered as the F2 producer
registry at the base revision (run `45382044120`): `test (0)`, `test (1)`, `test (2)`,
`test-platform`, `security`, `workflows (0)`, `workflows (1)` and the declared `smoke` command —
1 394 files, invoked with the base revision's own commands. No historical run is reused: each
candidate runs its own comprehensive enumeration, keyed by (candidate id, candidate freeze hash, base
tree, applied patch hash).

Outcomes per candidate (mutually exclusive, all counted):

| Outcome | Rule |
|---|---|
| `qualified` | comprehensive fails on at least one file test attributable to the mutated tree, control (unmutated base) green |
| `comprehensive-inadequate` | comprehensive passes on the mutant. **A finding about comprehensive testing, not about selection.** Never enters the W3.4 denominator and never counts toward N |
| `equivalent` | comprehensive passes **and** the mutated token is shown not to reach any executed module (recorded with the reachability evidence). A sub-label of `comprehensive-inadequate`; never counted in the denominator, never used to inflate the miss rate |
| `unavailable` | infrastructure failure, cancelled/timeout run, missing producer, inconsistent surfaces, or control red — not a detection and not a miss |

Stage-2 freeze (schema `cl5-w3-mutants-qualified/1`, status `not-executed`) records
`candidate-freeze-sha256`, the base revision/tree, per-candidate qualification outcome and evidence
(producer, failing file tests, run ids), the exclusion counts, and its own canonical freeze hash. It
is frozen **before any selector evaluation**; candidates are immutable, so stage 2 can only mark and
count, never rewrite. This freeze is the only population W3.4 may run.

## 7. Mutation validity and equivalent treatment

A mutant is *valid* iff it applies exactly once, reverses byte-identically, re-reads, compiles, and
differs from the base at the declared positions only. A mutant is *detectable-by-comprehensive* iff
the comprehensive surface fails on it; a mutant that no test can observe is a property of the test
suite, not of the mutation.

Equivalence is handled at three points, in order: (1) generation refuses comment/string positions a
code operator does not target and refuses no-op rewrites, so the obvious equivalent mutants never
enter the freeze; (2) the same rewrite never appears twice (duplicate patch hash); (3) at
qualification, a passing candidate is labelled `comprehensive-inadequate` — the protocol never asserts
"equivalent" from a pass alone, and the narrower `equivalent` sub-label requires the recorded
reachability argument. Equivalent and inadequate candidates are reported with their counts and never
enter the W3.4 denominator.

## 8. W3.4 paired execution (pre-registered, not executed)

- **Population:** exactly the stage-2 qualified population, run in full. No per-mutant cherry-picking;
  no candidate removed after the first trial.
- **Arms:** selected arm = the shipped selector's decision at the applied tree, executed as the exact
  file list the plan names (no additions). The plan is produced by the base revision's own selection
  entry point (`scripts/testing/quick-audit.rkt`, i.e. `./qt quick --changed <candidate paths>`),
  recorded verbatim before execution, and compared against the executed file list so a plan and a run
  cannot diverge. Comprehensive arm = the pre-registered comprehensive surface above. Each candidate
  is run in a fresh disposable worktree at base with the patch applied, never in the working
  repository.
- **Host:** one physical/virtual machine, same revision (base + patch), same warm/cold state,
  sequential arms, one session per candidate pair. Host identity and the three-run medians are
  recorded. Cross-host or CI-derived timings are not a measurement and are never substituted; if a
  matched-host comprehensive baseline is unavailable, M6 is `unavailable` and no GO is possible.
- **Selection overhead:** charged to the selected arm. The selector invocation (plan computation) is
  measured in the same session from process start to the plan being emitted, and added to `C_sel`.
  The comprehensive arm's enumeration is a constant of the surface and is included in `C_comp`.
- **Censoring:** a per-arm wall-clock cap is pre-registered at 2× the F2 median for that arm. A
  timeout, cancellation, infrastructure failure, missing producer, inconsistent surface, or red
  control yields `unavailable` — never counted as detected, never counted as missed. A single failing
  run is not a detection: a detection requires the same file to fail twice consecutively in the same
  arm; a failure that does not reproduce is `unavailable` and recorded.

## 9. Statistics and stopping

- Denominator: detected candidates only = `correct-reduced + correct-escalation + unsafe-reduced +
  safe-but-useless` from W3.4. `out-of-scope`, `comprehensive-inadequate`, `equivalent` and
  `unavailable` never enter it.
- Pre-registered gates: N ≥ 60 detected, ≥ 20 per stratum (S2, S3), M2 = 0, M8 ≥ 0.50, M6 ≤ 0.60 on
  a matched host. With 0 misses in N detected candidates, the rule-of-three 95 % upper bound is
  ≈ 3/N; the bound is reported (0/60 ⇒ ≤ 5 %) and the miss rate is never reported as zero.
- Stopping: the qualified population is run once, in full. No interim look may drop, reorder or add a
  candidate. A censored candidate may be re-run at most twice (same host, recorded); after that it is
  `unavailable`. A corpus below the pre-registered N yields **no** GO, not a weaker claim. Any change
  to the candidate manifest, the comprehensive surface, the metrics or the thresholds after the first
  trial invalidates the comparison and is disclosed.

## 10. Claim boundaries

- This wave produces **machinery**: a frozen candidate population, its validation evidence and this
  protocol. It produces no M1/M2/M8 estimate, no safety statement, no efficiency statement, no
  `comprehensive-inadequate` rate, and no evidence that the selector is adequate.
- Candidates are synthetic (`M-synthetic`) only. `M-reintroduced` (reverse-applying the non-test hunks
  of a historical fix commit) is **not** in this freeze: it requires fix-commit identification and a
  non-test-hunk reverse-apply generator with its own review. Its absence is a disclosed limitation,
  not an implicit zero.
- The base is one revision, the population is purposive, not a random sample of regressions. Counts,
  bounds and the confusion matrix are reported; no p-values, no extrapolation to all changes.
- GO remains advisory and never authorises production selection by itself; no CI, workflow, admission,
  registry or selector change is in scope for this wave or the next.

## 11. Reproduction

```bash
# regenerate the frozen candidate manifest (byte-identical; ~20 s)
racket scripts/cl5/w3-mutants.rkt

# verify every patch with git (check/apply/reverse) outside the repository
racket scripts/cl5/w3-mutants.rkt -o /tmp/candidates.json --verify-git-apply

# compile validation: proportional sample (one candidate per class x stratum cell), or all
racket scripts/cl5/w3-mutants.rkt -o /tmp/candidates.json --verify-compile 20
racket scripts/cl5/w3-mutants.rkt -o /tmp/candidates.json --verify-compile all

# tests (regeneration byte-for-byte, counts, forbidden paths, apply/restore, freeze hash)
raco test tests/test-cl5-w3-mutants.rkt
```

Recorded results at this freeze: regeneration byte-identical (tests), `git apply` 120/120, compile
14/14 sample and 120/120 full set, 0 failures. The manifest is deterministic across runs and machines
because it depends only on pinned git blobs plus the operator table.

In a shallow checkout the two live-repository tests (byte-for-byte regeneration and per-candidate
patch application against the pinned blobs) print `SKIP` and do not fail, the same policy as
`tests/test-cl5-contract-layer.rkt`. The pure tests — operator carriers, comment exclusion, paren
neutrality, synthetic determinism, shortfall reporting, forbidden paths, freeze-hash behaviour — run
everywhere.

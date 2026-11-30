# CL5 relevance-metric amendment (#9982, #9976)

Status: **pre-execution amendment only.** It was registered before any CL5 agent trial; `n = 0`
at registration. No prompt, owner path, oracle, verification policy or pre-existing metric changed.

Authority amended: `CL0-AGENT-TASK-BENCHMARK-003e425d.md`, amendment log row dated 2026-11-30.
Implementation: `scripts/cl5/session-metrics.rkt`, `scripts/cl5/task-spec.rkt`,
`scripts/cl5/relevance-paths.rkt`, `scripts/cl5/trial-runner.rkt`.

## 1. Frozen relevance definition

For each task, the relevant path set is the sorted union of:

1. the task's `owner-location-paths`;
2. the task's `ownership-set`;
3. every repo-relative path explicitly named by the frozen `answer-spec`;
4. every `.rkt` source file at baseline revision
   `003e425d2f1206436eb9c0b84353604ce85bb082` containing a quoted `.rkt` path string equal to a
   seed path (seed = owner-location paths ∪ explicit answer-spec paths), with quoted relative
   paths resolved against the containing source file; and
5. `docs/provider-retry.md` for T4, because the frozen oracle cites that document explicitly.

The same frozen set is used for both arms. It is computed from source and documentation at a pinned
revision and never from observed tool use, model output, selector decisions or trial results.
Rejected alternatives: author/LLM judgment (not mechanical), file-extension heuristics (not
task-relevant), and counting every read as relevant (would credit irrelevant exploration).

Freeze artifact: `docs/reports/CL5-RELEVANCE-PATHS.json`.
SHA-256: `17f455c8ea3091db752ba5cc13a83d25bfb112724b9c1281ec4be57be8cc9522`.
Set sizes: T1 148, T3 139, T4 42, T2 4, T5 24.

## 2. Recorded fields

- `files-read-before-owner-location`: distinct targets of `read` tool calls strictly before the
  first tool call whose JSON-serialized arguments name an owner path.
- `relevant-files-read-before-owner-location`: subset of those paths in the frozen relevant set.
- `unrelated-files-read-before-owner-location`: complement of that subset.

If owner location never occurs, all three fields are `#f`, never zero. A read in the same call that
locates the owner is excluded. Absolute paths are normalized under the supplied worktree root;
other paths remain distinct strings. Bash-mediated opens remain investigation calls, not file
reads; this is disclosed as a confounder and is not guessed at by a shell parser.

## 3. Trial endpoint decision

The pre-registered rule B endpoint is the per-task median of
`relevant-files-read-before-owner-location`. `files-read-before-owner-location` and
`unrelated-files-read-before-owner-location` are reported alongside it as diagnostic fields;
they are not substitute endpoints. Context-token primary endpoint is the context size at the
point (first in-scope edit for implementation tasks, final answer for navigation tasks); the
cumulative billed token sum is auxiliary. `written-subsystems` remains restricted to in-scope
writes and unrelated writes are reported separately.

## 4. Verification

`tests/test-cl5-session-metrics.rkt` pins the strict-before boundary and the unobserved state.
`tests/test-cl5-task-spec.rkt` pins that each spec's attached set equals the frozen JSON and that
sets are duplicate-free. Focused result: 42 tests passed across the session-metrics, task-spec, config-amendment and
trial-runner suites before trial execution.

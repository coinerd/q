# q Benchmark Harness

Lightweight benchmark harness for measuring q's coding-agent task performance.

## What It Measures

The benchmark harness evaluates q's agent loop across five core coding-agent capabilities:

| Task | Capability | Description |
|------|-----------|-------------|
| `explain-code` | Comprehension | Explain a module in natural language |
| `write-test` | Test generation | Generate a rackunit test for an existing function |
| `edit-function` | Code editing | Add a new function to an existing module |
| `search-codebase` | Navigation | Find files importing from a given module |
| `session-resume` | Continuity | Resume a session and summarize prior context |

For each task, the harness captures:
- **Status**: `completed` or `error`
- **Elapsed time**: wall-clock milliseconds
- **Turns**: number of agent turn iterations
- **Tool calls**: tool invocations during execution
- **Validation**: whether the output passes task-specific checks

## Running Benchmarks

### Mock mode (default)

No API keys required. Uses deterministic mock responses that exercise the full SDK pipeline (runtime → session → agent loop → event tracking):

```bash
racket q/benchmarks/run.rkt
```

### Verbose mode

Shows per-task progress:

```bash
racket q/benchmarks/run.rkt --verbose
```

### Real provider mode

Routes prompts through a live LLM provider (requires provider configuration):

```bash
racket q/benchmarks/run.rkt --real
```

## Example Output

```
q benchmark harness
Mode: mock (deterministic, no API calls)

=== Benchmark Results ===
Task                   Status    Time       Turns  Valid
---------------------------------------------------------
explain-code           completed 42ms       1      pass
write-test             completed 38ms       1      pass
edit-function          completed 35ms       1      pass
search-codebase        completed 36ms       1      pass
session-resume         completed 31ms       1      pass

Total: 5 tasks, 5 passed, 0 failed, 0 errors
Total time: 182ms
```

## Architecture

```
q/benchmarks/
├── run.rkt      — Entry point, CLI, report formatting
├── tasks.rkt    — Task definitions and validation predicates
├── metrics.rkt  — Metrics and result data structures
└── README.md    — This file
```

The harness uses q's public SDK API (`interfaces/sdk.rkt`) rather than internal modules, ensuring benchmarks reflect the real integration surface.

### Mock Provider Strategy

Each task gets a tailored mock response that produces plausible output for its category. This means:
- The full SDK pipeline runs (session creation, prompt dispatch, event tracking)
- Validation predicates check against realistic response shapes
- Results are deterministic and reproducible
- No network calls or API costs

### Reading subscription campaign evidence

For the controlled subscription driver, `campaign.json` is the authoritative sealed ledger. A `quota-only?` state disables pricing even on later reads. Count the physical `attempts` once. Each settled row includes a `settlement-checkpoint` with the arm's request count, measured input/output and model milliseconds through that row. `status: failed` is not measured usage: keep the reservation encumbered. Do not sum these cumulative snapshots or count copies in failure reports as more sends. A checkpoint is neither an oracle result nor permission to resume.

A local size rejection identifies the `governing-bound`: `cumulative` if the body and reserved output would exceed the campaign allowance, even on a tie, otherwise `per-run`. A positive token balance does not prove that the request fits. The driver stops on cumulative exhaustion, mixed failures, provider refusals and unknown response categories. Only an isolated per-run rejection or a single eligible transient failure can pass the remaining safety checks.

A failure report separates the original `failure.detail.failure-site` from the policy classification and the arm phase. A known site identifies an operation, not necessarily a specific cause; `unknown` is preferable to guessing from an error message. The two failure outputs are best effort. A missing output never turns an interrupted arm into a completed one.

The driver measures the enriched immutable arm record in canonical UTF-8, including its own `evidence-bytes` field (maximum 131,072), and checks the sealed journal after writing it. A directory sync or reload error can occur **after** rename. Inspect the ledger rather than assuming rollback. `secondary-site` identifies a later fault without replacing a typed primary. Neither permits continuation.

E3 pair reports take `records` and chronological `surface-log` entries from the sealed arms of that pair. Use `treatment-arm` for ON/OFF, not the execution order B/T. Incomplete pairs are excluded from matched comparisons even if a sibling has a durable record. `recovery-status` distinguishes success, failure, unavailable and not-applicable. R13 recovery requires every trusted subgoal, including preservation. Missing or contradictory observations and historical booleans are not measured failures. Independent oracle passes are not trusted gate calls.

`arm-timing` covers arm entry through return or interruption, not pair reporting. Exclusive `phase-ms` include mission setup through runtime open, permissions, tool execution, assembly evidence, adapter request preparation up to the send permit, admission, provider work, settlement, verification and persistence. The newest active phase owns overlaps; `unattributed` covers gaps. Sum these buckets only within a valid window (`clock-valid?` true); an invalid clock freezes a partial prefix. These are elapsed times, not additive to physical model durations or substitutes for budget clocks. Never infer historical phases from inter-request gaps.

Run `raco test tests/test-v10317-*.rkt` from the checkout root for the offline pricing traps, fault injections, recovery checks, 16-arm rehearsal and ten-request replay. The replay uses synthetic content, actual loopback serialization and a virtual clock. It does not reconstruct the historical tool sequence or establish a treatment effect.

## Adding New Benchmark Tasks

1. Add a `benchmark-task` entry in `tasks.rkt`:

```racket
(benchmark-task
 'your-task-name
 "Short description of what it tests"
 "The prompt to send to the agent"
 your-validation-predicate)
```

2. Add a matching mock response in `run.rkt`'s `make-benchmark-mock-provider` (under the `case` form).

3. Write a validation predicate — a function `(string? -> boolean?)` that checks whether the output looks correct. Use helpers like `contains-any` or write custom logic.

4. Run: `racket q/benchmarks/run.rkt --verbose` to verify.

## Methodology and Limitations

### What this measures
- **End-to-end SDK latency**: session creation + prompt dispatch + event overhead
- **Event pipeline correctness**: turn/tool-call/token tracking via event bus
- **Validation coverage**: output quality checks per task category

### What this does NOT measure (v1)
- **Real LLM quality**: mock responses are canned, not generated
- **Tool execution**: mock mode doesn't run actual file edits or searches
- **Concurrency**: tasks run sequentially
- **Memory usage**: not tracked in v1
- **Streaming latency**: mock provider delivers instantly

### Future improvements
- `--real` mode integration with provider factory (requires config)
- Token-accurate mock responses for cost estimation
- Statistical analysis (mean, p95, stddev over N runs)
- JSON output format for CI integration

<!-- verified-against: 1.02.05 -->
# Trust Model

## Trust Levels

| Level      | Description | Tools Available                     |
|------------|-------------|-------------------------------------|
| Full       | Default mode | All tools                          |
| Restricted | Safe mode (`--safe`, `Q_SAFE_MODE=1`, or config `safe-mode: true`) | All registered tools except `bash`, `edit`, `write`, `delete-lines`, `firecrawl`, `browser_*`, and extension tools |

## Activation

Safe mode activates when **ANY** of:

1. `--safe` CLI flag
2. `Q_SAFE_MODE=1` environment variable
3. `safe-mode: true` in config.json

## What's Blocked

- `bash` — shell command execution
- `edit` — file editing
- `write` — file creation/overwrite
- `firecrawl` — network access
- `extension:*` — all extension-provided tools

Additionally, file read operations are restricted to the project directory only.

## Use Cases

- Auditing unfamiliar codebases
- CI/CD pipelines
- Code review assistance
- Exploring packages before trusting them

## Implementation

Safe-mode state and predicates live in `q/util/safe-mode/safe-mode-state.rkt`
and are re-exported through `q/runtime/safe-mode.rkt`. They provide **query
functions only** and do not enforce restrictions themselves — callers (tool
dispatch, extension loader) check `allowed-tool?` and `allowed-path?` before
executing operations.

### Key Functions

- `safe-mode?` → check if safe mode is active
- `allowed-tool?` → check if a specific tool is permitted
- `allowed-path?` → check if a file path is accessible
- `trust-level` → current trust level symbol (`'full` or `'restricted`)
- `safe-mode-config` → hash summarizing current state

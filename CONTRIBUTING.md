# Contributing to q

Thank you for your interest in contributing to q!

## Getting Started

### Prerequisites
- Racket 9.3 CS (target); Racket 8.10 remains an explicit compatibility lane
- Basic familiarity with Racket and functional programming

### Setup
```bash
git clone https://github.com/coinerd/q.git
cd q
raco pkg install --auto
```

If you switch between Racket versions in the same checkout, remove stale
`compiled/` directories before testing (Racket bytecode is version-specific):

```bash
find . -type d -name compiled -prune -exec rm -rf {} +
```

### Running Tests
```bash
racket scripts/run-tests.rkt              # full suite, parallel
racket scripts/run-tests.rkt --suite fast # skip slow tests
racket scripts/run-tests.rkt --suite smoke # quick smoke (~40s)
```

## Reporting Bugs

Open a [GitHub Issue](https://github.com/coinerd/q/issues) and include:

- q version (`racket main.rkt --version`)
- Racket version (`racket --version`)
- Steps to reproduce
- Expected vs actual behavior
- Any relevant log output or error traces

## Development Workflow

### Pre-commit Hook (Recommended)

Install the pre-commit hook to automatically run lints and affected tests before each commit:

```bash
racket scripts/pre-commit.rkt --install
```

This will run format lint and relevant tests on your staged `.rkt` files. Use `--all` to run the full suite manually:

```bash
racket scripts/pre-commit.rkt --all
```

### CI Lint Checks

CI runs 6 lint checks that must all pass:
1. `lint-tests.rkt` — test portability (no hardcoded paths, sorted hash-keys)
2. `lint-version.rkt` — version references consistent across all .md files
3. `lint-format.rkt` — max 150 chars per line, no tabs, no trailing whitespace
4. `metrics.rkt --lint` — README metrics match actual codebase
5. `check-protocols.rkt` — protocol return types used consistently
6. `check-imports.rkt` — no duplicate identifier imports

### Development Steps

1. Fork the repository
2. Create a feature branch (see [Branch Naming](#branch-naming))
3. Make changes with tests
4. Verify with targeted checks (routine budget 30–120 s): focused tests for the touched
   seams (`racket tests/test-foo.rkt` or `./qt quick tests/test-foo.rkt`), impact selection
   (`./qt quick --changed HEAD` or `BASE..HEAD`), the genuine boundary contract for any
   affected effect, and the targeted lint scripts (below)
5. Publish the pull request — the required CI checks run the comprehensive verification
   (13 protected contexts); use `./qt default` only if you want the optional complete offline
   rehearsal, and never present targeted local results as complete PR verification

## Code Style

See [docs/style-guide.md](docs/style-guide.md) for detailed conventions.

Key points:
- `#lang racket/base` for library modules, `#lang racket` for entry points
- Hyphenated names, `?` for predicates, `!` for mutators
- 2-space indentation, soft limit 100 chars, hard limit 150 chars per line
- `contract-out` at module boundaries only
- Format with `raco fmt` before committing

## Testing Expectations

- Every source module should have a corresponding test file
- Use `rackunit` with `test-case` blocks
- Tests go in `q/tests/`
- Naming: `test-<module-name>.rkt`
- New features MUST include tests
- Bug fixes SHOULD include a regression test

## Pull Request Process

1. Ensure tests pass (`racket scripts/run-tests.rkt`)
2. Update documentation if needed
3. Add CHANGELOG.md entry under `[Unreleased]`
4. Keep PRs focused — one concern per PR
5. Be responsive to review feedback

## Branch Naming

Use descriptive branch names with a type prefix:

| Pattern | Example | Use for |
|---------|---------|---------|
| `feat/<description>` | `feat/extension-widgets` | New features |
| `fix/<description>` | `fix/context-compaction-race` | Bug fixes |
| `docs/<description>` | `docs/api-stability-guide` | Documentation |
| `refactor/<description>` | `refactor/extract-session-lifecycle` | Code restructuring |
| `test/<description>` | `test/sandbox-coverage` | Test improvements |
| `chore/<description>` | `chore/update-deps` | Maintenance |

## License

By contributing, you agree that your contributions will be licensed under the same license as the project.

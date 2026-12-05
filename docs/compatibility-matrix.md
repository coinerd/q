# Compatibility Matrix

<!-- verified-against: 0.70.1 -->
This document tracks compatibility between q versions, Racket versions, and
extension API versions.

## Racket Version Compatibility

| q Version | Min Racket | Tested Racket | Notes |
|-----------|-----------|---------------|-------|
| 1.02.x | 8.10 | 8.10, 9.3 CS | Racket 9.3 CS target; native `http-conn` networking; 8.10 compatibility lane retained |
| 0.20.x | 8.10 | 8.10 | pi→q parity: file refs, cost tracking, tree browser, print mode, hot-reload, permission gates |
| 0.19.x | 8.10 | 8.10 | Edit hardening, budget counter, `/plan` exploration cap, context usage visibility, benchmark suite |
| 0.18.x | 8.10 | 8.10 | Exploration steering config, dogfooding infrastructure |
| 0.17.x | 8.10 | 8.10 | Extensions: spawn-subagents, GSD planning, GitHub integration, skill-route, racket-tooling, remote-collab |
| 0.16.x | 8.10 | 8.10 | Architecture hardening, shell injection fixes, Azure streaming, safe-mode, credential redaction, CI pipeline |
| 0.15.x | 8.10 | 8.10 | Context manager, trace logger, exploration steering escalation |
| 0.14.x | 8.10 | 8.10 | Request-cycle trace logger, steering fixes, max_tokens resolution, model timeouts |
| 0.13.x | 8.10 | 8.10 | Session tree, context reducer, O(n²) performance fix |
| 0.12.x | 8.10 | 8.10 | OAuth framework, credential store |
| 0.11.x | 8.10 | 8.10 | Tool scheduler, extension hooks v2 |
| 0.10.x | 8.10 | 8.10 | Requires `racket/base`, `rackunit` |
| 0.9.x | 8.10 | 8.10 | Same as above |
| 0.8.x | 8.9 | 8.9, 8.10 | Backward compatible with 8.9 |

## Extension API Version Compatibility

| q Version | Extension API | Breaking? | Migration |
|-----------|--------------|-----------|----------|
| 0.24.9+ | `0.7` | No | Additive — permission gates, hot-reload hooks |
| 0.24.9+ | `0.6` | No | Additive — extension subdirectories, execute-command hook, catalog API |
| 0.24.9+ | `0.24.9` | No | Additive — `dangerous?` tool field, one-shot safe-mode |
| 0.24.9+ | `0.5` | No | Additive — safe-mode hooks, quarantine |
| 0.24.9+ | `0.4` | No | Additive — session-tree hooks |
| 0.24.9+ | `0.3` | No | Additive — new hook types |
| 0.24.9+ | `0.2` | No | Additive — extension context fields |
| 0.24.9+ | `0.1` | Yes | Changed `extension` struct to 4-arg |
## Provider Compatibility

| Provider | Min q Version | Status |
|----------|--------------|--------|
| OpenAI-compatible | 0.24.9 | Stable |
| Anthropic (Claude) | 0.24.9 | Stable |
| Gemini | 0.24.9 | Stable |
| Local (llama.cpp server) | 0.24.9 | Stable |
## Credential Backend Platform Support

| Backend | Linux | macOS | Windows | Status |
|---------|-------|-------|---------|--------|
| Environment variables | ✓ | ✓ | ✓ | Stable |
| File (JSON, 0600) | ✓ | ✓ | ✓ | Stable |
| Memory (testing) | ✓ | ✓ | ✓ | Stable |
| Linux `secret-tool` | ✓ | ✗ | ✗ | Stable |
| macOS `security` | ✗ | ✓ | ✗ | Stable |
| Windows `cmdkey` | ✗ | ✗ | ✓ | Stable (v0.70.2+) |

All backends are fully mockable via `current-external-command-runner`.

## TUI Dependencies

All TUI functionality is implemented natively in Racket — no external packages required.

| Component | Module | Description |
|-----------|--------|-------------|
| Terminal I/O | `tui/terminal-native.rkt` | ANSI sequences, raw mode, mouse |
| Cell Buffer | `tui/cell-buffer.rkt` | 2D cell grid with style attributes |
| Cell Diff | `tui/cell-diff.rkt`, `tui/cell-diff-render.rkt` | Incremental rendering |
| Virtual DOM | `tui/vdom*.rkt` | vnode trees, layout, component system |

## Updating This Matrix

This matrix should be updated:
1. When a new q version is released
2. When minimum Racket version changes
3. When extension API version bumps
4. When new providers are added

The lint-docs script (`racket scripts/lint-docs.rkt`) checks that this file
has a valid `verified-against` marker matching the current version.

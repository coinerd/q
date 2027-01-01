#!/usr/bin/env bash
# scripts/ci/qualify-local.sh — v1.03.02 W1 reproducible local qualification.
#
# Two subcommands:
#   preflight  fast, read-only, no sudo and no mount namespace. Verifies the
#              chosen Racket identity, records the host identity, verifies the
#              exact detached clean worktree, refuses shard parameterization,
#              and prints a deterministic sorted key=value record.
#   qualify    calls preflight, then (only when sudo/unshare/setpriv exist and
#              work non-interactively) builds an isolated 9.3 environment in a
#              private mount namespace and runs the canonical unsharded gates.
#              It FAILS LOUDLY when the namespace cannot be created; it never
#              falls back to the host 8.10 and never mutates tags/releases, the
#              dependency store, the host runtime or user files.
#
# Usage:
#   bash scripts/ci/qualify-local.sh preflight --commit SHA --worktree DIR \
#       [--racket-root DIR] [--host-racket PATH] [--racket-version 9.3|8.10]
#   bash scripts/ci/qualify-local.sh qualify --commit SHA --worktree DIR \
#       [--racket-root DIR] [--host-racket PATH] [--allow-shard]
#
# --allow-shard is a NEGATIVE-CONTROL knob only: when present, preflight
# emits shard_parameterization=refused and exits nonzero. It never permits
# sharded gate evidence.
#
# External, documented knobs (full path only):
#   Q_QUALIFY_LOCKED_STORE      directory holding the reviewed locked user
#                               package store to copy (without compiled
#                               caches) into the isolated PLTADDONDIR. Both
#                               layouts are accepted: an add-on ROOT that
#                               contains the "$RACKET_VERSION/" segment, or
#                               the version directory itself. The staged
#                               result is always asserted to contain
#                               "$PLTADDONDIR/$RACKET_VERSION/pkgs" before
#                               any install; the assertion fails closed so
#                               the install can never silently degrade to
#                               the network (v1.03.03 rehearsal defect).
#   Q_QUALIFY_EXPECTED_LOCK_DIGEST  expected schema-2 9.3 lock digest.
#   Q_QUALIFY_GATE_JOBS         parallel jobs for the four gate suites (4).
#   Q_QUALIFY_VERSION           release version for release_preflight; derived
#                               from util/version.rkt when unset.
#
# v1.03.04 W1 gate-context determinism:
#   - The gate context pins LANG/LC_ALL=C.UTF-8. In the C locale Racket's
#     path->string replaces non-ASCII path bytes with '?', which fails the
#     Unicode path round-trip assertions (tests/test-find.rkt R97) even
#     though the identical code passes under every CI and caller locale
#     (diagnosed 2026-12-15, issue #10288).
#   - The gate execution user is the invoking user, resolved from
#     Q_QUALIFY_CALLER_UID/GID recorded by the outer pass before `exec
#     sudo`. SUDO_UID is unusable here: a sudo-wrapped launcher sets
#     SUDO_UID=0 and the v1.03.03 rehearsal then ran every gate as root
#     (git dubious-ownership, cross-user /tmp fail-logs). Root execution
#     is refused outright.

set -euo pipefail

SCRIPT_PATH="${BASH_SOURCE[0]}"
SCRIPT_DIR="$(cd "$(dirname "$SCRIPT_PATH")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
BASH_BIN="${BASH:-/usr/bin/bash}"

RACKET_ROOT="${Q_QUALIFY_RACKET_ROOT:-/tmp/rkt93}"
HOST_RACKET="${Q_QUALIFY_HOST_RACKET:-/usr/bin/racket}"
COMMIT=""
WORKTREE=""
RACKET_VERSION="9.3"
ALLOW_SHARD=0

RECORD=()
STATUS="pass"

usage() {
  printf '%s\n' \
    'usage: qualify-local.sh {preflight|qualify} --commit SHA --worktree DIR' \
    '  [--racket-root DIR] [--host-racket PATH] [--racket-version 9.3|8.10]' \
    '  [--allow-shard]  (negative control: always refused)' >&2
}

die() {
  printf 'qualify-local: %s\n' "$*" >&2
  exit 2
}

kv() {
  local key="$1" value="${2-}"
  value="${value//$'\n'/ }"
  value="${value//$'\r'/ }"
  RECORD+=("$key=$value")
}

fail() {
  STATUS="fail"
  kv "error" "$1"
  printf 'qualify-local: FAIL: %s\n' "$1" >&2
}

finish() {
  kv "status" "$STATUS"
  printf '%s\n' "${RECORD[@]}" | LC_ALL=C sort
  [ "$STATUS" = "pass" ]
}

parse_args() {
  while [ "$#" -gt 0 ]; do
    case "$1" in
      --racket-root) [ "$#" -ge 2 ] || die "--racket-root requires a directory"; RACKET_ROOT="$2"; shift 2 ;;
      --racket-root=*) RACKET_ROOT="${1#*=}"; shift ;;
      --host-racket) [ "$#" -ge 2 ] || die "--host-racket requires a path"; HOST_RACKET="$2"; shift 2 ;;
      --host-racket=*) HOST_RACKET="${1#*=}"; shift ;;
      --commit) [ "$#" -ge 2 ] || die "--commit requires a SHA"; COMMIT="$2"; shift 2 ;;
      --commit=*) COMMIT="${1#*=}"; shift ;;
      --worktree) [ "$#" -ge 2 ] || die "--worktree requires a directory"; WORKTREE="$2"; shift 2 ;;
      --worktree=*) WORKTREE="${1#*=}"; shift ;;
      --racket-version) [ "$#" -ge 2 ] || die "--racket-version requires 9.3 or 8.10"; RACKET_VERSION="$2"; shift 2 ;;
      --racket-version=*) RACKET_VERSION="${1#*=}"; shift ;;
      --allow-shard) ALLOW_SHARD=1; shift ;;
      -h|--help) usage; exit 0 ;;
      *) die "unknown argument: $1 (run --help)" ;;
    esac
  done
}

# Extract the Racket x.y version from `racket -v` output. The [cs] marker and
# any later numeric lines do not affect the first vN.N match.
version_from_output() {
  local text="$1" value=""
  if [[ "$text" =~ v([0-9]+\.[0-9]+) ]]; then
    value="${BASH_REMATCH[1]}"
  elif [[ "$text" =~ ([0-9]+\.[0-9]+) ]]; then
    value="${BASH_REMATCH[1]}"
  fi
  printf '%s' "$value"
}

file_digest() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | cut -d' ' -f1
  else
    shasum -a 256 "$1" | cut -d' ' -f1
  fi
}

shell_quote() {
  printf '%q' "$1"
}

# ---------------------------------------------------------------------------
# Shared, read-only preflight checks.
# ---------------------------------------------------------------------------
check_preflight() {
  kv "expected_version" "$RACKET_VERSION"
  kv "racket_root" "$RACKET_ROOT"
  kv "host_racket" "$HOST_RACKET"
  kv "commit" "$COMMIT"
  kv "worktree" "$WORKTREE"

  case "$RACKET_VERSION" in
    9.3|8.10) kv "version_lane_supported" "true" ;;
    *) fail "unsupported --racket-version '$RACKET_VERSION'; only 9.3 and 8.10 have reviewed lock entries (no fallback)" ;;
  esac

  if [ -z "$COMMIT" ]; then
    fail "--commit is required; pass the exact reviewed commit SHA"
  fi
  if [ -z "$WORKTREE" ]; then
    fail "--worktree is required; pass a fresh detached checkout of the reviewed commit"
  fi

  # (4) shard parameterization is always refused, including the negative
  # control flag and the purpose-specific environment alias.
  if [ "$ALLOW_SHARD" -eq 1 ] || [ -n "${Q_QUALIFY_ALLOW_SHARD:-}" ]; then
    kv "shard_parameterization" "refused"
    fail "shard parameterization refused: --allow-shard/Q_QUALIFY_ALLOW_SHARD is negative-control only; four UNSHARDED gate suites with --record-gate-evidence are mandatory (A5/A6)"
  else
    kv "shard_parameterization" "none"
  fi

  # (1) chosen racket/raco exist and the chosen racket reports the requested
  # version through `racket -v`.
  local chosen_racket="$RACKET_ROOT/bin/racket"
  local chosen_raco="$RACKET_ROOT/bin/raco"
  local output found_version dirty head tree
  kv "chosen_racket" "$chosen_racket"
  kv "chosen_raco" "$chosen_raco"
  if [ ! -x "$chosen_racket" ]; then
    kv "chosen_racket_present" "false"
    fail "chosen racket '$chosen_racket' is missing or not executable; install Racket $RACKET_VERSION [cs] x64 full at --racket-root"
  else
    kv "chosen_racket_present" "true"
    output="$("$chosen_racket" -v 2>&1 || true)"
    found_version="$(version_from_output "$output")"
    kv "chosen_racket_version" "$found_version"
    kv "chosen_racket_digest" "$(file_digest "$chosen_racket")"
    if [ "$found_version" != "$RACKET_VERSION" ]; then
      fail "chosen racket reports '${found_version:-unknown}' via 'racket -v', expected $RACKET_VERSION; point --racket-root at the reviewed installation"
    fi
  fi
  if [ ! -x "$chosen_raco" ]; then
    kv "chosen_raco_present" "false"
    fail "chosen raco '$chosen_raco' is missing or not executable; install Racket $RACKET_VERSION [cs] x64 full at --racket-root"
  else
    kv "chosen_raco_present" "true"
    kv "chosen_raco_digest" "$(file_digest "$chosen_raco")"
  fi

  # (2) host identity is recorded and checked against the known 8.10 host.
  # Inside the private mount namespace /usr/bin/racket is already shadowed by
  # 9.3, so the OUTER pass records the host identity and passes it through.
  kv "host_racket" "$HOST_RACKET"
  if [ "${Q_QUALIFY_IN_NAMESPACE:-0}" = "1" ]; then
    kv "host_racket_present" "recorded"
    kv "host_racket_version" "${Q_QUALIFY_HOST_VERSION:-unknown}"
    kv "host_racket_digest" "${Q_QUALIFY_HOST_DIGEST:-}"
    if [ "${Q_QUALIFY_HOST_VERSION:-}" != "8.10" ] || [ -z "${Q_QUALIFY_HOST_DIGEST:-}" ]; then
      fail "recorded host identity is missing or not 8.10; the outer qualify pass must record it before entering the namespace"
    fi
  elif [ ! -x "$HOST_RACKET" ]; then
    kv "host_racket_present" "false"
    fail "host racket '$HOST_RACKET' is missing or not executable; pass --host-racket pointing at the host 8.10 executable"
  else
    kv "host_racket_present" "true"
    output="$("$HOST_RACKET" -v 2>&1 || true)"
    found_version="$(version_from_output "$output")"
    kv "host_racket_version" "$found_version"
    kv "host_racket_digest" "$(file_digest "$HOST_RACKET")"
    if [ "$found_version" != "8.10" ]; then
      fail "host racket reports '$found_version', expected 8.10 host identity; pass --host-racket to the host 8.10 executable"
    fi
  fi

  # (3) exact, clean, detached checkout. All git commands are read-only;
  # --no-optional-locks keeps status from refreshing the index.
  kv "worktree" "$WORKTREE"
  if [ ! -d "$WORKTREE" ]; then
    kv "worktree_is_git" "false"
    fail "worktree '$WORKTREE' is not a directory; create a fresh detached worktree at $COMMIT"
  elif ! git -C "$WORKTREE" rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    kv "worktree_is_git" "false"
    fail "worktree '$WORKTREE' is not a git checkout; create one with 'git worktree add --detach DIR $COMMIT'"
  else
    kv "worktree_is_git" "true"
    head="$(git -C "$WORKTREE" rev-parse HEAD 2>/dev/null || true)"
    tree="$(git -C "$WORKTREE" rev-parse 'HEAD^{tree}' 2>/dev/null || true)"
    kv "commit_actual" "$head"
    kv "tree" "$tree"
    if [ "$head" != "$COMMIT" ]; then
      kv "commit_match" "false"
      fail "worktree HEAD '$head' != requested commit '$COMMIT'; pass the exact reviewed SHA via --commit"
    else
      kv "commit_match" "true"
    fi
    if git -C "$WORKTREE" symbolic-ref -q HEAD >/dev/null 2>&1; then
      kv "worktree_detached" "false"
      fail "worktree HEAD is attached to a branch; qualification requires a fresh detached checkout at $COMMIT"
    else
      kv "worktree_detached" "true"
    fi
    dirty="$(git --no-optional-locks -C "$WORKTREE" status --porcelain 2>/dev/null || true)"
    if [ -n "$dirty" ]; then
      kv "worktree_clean" "false"
      fail "worktree is dirty (${dirty//$'\n'/;}); commit or stash changes in '$WORKTREE' before qualification (git -C '$WORKTREE' status --porcelain)"
    else
      kv "worktree_clean" "true"
    fi
  fi
}

do_preflight() {
  kv "subcommand" "preflight"
  check_preflight
  finish
}

# Gate invocation per suite. workflows MUST use the suite spelling: the
# `workflows` lane is defined two-shard (qt-lanes in full-plan.rkt), and
# --record-gate-evidence is refused for sharded runs — a shard is partial and
# must never emit full-suite PASS evidence. `full --suite workflows` runs the
# same suite unsharded, the v1.03.01 canonical evidence spelling. The fast,
# arch and tui lanes are single-shard by definition (issue #10281).
gate_args_for_suite() {
  case "$1" in
    fast) printf '%s' "--lane fast" ;;
    arch) printf '%s' "--lane arch" ;;
    workflows) printf '%s' "full --suite workflows" ;;
    tui) printf '%s' "--lane tui" ;;
    *) return 1 ;;
  esac
}

# ---------------------------------------------------------------------------
# Full qualification (only reachable with a working non-interactive namespace).
# ---------------------------------------------------------------------------
run_release_preflight() {
  # qtool can exit zero after successfully delivering a negative verdict.
  # Preserve its transcript, but require both independent success signals.
  local output rc=0 summaries
  output="$(run_as_user "$1")" || rc=$?
  printf '%s\n' "$output"
  summaries="$(grep '^PREFLIGHT:' <<<"$output" || true)"
  if [[ $rc -eq 0 && $summaries == 'PREFLIGHT: PASS (7 pass, 0 fail, 0 skip)' ]]; then
    kv "release_preflight" "pass"
  else
    kv "release_preflight" "fail"
    fail "release_preflight requires successful exit and exactly one 7/7 PASS verdict"
  fi
}

find_qtool() {
  local candidate
  for candidate in \
    "$REPO_ROOT/scripts/zcode/qtool" \
    "$REPO_ROOT/../scripts/zcode/qtool" \
    "$REPO_ROOT/../../scripts/zcode/qtool"
  do
    if [ -x "$candidate" ]; then printf '%s' "$candidate"; return 0; fi
  done
  command -v qtool 2>/dev/null || true
}

run_as_user() {
  local command="$1"
  # GNU env requires options before assignments (post-assignment "-u" is
  # read as the program name: env: '-u': No such file or directory —
  # observed live in the v1.03.02 namespace rehearsal). -i STARTS FROM AN
  # EMPTY ENVIRONMENT: setpriv does not clear the caller's environment, so
  # without -i the inner namespace pass's Q_QUALIFY_IN_NAMESPACE /
  # Q_QUALIFY_STATE leaked into every gate process and the two namespace
  # canaries running inside a namespace lane re-entered namespace logic
  # (mount: must be superuser) — v1.03.03 W0, issue #10281.
  #
  # LANG/LC_ALL are pinned to a UTF-8 locale: in the C locale Racket's
  # path->string replaces non-ASCII path bytes with '?', so Unicode path
  # round-trip assertions fail under an otherwise correct gate context
  # (tests/test-find.rkt R97; diagnosed live 2026-12-15, issue #10288 —
  # adding LANG=C.UTF-8 alone turns the lane green at that test).
  setpriv --reuid="$QUALIFY_UID" --regid="$QUALIFY_GID" --clear-groups \
    env -i \
    HOME="$QUALIFY_ISO_HOME" PLTADDONDIR="$QUALIFY_ISO_ADDON" \
    LANG=C.UTF-8 LC_ALL=C.UTF-8 \
    PATH="$RACKET_ROOT/bin:/usr/bin:/bin" \
    "$BASH_BIN" -c "$command"
}

# The gate execution user is the invoking user, never root. The outer pass
# records id -u/id -g before `exec sudo` (sudo resets the environment, and
# SUDO_UID is 0 when the launcher itself is sudo-wrapped — the v1.03.03
# rehearsal defect). Returns nonzero when the resolved user is root; the
# caller must fail closed.
resolve_gate_user() {
  QUALIFY_UID="${Q_QUALIFY_CALLER_UID:-${SUDO_UID:-}}"
  QUALIFY_GID="${Q_QUALIFY_CALLER_GID:-${SUDO_GID:-}}"
  if [ -z "$QUALIFY_UID" ] || [ -z "$QUALIFY_GID" ]; then
    QUALIFY_UID="$(id -u nobody)"
    QUALIFY_GID="$(id -g nobody)"
  fi
  [ "$QUALIFY_UID" != "0" ]
}

# stage_dependency_store SOURCE_STORE ADDON_DIR VERSION
#
# Copy the reviewed locked dependency store (without compiled caches) into
# the isolated add-on directory so Racket VERSION resolves it at
# ADDON_DIR/VERSION/. Two source layouts are accepted:
#   a) SOURCE_STORE is an add-on root containing VERSION/ — that segment is
#      copied;
#   b) SOURCE_STORE is the version directory itself — its contents are
#      copied into ADDON_DIR/VERSION/.
# Exit codes: 0 staged; 2 source missing; 3 layout assertion or copy
# failure. The assertion runs BEFORE any copy: the staged segment must be
# a version directory containing pkgs, otherwise the install would
# silently degrade to the network (v1.03.03 rehearsal defect). A failed
# stage must make the caller fail closed — never fall back to network.
stage_dependency_store() {
  local source_store="$1" addon_dir="$2" version="$3"
  if [ ! -d "$source_store" ]; then
    return 2
  fi
  local segment="$source_store"
  if [ -d "$source_store/$version" ]; then
    segment="$source_store/$version"
  fi
  if [ ! -d "$segment/pkgs" ]; then
    return 3
  fi
  mkdir -p "$addon_dir/$version"
  if ! tar -C "$segment" --exclude='compiled' --exclude='*.zo' -cf - . \
       | tar -C "$addon_dir/$version" -xf -; then
    return 3
  fi
  return 0
}

# Parse the lock verifier's machine-readable line: lock-ok runtime=... lock-digest=<hex>
lock_digest_of() {
  local line
  while IFS= read -r line; do
    if [[ "$line" =~ lock-digest=([0-9a-f]+) ]]; then
      printf '%s' "${BASH_REMATCH[1]}"
      return 0
    fi
  done <<< "$1"
  printf ''
}

do_namespace_qualify() {
  kv "subcommand" "qualify"
  kv "namespace" "private-mount"

  # Re-check identity INSIDE the namespace before trusting any mount.
  check_preflight
  if [ "$STATUS" = "fail" ]; then finish; fi

  local state="${Q_QUALIFY_STATE:-}"
  if [ -z "$state" ] || [ ! -d "$state" ]; then
    fail "internal state directory is missing; qualify must be entered through the sudo -n unshare wrapper"
    finish
  fi

  # Bind the chosen 9.3 binaries over the host binaries; the host is unchanged
  # outside this private mount namespace.
  local target_racket="/usr/bin/racket" target_raco="/usr/bin/raco"
  if [ ! -e "$target_racket" ] || [ ! -e "$target_raco" ]; then
    fail "namespace mount targets '$target_racket' and '$target_raco' must exist on the host; refusing to create files in /usr/bin"
    finish
  fi
  mount --bind "$RACKET_ROOT/bin/racket" "$target_racket"
  mount --bind "$RACKET_ROOT/bin/raco" "$target_raco"
  kv "mount_racket" "$target_racket"
  kv "mount_raco" "$target_raco"

  # A1: both the normal and a sanitized PATH must resolve to the chosen 9.3
  # inside the namespace; zero 8.10 is tolerated inside the gate lanes.
  local normal_output sanitized_output normal_version sanitized_version
  normal_output="$(racket -v 2>&1 || true)"
  sanitized_output="$(env -i PATH=/usr/bin:/bin racket -v 2>&1 || true)"
  normal_version="$(version_from_output "$normal_output")"
  sanitized_version="$(version_from_output "$sanitized_output")"
  kv "namespace_racket_version" "$normal_version"
  kv "namespace_sanitized_version" "$sanitized_version"
  if [ "$normal_version" != "9.3" ] || [ "$sanitized_version" != "9.3" ]; then
    fail "namespace identity mismatch: normal=$normal_version sanitized=$sanitized_version, expected 9.3; refusing to run gates on the host 8.10"
  fi
  if [ "$STATUS" = "fail" ]; then finish; fi

  if ! resolve_gate_user; then
    fail "resolved gate execution user is root (uid 0); the outer pass must record Q_QUALIFY_CALLER_UID/Q_QUALIFY_CALLER_GID from the invoking user — gates must never run as root (v1.03.03 rehearsal defect: sudo-wrapped launcher set SUDO_UID=0)"
    finish
  fi
  kv "gate_uid" "$QUALIFY_UID"
  kv "gate_gid" "$QUALIFY_GID"
  local iso="$state/isolated"
  mkdir -p "$iso/home" "$iso/pltaddon"
  QUALIFY_ISO_HOME="$iso/home"
  QUALIFY_ISO_ADDON="$iso/pltaddon"

  # Isolated dependencies: copy the reviewed locked user store WITHOUT
  # compiled caches. The source store is never modified. The staged layout
  # is asserted before any install so the install can never silently
  # degrade to the network (v1.03.03 rehearsal defect).
  local source_store="${Q_QUALIFY_LOCKED_STORE:-${Q_QUALIFY_CALLER_HOME:-/home/user}/.cache/q-racket-addon/$RACKET_VERSION}"
  kv "locked_store_source" "$source_store"
  local store_rc=0
  stage_dependency_store "$source_store" "$QUALIFY_ISO_ADDON" "$RACKET_VERSION" || store_rc=$?
  case "$store_rc" in
    0) kv "dependency_store_layout" "$RACKET_VERSION/pkgs" ;;
    2) fail "locked dependency store '$source_store' is missing; stage the reviewed store and set Q_QUALIFY_LOCKED_STORE (no network install is performed)"
       finish ;;
    *) fail "store layout assertion failed: '$QUALIFY_ISO_ADDON/$RACKET_VERSION/pkgs' is missing after the copy; refusing a network-degraded install (v1.03.03 rehearsal defect)"
       finish ;;
  esac
  chown -R "$QUALIFY_UID:$QUALIFY_GID" "$iso"
  unset PLTCOMPILEDROOTS
  kv "pltcompiledroots" "unset"
  kv "dependency_store_digest" "$(find "$QUALIFY_ISO_ADDON" -type f -print0 | LC_ALL=C sort -z | xargs -0 -r sha256sum | sha256sum | cut -d' ' -f1)"

  local expected_digest="${Q_QUALIFY_EXPECTED_LOCK_DIGEST:-9cac5105e7ec92b25039d6adb5046121b528a076b6565759c07e77ef31840248}"
  local worktree_q="$(shell_quote "$WORKTREE")"
  local lock_out digest

  # Dependency install: canonical flags only, never a global setup.
  local q_installed="false"
  if run_as_user "cd $worktree_q && raco pkg show --scope user q 2>/dev/null | grep -q '\[none\]'" ; then
    q_installed="false"
  else
    q_installed="true"
  fi
  kv "q_preinstalled" "$q_installed"
  if [ "$q_installed" = "true" ]; then
    # Reuse the canonical relink path; never remove an existing install.
    run_as_user "cd $worktree_q && raco pkg update --name q --link --batch --no-setup $worktree_q"
  else
    run_as_user "cd $worktree_q && raco pkg install --name q --auto --batch --no-setup --no-docs $worktree_q"
  fi

  # A2: verify the runtime-scoped lock BEFORE setup, run the canonical setup,
  # then verify the lock AGAIN. No cross-runtime fallback.
  lock_out="$(run_as_user "cd $worktree_q && racket ci/verify-racket-package-lock.rkt --racket-version 9.3")"
  digest="$(lock_digest_of "$lock_out")"
  kv "lock_digest_before_setup" "$digest"
  if [ "$digest" != "$expected_digest" ]; then
    fail "lock digest before setup '$digest' != expected '$expected_digest'; refusing to proceed (A2)"
  fi

  run_as_user "cd $worktree_q && raco setup --no-docs --jobs 4 --pkgs q fmt"

  lock_out="$(run_as_user "cd $worktree_q && racket ci/verify-racket-package-lock.rkt --racket-version 9.3")"
  digest="$(lock_digest_of "$lock_out")"
  kv "lock_digest_after_setup" "$digest"
  if [ "$digest" != "$expected_digest" ]; then
    fail "lock digest after setup '$digest' != expected '$expected_digest'; refusing to proceed (A2)"
  fi
  if [ "$STATUS" = "fail" ]; then finish; fi

  # A3: purge stale workspace bytecode in the scratch worktree only, outside
  # the frozen metadata-discovery fixture. No foreign PLTCOMPILEDROOTS.
  run_as_user "cd $worktree_q && find . -type f -name '*.zo' -not -path './tests/metadata-discovery/fixture/*' -delete"
  run_as_user "cd $worktree_q && find . -depth -type d -name compiled -not -path './tests/metadata-discovery/fixture/*' -exec rm -rf {} +"
  local zo_after
  zo_after="$(cd "$WORKTREE" && find . -type f -name '*.zo' -not -path './tests/metadata-discovery/fixture/*' | wc -l | tr -d ' ')"
  kv "workspace_zo_after_purge" "$zo_after"
  if [ "$zo_after" != "0" ]; then
    fail "BUG-0065 purge failed: $zo_after stale .zo files remain in $WORKTREE"
  fi

  # A5: four UNSHARDED canonical gate suites. No shard flags are ever passed;
  # preflight already refused every shard marker.
  local gate_jobs="${Q_QUALIFY_GATE_JOBS:-4}"
  local suite gate_args
  for suite in fast arch workflows tui; do
    gate_args="$(gate_args_for_suite "$suite")"
    kv "gate_${suite}_args" "$gate_args --jobs $gate_jobs --timeout 300 --record-gate-evidence"
    run_as_user "cd $worktree_q && ./qt $gate_args --jobs $gate_jobs --timeout 300 --record-gate-evidence --json-out $(shell_quote "$state/results-$suite.json")"
    kv "gate_${suite}" "pass"
  done

  # Copy the raw gate records unchanged and record their hashes.
  local evidence_dir="$state/evidence"
  mkdir -p "$evidence_dir"
  if [ -d "$WORKTREE/.gate-evidence" ]; then
    cp -a "$WORKTREE/.gate-evidence/." "$evidence_dir/"
  fi
  local evidence_file
  for evidence_file in "$evidence_dir"/*; do
    [ -f "$evidence_file" ] || continue
    kv "evidence_hash_$(basename "$evidence_file")" "$(sha256sum "$evidence_file" | cut -d' ' -f1)"
  done

  # Strict readiness and the canonical 7/7 release_preflight tool.
  run_as_user "cd $worktree_q && racket scripts/lint-release-readiness.rkt --strict --context tag-publish"
  kv "strict_readiness" "pass"

  local qtool
  qtool="$(find_qtool)"
  if [ -z "$qtool" ]; then
    fail "release_preflight tool not found; expected scripts/zcode/qtool in the repo or its parent workspace (reuse, do not reimplement)"
  else
    local version="${Q_QUALIFY_VERSION:-}"
    if [ -z "$version" ]; then
      version="$(cd "$WORKTREE" && grep -m1 -oE 'q-version[[:space:]]+"[0-9]+\.[0-9]+\.[0-9]+"' util/version.rkt | grep -oE '[0-9]+\.[0-9]+\.[0-9]+' || true)"
    fi
    if [ -z "$version" ]; then
      fail "cannot determine release version for release_preflight; set Q_QUALIFY_VERSION explicitly"
    else
      local params qtool_q
      params="$(printf '{"q_dir": "%s", "version": "%s"}' "$WORKTREE" "$version")"
      qtool_q="$(shell_quote "$qtool")"
      run_release_preflight "cd $worktree_q && $qtool_q release_preflight $(shell_quote "$params")"
      kv "release_version" "$version"
    fi
  fi

  kv "state_dir" "$state"
  kv "tag_release_network_mutation" "none"
  finish
}

do_outer_qualify() {
  kv "subcommand" "qualify"

  # Release qualification is the 9.3 lane; the explicit 8.10 lane is a
  # preflight-only capability and can never qualify a release.
  if [ "$RACKET_VERSION" != "9.3" ]; then
    fail "release qualification requires --racket-version 9.3 (the explicit 8.10 lane is preflight-only); refusing to qualify at '$RACKET_VERSION'"
  fi

  check_preflight
  if [ "$STATUS" = "fail" ]; then finish; fi

  # Namespace capability is checked BEFORE any state directory, mount, copy,
  # install, test or git operation. Failure here is loud and mutation-free.
  local missing=()
  command -v sudo >/dev/null 2>&1 || missing+=(sudo)
  command -v unshare >/dev/null 2>&1 || missing+=(unshare)
  command -v setpriv >/dev/null 2>&1 || missing+=(setpriv)
  if [ "${#missing[@]}" -gt 0 ]; then
    fail "namespace prerequisites unavailable: missing ${missing[*]}; sudo -n unshare --mount --propagation private is required. qualify fails closed and refuses to fall back to host 8.10 (A1/A6)"
  elif ! sudo -n true >/dev/null 2>&1; then
    fail "sudo -n is unavailable (password prompt or insufficient rights); sudo -n unshare --mount --propagation private is required. qualify fails closed and refuses to fall back to host 8.10 (A1/A6)"
  fi
  if [ "$STATUS" = "fail" ]; then finish; fi

  # Record the host identity while /usr/bin/racket is still the host 8.10.
  local host_version host_digest
  host_version="$(version_from_output "$("$HOST_RACKET" -v 2>&1 || true)")"
  host_digest="$(file_digest "$HOST_RACKET")"
  kv "host_racket_version" "$host_version"
  kv "host_racket_digest" "$host_digest"

  local state
  state="$(mktemp -d "${TMPDIR:-/tmp}/q-qualify.XXXXXX")"
  kv "state_dir" "$state"
  kv "namespace" "private-mount-requested"

  # Re-enter this same script through a private mount namespace. The env
  # marker distinguishes the inner pass from the outer capability pass.
  # sudo resets the environment, so every knob the inner path consumes is
  # passed explicitly here. The invoking uid/gid are recorded NOW (before
  # exec sudo) because a sudo-wrapped launcher makes SUDO_UID=0 unusable
  # and the inner pass must never run gates as root.
  exec sudo -n unshare --mount --propagation private \
    env Q_QUALIFY_IN_NAMESPACE=1 Q_QUALIFY_STATE="$state" \
    Q_QUALIFY_CALLER_HOME="$HOME" \
    Q_QUALIFY_CALLER_UID="$(id -u)" Q_QUALIFY_CALLER_GID="$(id -g)" \
    Q_QUALIFY_HOST_VERSION="$host_version" Q_QUALIFY_HOST_DIGEST="$host_digest" \
    Q_QUALIFY_LOCKED_STORE="${Q_QUALIFY_LOCKED_STORE:-}" \
    Q_QUALIFY_EXPECTED_LOCK_DIGEST="${Q_QUALIFY_EXPECTED_LOCK_DIGEST:-}" \
    Q_QUALIFY_GATE_JOBS="${Q_QUALIFY_GATE_JOBS:-}" \
    Q_QUALIFY_VERSION="${Q_QUALIFY_VERSION:-}" \
    "$BASH_BIN" "$SCRIPT_PATH" qualify \
    --racket-root "$RACKET_ROOT" --host-racket "$HOST_RACKET" \
    --commit "$COMMIT" --worktree "$WORKTREE" \
    --racket-version "$RACKET_VERSION"
}

main() {
  if [ "$#" -lt 1 ]; then usage; exit 2; fi
  local subcommand="$1"
  shift
  parse_args "$@"
  case "$subcommand" in
    preflight) do_preflight ;;
    qualify)
      if [ "${Q_QUALIFY_IN_NAMESPACE:-0}" = "1" ]; then
        do_namespace_qualify
      else
        do_outer_qualify
      fi
      ;;
    *) usage; die "unknown subcommand: $subcommand" ;;
  esac
}

# Testability affordance (v1.03.03 W1): sourcing the script defines the
# functions (run_as_user, gate_args_for_suite) without executing main, so
# tests can exercise the gate-context helpers directly.
if [ -z "${QUALIFY_SOURCE_ONLY:-}" ]; then
  main "$@"
fi

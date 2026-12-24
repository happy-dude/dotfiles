#!/usr/bin/env bash

# The updater's argument handling decides whether a run mutates the checkout,
# so every rejection here must happen before any step runs. Modes that would
# perform work are never invoked; only the paths that refuse are exercised.

set -euo pipefail
IFS=$'\n\t'

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
UPDATE_SCRIPT="$SCRIPT_DIR/update.sh"

# shellcheck disable=SC1091 # Sourced from the repository.
source "$SCRIPT_DIR/lib/test-helpers.sh"
test_setup

# Run the updater and require it to refuse with the expected explanation.
assert_rejects() {
  local description=$1
  local expected=$2
  shift 2
  local output status=0

  output=$(bash "$UPDATE_SCRIPT" "$@" 2>&1) || status=$?
  ((status != 0)) || fail "$description: expected a non-zero exit"
  grep -F -- "$expected" <<<"$output" >/dev/null ||
    fail "$description: expected '$expected', got: $output"
}

help_output="$(bash "$UPDATE_SCRIPT" --help)"
grep -F -- 'Usage:' <<<"$help_output" >/dev/null ||
  fail 'help output does not describe usage'

assert_rejects 'unknown option' 'unknown option: --nonsense' --nonsense

# A mode is a mode, not a directory: naming two must be refused rather than
# silently treating the second as somewhere to operate.
assert_rejects 'two modes' 'multiple modes specified: check and apply' \
  check apply
assert_rejects 'two directories' \
  'multiple repository directories specified: /tmp and /var' \
  check /tmp /var

# Activation cannot be skipped in the mode whose purpose is to activate.
assert_rejects 'apply without activation' \
  'apply mode cannot be combined with --skip-home-manager' \
  apply --skip-home-manager

# Check mode never mutates the lock or active profile, so --confirm is invalid.
assert_rejects 'check with confirm' \
  'check mode cannot be combined with --confirm' \
  check --confirm

# --confirm without an interactive terminal must fail before any step runs.
assert_rejects 'confirm without terminal' \
  'interactive terminal' \
  update --confirm </dev/null

# Profile selection must prefer `<user>@<short-host>` when exported by the
# flake, fall back to `<user>`, and honor an explicit HOME_MANAGER_FLAKE.
(
  # shellcheck source-path=SCRIPTDIR
  # shellcheck source=update.sh
  source "$SCRIPT_DIR/update.sh"
  fake_bin="$TMPDIR_TEST/profile-bin"
  mkdir -p "$fake_bin"
  # Synthetic `<user>@<host>` fixture verifying lookup precedence when a host
  # profile exists, plus fallback to `<user>` when absent.
  printf '#!%s\nprintf "schan\\n"\n' "$(command -v bash)" >"$fake_bin/whoami"
  printf '#!%s\nprintf "desk\\n"\n' "$(command -v bash)" >"$fake_bin/hostname"
  printf '#!%s\ncase "$*" in *'\''"schan@desk"'\''*) printf "true\\n" ;; *) printf "false\\n" ;; esac\n' \
    "$(command -v bash)" >"$fake_bin/nix"
  chmod 0755 "$fake_bin/whoami" "$fake_bin/hostname" "$fake_bin/nix"
  PATH="$fake_bin:$PATH"
  unset HOME_MANAGER_FLAKE
  RESOLVED_HOME_MANAGER_FLAKE=""
  resolve_home_manager_flake
  test "$RESOLVED_HOME_MANAGER_FLAKE" = '.#schan@desk'
  # Subsequent calls reuse the cached result without invoking nix again.
  printf '#!%s\nexit 99\n' "$(command -v bash)" >"$fake_bin/nix"
  chmod 0755 "$fake_bin/nix"
  resolve_home_manager_flake
  test "$RESOLVED_HOME_MANAGER_FLAKE" = '.#schan@desk'

  printf '#!%s\ncase "$*" in *'\''"schan@desk"'\''*) printf "true\\n" ;; *) printf "false\\n" ;; esac\n' \
    "$(command -v bash)" >"$fake_bin/nix"
  chmod 0755 "$fake_bin/nix"
  printf '#!%s\nprintf "stachan\\n"\n' "$(command -v bash)" >"$fake_bin/whoami"
  RESOLVED_HOME_MANAGER_FLAKE=""
  resolve_home_manager_flake
  test "$RESOLVED_HOME_MANAGER_FLAKE" = '.#stachan'

  printf '#!%s\nprintf "schan\\n"\n' "$(command -v bash)" >"$fake_bin/whoami"
  printf '#!%s\nprintf "nova\\n"\n' "$(command -v bash)" >"$fake_bin/hostname"
  RESOLVED_HOME_MANAGER_FLAKE=""
  resolve_home_manager_flake
  test "$RESOLVED_HOME_MANAGER_FLAKE" = '.#schan'

  export HOME_MANAGER_FLAKE='.#custom'
  resolve_home_manager_flake
  test "$RESOLVED_HOME_MANAGER_FLAKE" = '.#custom'

  # A failing nix eval must fail closed rather than silently falling back.
  unset HOME_MANAGER_FLAKE
  RESOLVED_HOME_MANAGER_FLAKE=""
  printf '#!%s\nexit 1\n' "$(command -v bash)" >"$fake_bin/nix"
  chmod 0755 "$fake_bin/nix"
  if resolve_home_manager_flake >/dev/null 2>&1; then
    exit 1
  fi

)

printf 'Updater CLI tests passed.\n'

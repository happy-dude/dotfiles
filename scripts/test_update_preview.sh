#!/usr/bin/env bash

# Exercise pre-activation incoming-commit and flake.lock diffs in update.sh.

set -euo pipefail
IFS=$'\n\t'

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
UPDATE_SCRIPT="$SCRIPT_DIR/update.sh"

# shellcheck source-path=SCRIPTDIR
# shellcheck source=lib/test-helpers.sh
source "$SCRIPT_DIR/lib/test-helpers.sh"
test_setup

make_lock() {
  local path="$1"
  local rev="$2"
  local ts="$3"
  cat >"$path" <<LOCK
{
  "version": 7,
  "root": "root",
  "nodes": {
    "root": {
      "inputs": {
        "nixpkgs": "nixpkgs"
      }
    },
    "nixpkgs": {
      "locked": {
        "type": "github",
        "owner": "NixOS",
        "repo": "nixpkgs",
        "rev": "$rev",
        "lastModified": $ts,
        "narHash": "sha256-aaaaaaaaaaaaaaaaaaaaaaaa"
      }
    }
  }
}
LOCK
}

origin="$TMPDIR_TEST/origin.git"
seed="$TMPDIR_TEST/seed"
repo="$TMPDIR_TEST/checkout"
fake_bin="$TMPDIR_TEST/bin"
mkdir -p "$seed" "$fake_bin"

git init --quiet --bare --initial-branch=main "$origin"
git -C "$seed" init --quiet --initial-branch=main
make_lock "$seed/flake.lock" "1111111100000000000000000000000000000000" 1765843200
commit_all "$seed" 'tests: initial lock'
git -C "$seed" remote add origin "$origin"
git -C "$seed" push --quiet -u origin main
git clone --quiet "$origin" "$repo"
git -C "$repo" config user.name 'Update Test'
git -C "$repo" config user.email 'update-test@example.invalid'

printf 'upstream-change\n' >"$seed/note.txt"
commit_all "$seed" 'tests: upstream note'
git -C "$seed" push --quiet origin main

printf '#!%s\n' "$(command -v bash)" >"$fake_bin/nix"
cat >>"$fake_bin/nix" <<'FAKE'
case "$1" in
eval) printf 'false\n' ;;
fmt) exit 0 ;;
flake)
  case "$2" in
  update) [ -z "${FAKE_LOCK_NEXT:-}" ] || cp "$FAKE_LOCK_NEXT" flake.lock ;;
  check) exit 0 ;;
  *) exit 91 ;;
  esac
  ;;
*) exit 91 ;;
esac
FAKE

printf '#!%s\n' "$(command -v bash)" >"$fake_bin/home-manager"
cat >>"$fake_bin/home-manager" <<'FAKE'
[[ $1 == build ]] || exit 92
FAKE
chmod 0755 "$fake_bin/nix" "$fake_bin/home-manager"

lock_v2="$TMPDIR_TEST/lock-v2.json"
make_lock "$lock_v2" "2222222200000000000000000000000000000000" 1765929600

run_output="$(
  PATH="$fake_bin:$PATH" \
    FAKE_LOCK_NEXT="$lock_v2" \
    bash "$UPDATE_SCRIPT" update --skip-submodules --skip-home-manager "$repo" 2>&1
)"

line_of() {
  grep -n -m 1 -F -- "$1" <<<"$run_output" | cut -d: -f1 || true
}
l_pull="$(line_of 'Incoming commits:')"
l_commit="$(line_of 'tests: upstream note')"
l_flake="$(line_of '=== Flake input changes ===')"
l_input="$(line_of '11111111 (2025-12-16) -> 22222222 (2025-12-17)')"
l_check="$(line_of '=== Validating flake checks ===')"

for ln in "$l_pull" "$l_commit" "$l_flake" "$l_input" "$l_check"; do
  [ -n "$ln" ] || fail "missing expected output line in: $run_output"
done
((l_pull < l_commit && l_commit < l_flake && l_flake < l_input && l_input < l_check)) ||
  fail "incoming commits and flake diff printed out of order: $run_output"

# Malformed flake.lock warns without failing check mode.
printf 'not-json\n' >"$repo/flake.lock"
bad_lock_output="$(
  PATH="$fake_bin:$PATH" bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)" || fail 'malformed flake.lock caused check mode to fail'
grep -F -- 'Could not compare flake.lock input changes' <<<"$bad_lock_output" >/dev/null ||
  fail 'malformed flake.lock did not emit a warning'

# Clean check mode omits the Flake input changes section.
git -C "$repo" checkout -- flake.lock
clean_check_output="$(
  PATH="$fake_bin:$PATH" bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)"
if grep -F -- '=== Flake input changes ===' <<<"$clean_check_output" >/dev/null; then
  fail 'clean check mode unexpectedly printed Flake input changes'
fi

printf 'Updater incoming-commit and flake-diff tests passed.\n'

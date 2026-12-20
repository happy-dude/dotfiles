#!/usr/bin/env bash

# Exercise pre-activation visibility in scripts/update.sh:
# - incoming commits (including merges) printed right after fast-forward pull
# - logical flake.lock input diff printed before validation
# - planned Home Manager closure diff printed before lock commit / switch,
#   without creating ./result in the repository, cleaning temporary build dirs
#   on success/failure/abort, and avoiding duplicate diff-closures when the
#   switched generation matches the preview (while rerunning on mismatch or
#   failed preview)
# - --confirm failing closed up front on non-TTY stdin, aborting on decline /
#   bare Enter / non-yes / EOF while preserving flake.lock, and proceeding on
#   explicit confirmation via a real PTY.

set -euo pipefail
IFS=$'\n\t'

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
UPDATE_SCRIPT="$SCRIPT_DIR/update.sh"

# shellcheck source-path=SCRIPTDIR
# shellcheck source=lib/test-helpers.sh
source "$SCRIPT_DIR/lib/test-helpers.sh"
test_setup

assert_no_build_dirs() {
  local leftover
  leftover="$(find "$TMPDIR_TEST" -name 'dotfiles-hm-build.*')"
  [ -z "$leftover" ] || fail "leftover temporary build directories: $leftover"
}

make_lock() {
  local path="$1"
  local rev="$2"
  local ts="$3"
  cat >"$path" <<EOF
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
EOF
}

# 1. Relative flake URI translation & legacy profile path resolution.
(
  # shellcheck source-path=SCRIPTDIR
  # shellcheck source=update.sh
  source "$UPDATE_SCRIPT"
  # Sourcing update.sh must not clobber the caller's SCRIPT_DIR.
  test "$SCRIPT_DIR" = "$(dirname -- "$UPDATE_SCRIPT")"

  test "$(resolve_flake_uri_from_dir '.#schan@nova' '/repo')" = '/repo#schan@nova'
  test "$(resolve_flake_uri_from_dir '.' '/repo')" = '/repo'
  test "$(resolve_flake_uri_from_dir '.?submodules=1#schan' '/repo')" = '/repo?submodules=1#schan'
  test "$(resolve_flake_uri_from_dir './sub#schan' '/repo')" = '/repo/sub#schan'
  test "$(resolve_flake_uri_from_dir './sub?dir=x#schan' '/repo')" = '/repo/sub?dir=x#schan'
  test "$(resolve_flake_uri_from_dir '../other#schan' '/repo')" = '/repo/../other#schan'
  test "$(resolve_flake_uri_from_dir 'path:.#schan' '/repo')" = 'path:/repo#schan'
  test "$(resolve_flake_uri_from_dir 'path:.?submodules=1#schan' '/repo')" = 'path:/repo?submodules=1#schan'
  test "$(resolve_flake_uri_from_dir 'path:./sub#schan' '/repo')" = 'path:/repo/sub#schan'
  test "$(resolve_flake_uri_from_dir 'path:sub/dir#schan' '/repo')" = 'path:/repo/sub/dir#schan'
  test "$(resolve_flake_uri_from_dir 'path:../other#schan' '/repo')" = 'path:/repo/../other#schan'
  test "$(resolve_flake_uri_from_dir 'path:/abs#schan' '/repo')" = 'path:/abs#schan'
  test "$(resolve_flake_uri_from_dir '/abs/path#schan' '/repo')" = '/abs/path#schan'
  test "$(resolve_flake_uri_from_dir 'github:org/repo#schan' '/repo')" = 'github:org/repo#schan'

  # Legacy per-user Nix profile fallback when XDG profiles directory is absent.
  legacy_nix="$TMPDIR_TEST/legacy-nix"
  legacy_gen="$TMPDIR_TEST/legacy-gen"
  mkdir -p "$legacy_nix/profiles/per-user/testuser" "$legacy_gen"
  ln -s "$legacy_gen" "$legacy_nix/profiles/per-user/testuser/home-manager"
  resolved_legacy="$(
    XDG_STATE_HOME="$TMPDIR_TEST/no-xdg" \
      NIX_STATE_DIR="$legacy_nix" \
      USER=testuser \
      current_home_manager_generation
  )"
  test "$resolved_legacy" = "$legacy_gen"
)

# 2. End-to-end fixture: pull incoming commits + flake.lock diff + HM preview.
origin="$TMPDIR_TEST/origin.git"
seed="$TMPDIR_TEST/seed"
repo="$TMPDIR_TEST/checkout"
fake_bin="$TMPDIR_TEST/bin"
state_dir="$TMPDIR_TEST/state"
empty_nix_state="$TMPDIR_TEST/empty-nix-state"
gen_old="$TMPDIR_TEST/gen-old"
gen_new="$TMPDIR_TEST/gen-new"
gen_other="$TMPDIR_TEST/gen-other"
diff_log="$TMPDIR_TEST/diff.log"
hm_log="$TMPDIR_TEST/hm.log"
mkdir -p "$seed" "$fake_bin" "$state_dir/nix/profiles" "$empty_nix_state" \
  "$gen_old" "$gen_new" "$gen_other"
ln -s "$gen_old" "$state_dir/nix/profiles/home-manager"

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
eval)
  printf 'false\n'
  ;;
fmt)
  exit 0
  ;;
flake)
  case "$2" in
  update)
    if [ -n "${FAKE_LOCK_NEXT:-}" ]; then
      cp "$FAKE_LOCK_NEXT" flake.lock
    fi
    ;;
  check)
    exit 0
    ;;
  *)
    exit 91
    ;;
  esac
  ;;
store)
  [ "$2" = diff-closures ] || exit 91
  printf '%s -> %s\n' "$3" "$4" >>"$FAKE_DIFF_LOG"
  if [ -n "${FAKE_FAIL_FIRST_DIFF:-}" ] && [ "$(wc -l <"$FAKE_DIFF_LOG")" -eq 1 ]; then
    exit 1
  fi
  printf 'ripgrep: 14.0 -> 15.0\n'
  ;;
*)
  exit 91
  ;;
esac
FAKE

printf '#!%s\n' "$(command -v bash)" >"$fake_bin/home-manager"
cat >>"$fake_bin/home-manager" <<'FAKE'
printf '%s|%s\n' "$PWD" "$*" >>"$FAKE_HM_LOG"
case "$1" in
build)
  if [ -n "${FAKE_BUILD_FAIL:-}" ]; then
    exit 1
  fi
  if [ -z "${FAKE_SKIP_RESULT:-}" ]; then
    ln -sfn "$FAKE_GEN_BUILT" result
  fi
  ;;
switch)
  ln -sfn "${FAKE_GEN_SWITCHED:-$FAKE_GEN_BUILT}" \
    "$XDG_STATE_HOME/nix/profiles/home-manager"
  ;;
*)
  exit 92
  ;;
esac
FAKE
chmod 0755 "$fake_bin/nix" "$fake_bin/home-manager"

lock_v2="$TMPDIR_TEST/lock-v2.json"
make_lock "$lock_v2" "2222222200000000000000000000000000000000" 1765929600
: >"$diff_log"
: >"$hm_log"

run_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_LOCK_NEXT="$lock_v2" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" update --skip-submodules "$repo" 2>&1
)"

line_of() {
  grep -n -m 1 -F -- "$1" <<<"$run_output" | cut -d: -f1 || true
}
l_pull="$(line_of 'Incoming commits:')"
l_commit="$(line_of 'tests: upstream note')"
l_flake="$(line_of '=== Flake input changes ===')"
l_input="$(line_of '11111111 (2025-12-16) -> 22222222 (2025-12-17)')"
l_check="$(line_of '=== Validating flake checks ===')"
l_preview="$(line_of '=== Planned Home Manager changes ===')"
l_pkg="$(line_of 'ripgrep: 14.0 -> 15.0')"
l_switch="$(line_of '=== Running home-manager switch ===')"
l_match="$(line_of 'Nix closure changes: (matches planned preview above)')"

for ln in "$l_pull" "$l_commit" "$l_flake" "$l_input" "$l_check" "$l_preview" "$l_pkg" "$l_switch" "$l_match"; do
  [ -n "$ln" ] || fail "missing expected output line in: $run_output"
done
((l_pull < l_commit && l_commit < l_flake && l_flake < l_input && l_input < l_check && l_check < l_preview && l_preview < l_pkg && l_pkg < l_switch && l_switch < l_match)) ||
  fail "preview stages printed out of order: $run_output"

# Verify build ran outside checkout with absolute --flake, switch ran in checkout,
# no ./result in checkout, no leftover build dirs, and exact single diff pair.
[ ! -e "$repo/result" ] || fail 'home-manager build left ./result in the checkout'
assert_no_build_dirs
build_call="$(sed -n '1p' "$hm_log")"
switch_call="$(sed -n '2p' "$hm_log")"
[[ $build_call == *"/dotfiles-hm-build."*"|build --flake $repo#"* ]] ||
  fail "home-manager build did not run in temp dir with absolute flake URI: $build_call"
[[ $switch_call == "$repo|switch --flake .#"* ]] ||
  fail "home-manager switch did not run in checkout: $switch_call"
[ "$(wc -l <"$diff_log")" -eq 1 ] ||
  fail 'diff-closures ran more than once when switched generation matched preview'
grep -Fx -- "$gen_old -> $gen_new" "$diff_log" >/dev/null ||
  fail "unexpected preview diff operands: $(<"$diff_log")"

# 3. Mismatched switched generation reruns diff-closures with exact endpoints.
ln -sfn "$gen_old" "$state_dir/nix/profiles/home-manager"
: >"$diff_log"
: >"$hm_log"
mismatch_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_GEN_SWITCHED="$gen_other" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" apply "$repo" 2>&1
)"
[ "$(wc -l <"$diff_log")" -eq 2 ] ||
  fail 'post-activation diff did not rerun when switched generation differed from preview'
test "$(sed -n '1p' "$diff_log")" = "$gen_old -> $gen_new"
test "$(sed -n '2p' "$diff_log")" = "$gen_old -> $gen_other"
grep -F -- "Current:  $gen_other" <<<"$mismatch_output" >/dev/null ||
  fail 'post-activation changelog omitted mismatched switched generation'
assert_no_build_dirs

# 4. Failed preview diff warns without failing and post-activation diff reruns.
ln -sfn "$gen_old" "$state_dir/nix/profiles/home-manager"
: >"$diff_log"
retry_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_FAIL_FIRST_DIFF=1 \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" apply "$repo" 2>&1
)"
grep -F -- 'Could not compare the planned Home Manager generation closures' <<<"$retry_output" >/dev/null ||
  fail 'failed preview diff did not warn'
[ "$(wc -l <"$diff_log")" -eq 2 ] ||
  fail 'post-activation diff did not rerun after failed preview diff'
assert_no_build_dirs

# 5. Missing result symlink after successful build warns without failing.
no_result_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_SKIP_RESULT=1 \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)"
grep -F -- 'produced no result link; skipping closure preview' <<<"$no_result_output" >/dev/null ||
  fail 'missing result symlink did not emit a warning'
assert_no_build_dirs

# 6. Failed build cleans up temp dir; failed mktemp fails closed without touching ./result.
build_fail_status=0
PATH="$fake_bin:$PATH" \
  XDG_STATE_HOME="$state_dir" \
  NIX_STATE_DIR="$empty_nix_state" \
  FAKE_GEN_BUILT="$gen_new" \
  FAKE_BUILD_FAIL=1 \
  FAKE_DIFF_LOG="$diff_log" \
  FAKE_HM_LOG="$hm_log" \
  bash "$UPDATE_SCRIPT" check "$repo" >/dev/null 2>&1 || build_fail_status=$?
[ "$build_fail_status" -ne 0 ] || fail 'failed build unexpectedly succeeded'
assert_no_build_dirs

printf 'keep-me\n' >"$repo/result"
mktemp_fail_status=0
mktemp_fail_output="$(
  TMPDIR="$TMPDIR_TEST/nonexistent-tmpdir" \
    PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)" || mktemp_fail_status=$?
[ "$mktemp_fail_status" -ne 0 ] || fail 'mktemp failure did not abort build'
grep -F -- 'Cannot create temporary directory' <<<"$mktemp_fail_output" >/dev/null ||
  fail 'mktemp failure lacked diagnostic'
[ -f "$repo/result" ] && [ ! -L "$repo/result" ] && [ "$(<"$repo/result")" = 'keep-me' ] ||
  fail 'mktemp failure allowed build to overwrite checkout ./result'
rm -f "$repo/result"

# 7. check mode (dirty lock, no active gen, malformed lock, clean lock) and --skip-home-manager.
lock_v3="$TMPDIR_TEST/lock-v3.json"
make_lock "$lock_v3" "3333333300000000000000000000000000000000" 1766016000
cp "$lock_v3" "$repo/flake.lock"
ln -sfn "$gen_old" "$state_dir/nix/profiles/home-manager"
head_before_check="$(git -C "$repo" rev-parse HEAD)"
check_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)"
grep -F -- '22222222 (2025-12-17) -> 33333333 (2025-12-18)' <<<"$check_output" >/dev/null ||
  fail 'check mode omitted dirty flake.lock input diff'
grep -F -- '=== Planned Home Manager changes ===' <<<"$check_output" >/dev/null ||
  fail 'check mode omitted planned Home Manager changes preview'
grep -F -- 'ripgrep: 14.0 -> 15.0' <<<"$check_output" >/dev/null ||
  fail 'check mode omitted closure diff'
[ "$(git -C "$repo" rev-parse HEAD)" = "$head_before_check" ] ||
  fail 'check mode mutated git HEAD'
[ "$(readlink -f -- "$state_dir/nix/profiles/home-manager")" = "$gen_old" ] ||
  fail 'check mode mutated active Home Manager profile'

no_active_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$TMPDIR_TEST/missing-state" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)"
grep -F -- 'Current: (none)' <<<"$no_active_output" >/dev/null ||
  fail 'missing active generation did not print Current: (none)'

printf 'not-json\n' >"$repo/flake.lock"
bad_lock_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)" || fail 'malformed flake.lock caused check mode to fail'
grep -F -- 'Could not compare flake.lock input changes' <<<"$bad_lock_output" >/dev/null ||
  fail 'malformed flake.lock did not emit a warning'

git -C "$repo" checkout -- flake.lock
clean_check_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" check "$repo" 2>&1
)"
if grep -F -- '=== Flake input changes ===' <<<"$clean_check_output" >/dev/null; then
  fail 'clean check mode unexpectedly printed Flake input changes'
fi

skip_hm_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" update --skip-pull --skip-submodules --skip-nix-fmt --skip-nix-flake --skip-home-manager "$repo" 2>&1
)"
grep -F -- '=== Planned Home Manager changes ===' <<<"$skip_hm_output" >/dev/null ||
  fail '--skip-home-manager omitted planned Home Manager preview'
assert_no_build_dirs

# 8. --confirm without a TTY fails up front before pull or nix flake update.
cp "$lock_v3" "$repo/flake.lock"
lock_before_nontty="$(<"$repo/flake.lock")"
ln -sfn "$gen_old" "$state_dir/nix/profiles/home-manager"
non_tty_status=0
non_tty_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_LOCK_NEXT="$lock_v2" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    bash "$UPDATE_SCRIPT" update --confirm "$repo" </dev/null 2>&1
)" || non_tty_status=$?
[ "$non_tty_status" -ne 0 ] ||
  fail '--confirm succeeded without an interactive terminal'
grep -F -- 'interactive terminal' <<<"$non_tty_output" >/dev/null ||
  fail '--confirm non-TTY refusal lacked explanation'
if grep -F -- '=== Updating flake inputs ===' <<<"$non_tty_output" >/dev/null; then
  fail '--confirm non-TTY ran update steps before refusing'
fi
[ "$(<"$repo/flake.lock")" = "$lock_before_nontty" ] ||
  fail '--confirm non-TTY modified flake.lock before refusing'
[ "$(readlink -f -- "$state_dir/nix/profiles/home-manager")" = "$gen_old" ] ||
  fail '--confirm non-TTY refusal activated profile'
[ "$(git -C "$repo" rev-parse HEAD)" = "$head_before_check" ] ||
  fail '--confirm non-TTY refusal committed flake.lock'

# 9. --confirm on a real PTY: decline, bare Enter, non-yes, EOF, and accept.
run_in_pty() {
  local reply="$1"
  shift
  python3 - "$reply" "$@" <<'PY'
import errno, os, pty, select, subprocess, sys, time

reply = sys.argv[1].encode()
cmd = sys.argv[2:]
master, slave = pty.openpty()
proc = subprocess.Popen(
    cmd,
    stdin=slave,
    stdout=slave,
    stderr=slave,
    close_fds=True,
)
os.close(slave)
buf = bytearray()
sent = False
deadline = time.monotonic() + 20.0
while time.monotonic() < deadline:
    r, _, _ = select.select([master], [], [], 0.1)
    if r:
        try:
            chunk = os.read(master, 4096)
        except OSError as exc:
            if exc.errno == errno.EIO:
                break
            raise
        if not chunk:
            break
        buf.extend(chunk)
        if not sent and b"[y/N]" in buf:
            os.write(master, reply)
            sent = True
    elif proc.poll() is not None:
        break
# Drain any trailing output written right before child exit.
while True:
    r, _, _ = select.select([master], [], [], 0.05)
    if not r:
        break
    try:
        chunk = os.read(master, 4096)
    except OSError as exc:
        if exc.errno == errno.EIO:
            break
        raise
    if not chunk:
        break
    buf.extend(chunk)
os.close(master)
rc = proc.wait(timeout=5)
sys.stdout.buffer.write(buf)
sys.exit(rc)
PY
}

for reply_case in $'n\n' $'\n' $'maybe\n' $'\x04'; do
  decline_status=0
  decline_output="$(
    PATH="$fake_bin:$PATH" \
      XDG_STATE_HOME="$state_dir" \
      NIX_STATE_DIR="$empty_nix_state" \
      FAKE_GEN_BUILT="$gen_new" \
      FAKE_DIFF_LOG="$diff_log" \
      FAKE_HM_LOG="$hm_log" \
      run_in_pty "$reply_case" \
      bash "$UPDATE_SCRIPT" update --skip-pull --skip-submodules --skip-nix-fmt --skip-nix-flake --confirm "$repo" 2>&1
  )" || decline_status=$?
  [ "$decline_status" -ne 0 ] ||
    fail "--confirm did not abort for reply: $reply_case"
  grep -F -- 'Aborted before committing flake.lock or activating Home Manager.' <<<"$decline_output" >/dev/null ||
    fail '--confirm decline did not report abort'
  grep -F -- 'git diff -- flake.lock' <<<"$decline_output" >/dev/null ||
    fail '--confirm decline did not print non-destructive lock inspection hint'
  [ "$(git -C "$repo" rev-parse HEAD)" = "$head_before_check" ] ||
    fail '--confirm decline committed flake.lock'
  [ "$(<"$repo/flake.lock")" = "$lock_before_nontty" ] ||
    fail '--confirm decline altered working flake.lock'
  [ "$(readlink -f -- "$state_dir/nix/profiles/home-manager")" = "$gen_old" ] ||
    fail '--confirm decline activated profile'
  assert_no_build_dirs
done

accept_output="$(
  PATH="$fake_bin:$PATH" \
    XDG_STATE_HOME="$state_dir" \
    NIX_STATE_DIR="$empty_nix_state" \
    FAKE_GEN_BUILT="$gen_new" \
    FAKE_DIFF_LOG="$diff_log" \
    FAKE_HM_LOG="$hm_log" \
    run_in_pty $'y\n' \
    bash "$UPDATE_SCRIPT" update --skip-pull --skip-submodules --skip-nix-fmt --skip-nix-flake --confirm "$repo" 2>&1
)"
grep -F -- '=== Done! ===' <<<"$accept_output" >/dev/null ||
  fail '--confirm accept did not complete the update'
[ "$(readlink -f -- "$state_dir/nix/profiles/home-manager")" = "$gen_new" ] ||
  fail '--confirm accept did not activate the new generation'
[ -z "$(git -C "$repo" status --porcelain -- flake.lock)" ] ||
  fail '--confirm accept did not commit flake.lock'
assert_no_build_dirs

printf 'Updater preview and confirm tests passed.\n'

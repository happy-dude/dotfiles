#!/usr/bin/env bash

###################################################################################################
###################################################################################################
### Update script for Happy-Dude's dotfiles repository
###
### Author: Stanley Chan
### Github: https://github.com/Happy-Dude/dotfiles.git
###
### Modes:
###     check   Validate the flake and build the selected Home Manager configuration without applying it
###     apply   Validate, build, and activate the existing lock file
###     update  Run the update workflow below, validate it, and optionally activate it (default)
###
### Update workflow:
###     1. Update the main dotfiles repository and show incoming commits
###     2. Sync / init / update configured git submodules, if any
###     3. Run `nix fmt .`
###     4. Run `nix flake update` and summarize flake input changes
###     5. Validate the flake, build the Home Manager configuration, and preview planned closure changes
###     6. Optionally prompt with `--confirm`, commit the refreshed lock, and optionally run `home-manager switch`
###     7. Report the generation changelog and repository shortlog
###
### Usage:
###     ./scripts/update.sh [check|apply|update] [options] [directory]
###
### Notes:
###     - Updates fast-forward the configured upstream with --autostash.
###       Divergent history requires manual reconciliation.
###
###     - Configured dirty submodules are NOT updated unless either:
###           1. you clean them up yourself, or
###           2. you pass --autostash-submodules
###
###     - When .gitmodules exists, set tracked branches with:
###           git submodule set-branch --branch <branch> <path>
###
###################################################################################################
###################################################################################################

set -euo pipefail

#--------------------------------------------------------------------------------------------------
# Defaults / globals
#--------------------------------------------------------------------------------------------------

UPDATE_SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

AUTO_STASH_SUBMODULES=0
CONFIRM=0
MODE=update
MODE_SET=0
SKIP_PULL=0
SKIP_SUBMODULES=0
SKIP_STATUS=0
SKIP_NIX_FMT=0
SKIP_NIX_FLAKE=0
SKIP_HOME_MANAGER=0

SHOW_CHANGES=0
case "${VERBOSE:-0}" in
1 | true | yes) VERBOSE=1 ;;
*) VERBOSE=0 ;;
esac

REPO_DIR="."
REPO_DIR_SET=0
DIRTY_SUBMODULES=()
STASHED_SUBMODULES=()

SECTION_NAME=""
SECTION_START=0
SCRIPT_START_SECS=$SECONDS
SCRIPT_START_TS="$(date '+%Y-%m-%d %I:%M:%S %p %Z')"

SECTION_LABELS=()
SECTION_RESULTS=()
SECTION_TIMES=()

UPDATE_START_GIT_HEAD=""

# Cache the resolved Home Manager target per run so build and switch use the
# same target without running `nix eval` twice. Resolved explicitly rather than
# passing `--flake .` because `home-manager` runs its lookup `nix eval` without
# `--no-update-lock-file` and silently falls back on eval errors.
RESOLVED_HOME_MANAGER_FLAKE=""

# Build-preview state shared across validation and post-activation reporting:
# - HOME_MANAGER_BUILD_DIR holds the temporary `result` GC-root symlink created
#   by `run_home_manager_build` (Home Manager 27.05-pre `doBuild` has no
#   `--out-link` flag). `main` installs an EXIT trap calling `cleanup_build_dir`;
#   callers that source this file and invoke `run_home_manager_build` directly
#   own calling `cleanup_build_dir`.
# - BUILT_HOME_MANAGER_GENERATION is the resolved store path of that `result`.
# - PREVIEWED_HOME_MANAGER_{BEFORE,GENERATION} are populated by
#   `print_closure_preview` only after `nix store diff-closures` succeeds, and
#   read by `print_generation_changelog` to avoid repeating an identical diff.
BUILT_HOME_MANAGER_GENERATION=""
HOME_MANAGER_BUILD_DIR=""
PREVIEWED_HOME_MANAGER_BEFORE=""
PREVIEWED_HOME_MANAGER_GENERATION=""

cleanup_build_dir() {
  if [ -n "$HOME_MANAGER_BUILD_DIR" ] && [ -d "$HOME_MANAGER_BUILD_DIR" ]; then
    rm -rf -- "$HOME_MANAGER_BUILD_DIR"
  fi
  HOME_MANAGER_BUILD_DIR=""
}

# Translate relative local flake paths so `home-manager build` can run inside a
# temporary directory without dropping `./result` in the checkout. Safe under
# the Nix CLI because an absolute path to a Git checkout still resolves as a
# `git+file` source (unlike `builtins.getFlake`). Checkout paths containing `#`
# or `?` are not supported here. Can be retired once `home-manager build` adds
# an `--out-link` option.
resolve_flake_uri_from_dir() {
  local uri="$1"
  local base_dir="$2"
  local rest="$uri"
  local flake_frag=""
  local flake_query=""
  local scheme=""

  case "$rest" in
  *#*)
    flake_frag="#${rest#*#}"
    rest="${rest%%#*}"
    ;;
  esac

  case "$rest" in
  *\?*)
    flake_query="?${rest#*\?}"
    rest="${rest%%\?*}"
    ;;
  esac

  case "$rest" in
  path:*)
    scheme="path:"
    rest="${rest#path:}"
    ;;
  esac

  if [ -n "$scheme" ]; then
    case "$rest" in
    /*)
      printf '%s%s%s%s\n' "$scheme" "$rest" "$flake_query" "$flake_frag"
      ;;
    .)
      printf '%s%s%s%s\n' "$scheme" "$base_dir" "$flake_query" "$flake_frag"
      ;;
    ./*)
      printf '%s%s/%s%s%s\n' \
        "$scheme" "$base_dir" "${rest#./}" "$flake_query" "$flake_frag"
      ;;
    *)
      printf '%s%s/%s%s%s\n' \
        "$scheme" "$base_dir" "$rest" "$flake_query" "$flake_frag"
      ;;
    esac
    return 0
  fi

  case "$rest" in
  .)
    printf '%s%s%s\n' "$base_dir" "$flake_query" "$flake_frag"
    ;;
  ./*)
    printf '%s/%s%s%s\n' "$base_dir" "${rest#./}" "$flake_query" "$flake_frag"
    ;;
  .. | ../*)
    printf '%s/%s%s%s\n' "$base_dir" "$rest" "$flake_query" "$flake_frag"
    ;;
  *)
    printf '%s\n' "$uri"
    ;;
  esac
}

resolve_home_manager_flake() {
  local user host candidate has_candidate

  if [ -n "${HOME_MANAGER_FLAKE:-}" ]; then
    RESOLVED_HOME_MANAGER_FLAKE="$HOME_MANAGER_FLAKE"
    return 0
  fi

  if [ -n "$RESOLVED_HOME_MANAGER_FLAKE" ]; then
    return 0
  fi

  user="$(whoami)"
  host="$(hostname -s 2>/dev/null || uname -n 2>/dev/null || true)"
  host="${host%%.*}"
  if [ -n "$host" ] && have nix; then
    candidate="${user}@${host}"
    if ! has_candidate="$(nix eval --no-update-lock-file ".#homeConfigurations" \
      --apply "x: x ? \"$candidate\"")"; then
      warn "Failed to query homeConfigurations for $candidate"
      return 1
    fi
    if [ "$has_candidate" = "true" ]; then
      RESOLVED_HOME_MANAGER_FLAKE=".#$candidate"
      return 0
    fi
  fi

  RESOLVED_HOME_MANAGER_FLAKE=".#$user"
}

#--------------------------------------------------------------------------------------------------
# Usage
#--------------------------------------------------------------------------------------------------

usage() {
  cat <<'EOF'
Usage:
  ./scripts/update.sh [update|check|apply] [options] [directory]

Modes:
  update
      Run the full update workflow, validate it, then activate it unless
      --skip-home-manager is set. This is the default mode.

  check
      Run non-mutating flake validation and build the selected Home Manager
      configuration without changing the active profile or lock file.

  apply
      Run the same validation/build as check, then activate the selected
      Home Manager configuration without updating the lock file. A dirty
      flake.lock is committed after a successful activation.

Options:

  General:
    --verbose
        Enable verbose script output, including --show-changes.

    --quiet
        Reduce script output (default).

    --show-changes
        After activation, show the committed Git diff when HEAD advanced.
        If HEAD is unchanged, show the staged diff when one exists.

    --confirm
        Prompt for confirmation ([y/N], default No) after showing the planned
        Home Manager changes and before committing flake.lock or running
        home-manager switch. Requires an interactive terminal (checked during
        argument validation) and cannot be combined with check mode.

    -h, --help
        Show this help.

  Git / dotfiles:
    --skip-pull
        Skip fetching and fast-forwarding from the configured upstream.

    --skip-submodules
        Skip submodule sync/init/check/update steps. These steps are already
        skipped when the repository has no configured submodules.

    --skip-status
        Skip `git submodule status --recursive` when submodules are configured.

    --autostash-submodules
        Automatically stash dirty submodules before updating them.
        Retain the stashes for explicit review instead of applying them.

  Nix / Home Manager:
    --skip-nix-fmt
        Skip `nix fmt .`.

    --skip-nix-flake
        Skip `nix flake update`.

    --skip-home-manager
        Skip Home Manager activation after a successful validation/build.

Environment:
  VERBOSE=1
      Enable verbose output, including --show-changes.

  VERBOSE=0
      Quiet output (default).

  HOME_MANAGER_FLAKE=...
      Flake target for home-manager. Default: .#<user>@<host> when exported, else .#<user>
EOF
}

#--------------------------------------------------------------------------------------------------
# Small helpers
#--------------------------------------------------------------------------------------------------

have() {
  command -v "$1" >/dev/null 2>&1
}

msg() {
  printf '%s\n' "$*"
}

vmsg() {
  if [ "${VERBOSE:-0}" -eq 1 ]; then
    printf '%s\n' "$*"
  fi
}

resolve_output_options() {
  if [ "$VERBOSE" -eq 1 ]; then
    SHOW_CHANGES=1
  fi
}

warn() {
  printf 'Warning: %s\n' "$*" >&2
}

# Callers here do not test a return value, so a fatal condition has to end
# the run rather than let a later step proceed on bad state.
die() {
  printf 'error: %s\n' "$*" >&2
  exit 1
}

section_start() {
  SECTION_NAME="$1"
  SECTION_START=$SECONDS
  printf -- '\n=== %s ===\n' "$SECTION_NAME"
}

section_end() {
  local result="${1:-done}"
  local elapsed
  elapsed=$((SECONDS - SECTION_START))

  SECTION_LABELS+=("$SECTION_NAME")
  SECTION_RESULTS+=("$result")
  SECTION_TIMES+=("$elapsed")

  printf -- '--- %s completed in %ss ---\n' "$SECTION_NAME" "$elapsed"
}

print_timing_summary() {
  local total
  local i

  total=$((SECONDS - SCRIPT_START_SECS))

  msg
  msg "Timing summary:"
  printf '  %-56s %-8s %7s\n' "Section" "Result" "Time"
  printf '  %-56s %-8s %7s\n' "--------------------------------------------------------" "--------" "-------"

  for i in "${!SECTION_LABELS[@]}"; do
    printf '  %-56s %-8s %6ss\n' \
      "${SECTION_LABELS[$i]}" \
      "${SECTION_RESULTS[$i]}" \
      "${SECTION_TIMES[$i]}"
  done

  printf '  %-56s %-8s %6ss\n' "Total" "-" "$total"
}

print_final_summary() {
  local end_ts="$1"
  local total_elapsed="$2"
  local done_count=0
  local skipped_count=0
  local failed_count=0
  local i

  for i in "${!SECTION_RESULTS[@]}"; do
    case "${SECTION_RESULTS[$i]}" in
    done)
      done_count=$((done_count + 1))
      ;;
    skipped)
      skipped_count=$((skipped_count + 1))
      ;;
    failed)
      failed_count=$((failed_count + 1))
      ;;
    esac
  done

  msg
  msg "Summary:"
  printf '  %-14s %s\n' "Started at:" "$SCRIPT_START_TS"
  printf '  %-14s %s\n' "Ended at:" "$end_ts"
  printf '  %-14s %ss\n' "Elapsed:" "$total_elapsed"
  printf '  %-14s %s\n' "Repository:" "$(pwd)"
  printf '  %-14s %s\n' "Sections:" "done=$done_count skipped=$skipped_count failed=$failed_count"
  printf '  %-14s %s\n' "Review:" "git status --short; git diff"

  if [ "${#STASHED_SUBMODULES[@]}" -gt 0 ]; then
    printf '  %-14s %s\n' "Auto-stashed:" "${#STASHED_SUBMODULES[@]} submodule(s)"
    for i in "${!STASHED_SUBMODULES[@]}"; do
      printf '  %-14s %s\n' "" "${STASHED_SUBMODULES[$i]}"
    done
    printf '  %-14s %s\n' "Stash review:" "git -C <submodule-path> stash list"
  fi
}

finish_successfully() {
  local end_ts
  local total_elapsed

  end_ts="$(date '+%Y-%m-%d %I:%M:%S %p %Z')"
  total_elapsed=$((SECONDS - SCRIPT_START_SECS))

  msg
  msg "=== Done! ==="

  print_final_summary "$end_ts" "$total_elapsed"
  print_timing_summary
}

abort_failed_section() {
  local result="$1"

  if [ "$result" = "failed" ]; then
    warn "Aborting before validation or activation because a required update step failed"
    exit 1
  fi
}

run_flake_validation() {
  local status=0

  section_start "Validating flake checks"

  if ! have nix; then
    warn "Cannot validate the flake (nix not found)"
    section_end "failed"
    return 127
  fi

  nix flake check --show-trace --no-update-lock-file || status=$?

  if [ "$status" -ne 0 ]; then
    warn "nix flake check failed (exit code: $status)"
    section_end "failed"
    return "$status"
  fi

  section_end "done"
}

run_home_manager_build() {
  local status=0
  local build_flake

  section_start "Building Home Manager configuration without activation"

  if ! have home-manager; then
    warn "Cannot build the Home Manager configuration (home-manager not found)"
    section_end "failed"
    return 127
  fi

  resolve_home_manager_flake || {
    section_end "failed"
    return 1
  }

  cleanup_build_dir
  BUILT_HOME_MANAGER_GENERATION=""
  # `run_validation` is invoked inside `|| exit $?`, which suppresses `set -e`
  # here; check `mktemp` and `cd` explicitly so a build can never fall through
  # into the repository and drop `./result` there.
  if ! HOME_MANAGER_BUILD_DIR="$(
    mktemp -d "${TMPDIR:-/tmp}/dotfiles-hm-build.XXXXXX"
  )" || [ -z "$HOME_MANAGER_BUILD_DIR" ] || [ ! -d "$HOME_MANAGER_BUILD_DIR" ]; then
    HOME_MANAGER_BUILD_DIR=""
    warn "Cannot create temporary directory for Home Manager build"
    section_end "failed"
    return 1
  fi
  build_flake="$(
    resolve_flake_uri_from_dir "$RESOLVED_HOME_MANAGER_FLAKE" "$PWD"
  )"

  (
    cd -- "$HOME_MANAGER_BUILD_DIR" || exit 1
    home-manager build \
      --flake "$build_flake" \
      --show-trace \
      --no-update-lock-file
  ) || status=$?

  if [ "$status" -ne 0 ]; then
    cleanup_build_dir
    warn "home-manager build failed (exit code: $status)"
    section_end "failed"
    return "$status"
  fi

  if [ -L "$HOME_MANAGER_BUILD_DIR/result" ]; then
    BUILT_HOME_MANAGER_GENERATION="$(
      readlink -f -- "$HOME_MANAGER_BUILD_DIR/result" || true
    )"
  fi
  if [ -z "$BUILT_HOME_MANAGER_GENERATION" ]; then
    warn "home-manager build produced no result link; skipping closure preview"
  fi

  section_end "done"
}

print_pulled_commits() {
  local git_before="$1"
  local git_after="$2"
  local commits=""

  git_head_advanced "$git_before" "$git_after" || return 0
  if ! commits="$(
    git log --format='  %h %s' "${git_before}..${git_after}" 2>/dev/null
  )"; then
    warn "Could not list incoming commits"
    return 0
  fi
  if [ -n "$commits" ]; then
    msg "Incoming commits:"
    printf '%s\n' "$commits"
  fi
}

# Summarize flake.lock input changes relative to base_rev (normally the commit
# at run start, so both pulled and freshly fetched lock updates are covered).
# Informational: silently skipped if flake.lock is absent on either side, and
# warns without failing if the diff or lock parser fails.
print_flake_lock_changes() {
  local base_rev="$1"
  local always_announce="${2:-0}"
  local diff_status=0
  local diff_output=""

  [ -f flake.lock ] || return 0
  git cat-file -e "${base_rev}:flake.lock" 2>/dev/null || return 0

  git diff --quiet "$base_rev" -- flake.lock 2>/dev/null || diff_status=$?
  if [ "$diff_status" -eq 0 ]; then
    if [ "$always_announce" -eq 1 ]; then
      section_start "Flake input changes"
      msg "No flake input changes."
      section_end "skipped"
    fi
    return 0
  fi
  if [ "$diff_status" -gt 1 ]; then
    warn "Could not inspect flake.lock changes against $base_rev"
    return 0
  fi

  section_start "Flake input changes"
  if ! have python3 || [ ! -f "$UPDATE_SCRIPT_DIR/flake_lock_diff.py" ]; then
    warn "Cannot summarize flake.lock changes (python3 or flake_lock_diff.py missing)"
    section_end "skipped"
    return 0
  fi

  if ! diff_output="$(
    git show "${base_rev}:flake.lock" 2>/dev/null |
      python3 "$UPDATE_SCRIPT_DIR/flake_lock_diff.py" - flake.lock
  )"; then
    warn "Could not compare flake.lock input changes"
    section_end "skipped"
    return 0
  fi

  if [ -n "$diff_output" ]; then
    printf '%s\n' "$diff_output"
    section_end "done"
  else
    msg "No logical flake input changes."
    section_end "skipped"
  fi
}

print_closure_preview() {
  local generation_before="$1"
  local generation_built="$2"

  PREVIEWED_HOME_MANAGER_BEFORE=""
  PREVIEWED_HOME_MANAGER_GENERATION=""

  [ -n "$generation_built" ] || return 0

  section_start "Planned Home Manager changes"

  if [ -z "$generation_before" ]; then
    printf 'Current: (none)\n'
    printf 'Built:   %s\n' "$generation_built"
    msg "No active Home Manager generation to compare against."
    section_end "skipped"
    return 0
  fi

  if [ "$generation_before" = "$generation_built" ]; then
    msg "Home Manager generation is unchanged: $generation_built"
    section_end "skipped"
    return 0
  fi

  printf 'Current: %s\n' "$generation_before"
  printf 'Built:   %s\n' "$generation_built"
  msg
  msg "Planned Nix closure changes:"
  if have nix; then
    if nix store diff-closures "$generation_before" "$generation_built"; then
      PREVIEWED_HOME_MANAGER_BEFORE="$generation_before"
      PREVIEWED_HOME_MANAGER_GENERATION="$generation_built"
    else
      warn "Could not compare the planned Home Manager generation closures"
    fi
  else
    warn "Cannot compare Home Manager generations (nix not found)"
  fi

  section_end "done"
}

confirm_apply() {
  local prompt="$1"
  local reply=""

  [ "$CONFIRM" -eq 1 ] || return 0

  if [ ! -t 0 ] || [ ! -t 2 ]; then
    die "cannot prompt for --confirm without an interactive terminal"
  fi

  printf '\n%s [y/N] ' "$prompt" >&2
  if ! IFS= read -r reply; then
    reply=""
  fi

  case "$reply" in
  [yY] | [yY][eE][sS])
    return 0
    ;;
  *)
    warn "Aborted before committing flake.lock or activating Home Manager."
    if [ -n "$(git status --porcelain -- flake.lock 2>/dev/null || true)" ]; then
      msg "Uncommitted flake.lock changes remain (inspect with 'git diff -- flake.lock' / 'git diff --cached -- flake.lock', or run './scripts/update.sh apply' to activate later)."
    fi
    return 1
    ;;
  esac
}

run_validation() {
  local generation_before

  run_flake_validation || return
  run_home_manager_build || return
  generation_before="$(current_home_manager_generation || true)"
  print_closure_preview "$generation_before" "$BUILT_HOME_MANAGER_GENERATION"
}

# After a validated update, the refreshed lock is the update's deliverable;
# leaving it uncommitted strands it in the working tree. Bookkeeping failure
# must not undo a validated run, so this only warns. Commits flake.lock alone,
# even when the tree carries unrelated changes.
readonly LOCK_COMMIT_SUBJECT="nix: update flake.lock"

# A path-limited commit reads the working file and replaces the staged blob;
# a pull's autostash can likewise restore the working file without its index.
lock_status_for_update() {
  local status entry
  entry=$(git -C "$1" ls-files -v -- flake.lock) || return 1
  if [[ $entry == [a-zS]' '* ]]; then
    warn "flake.lock has an assume-unchanged or skip-worktree index entry; inspect its staged and working versions"
    return 1
  fi
  status=$(git -C "$1" status --porcelain=v1 --untracked-files=all -- flake.lock) || {
    warn "cannot inspect the flake.lock index and worktree"
    return 1
  }
  case $status in
  '' | '?? flake.lock' | ' '[MDTA]' flake.lock' | [MDTA]'  flake.lock')
    printf '%s' "$status"
    ;;
  *)
    warn "flake.lock has separate staged and unstaged or unresolved changes; leaving the index and working lock alone"
    return 1
    ;;
  esac
}

# Amend a matching tip lock commit only when no remote-tracking branch and
# no other local branch contains it. The exact subject identifies lock
# updates, including hand-made or re-authored commits with that subject.
commit_flake_lock() {
  local target="$1"

  have git || {
    warn "Cannot commit flake.lock (git not found)"
    return 0
  }

  local lock_status
  lock_status=$(lock_status_for_update "$target") || return 0
  [[ -n $lock_status ]] || return 0

  # Remote-tracking refs are local evidence, not a query of the server. Stale
  # refs can miss a published commit, so this is not proof it was never pushed.
  local foldable=0
  if [ "$(git -C "$target" log -1 --format=%s 2>/dev/null || printf '')" \
    = "$LOCK_COMMIT_SUBJECT" ] && git -C "$target" symbolic-ref -q HEAD \
      >/dev/null; then
    local published_refs local_refs
    local publish_status=0
    local local_status=0
    published_refs="$(
      git -C "$target" branch -r --contains HEAD 2>/dev/null
    )" || publish_status=$?
    local_refs="$(
      git -C "$target" branch --format='%(refname)' --contains HEAD 2>/dev/null
    )" || local_status=$?
    # Other local branches would retain the old lock update after an amend;
    # keep that shared commit intact and make a fresh one instead.
    if [ "$publish_status" -ne 0 ] || [ "$local_status" -ne 0 ]; then
      warn "could not determine whether the lock commit is published; committing a fresh lock commit"
    elif [ -z "$published_refs" ] &&
      [ "$(printf '%s\n' "$local_refs" | grep -c .)" -eq 1 ]; then
      foldable=1
    fi
  fi

  if [ "$foldable" -eq 1 ]; then
    if git -C "$target" commit -q --amend --no-edit -- flake.lock; then
      printf 'Folded the refreshed flake.lock into the previous lock update.\n'
    else
      warn "flake.lock is updated but could not be amended in place; commit it manually"
    fi
    return 0
  fi

  if git -C "$target" commit -q -m "$LOCK_COMMIT_SUBJECT" -- flake.lock; then
    printf 'Committed the refreshed flake.lock as "%s".\n' "$LOCK_COMMIT_SUBJECT"
  else
    warn "flake.lock is updated but could not be committed; commit it manually"
  fi
}

current_home_manager_generation() {
  local xdg_profiles legacy_profile user_name

  xdg_profiles="${XDG_STATE_HOME:-$HOME/.local/state}/nix/profiles"
  if [ -d "$xdg_profiles" ]; then
    [ -L "$xdg_profiles/home-manager" ] || return 1
    readlink -f -- "$xdg_profiles/home-manager"
    return
  fi

  user_name="${USER:-$(whoami 2>/dev/null || true)}"
  [ -n "$user_name" ] || return 1
  legacy_profile="${NIX_STATE_DIR:-/nix/var/nix}/profiles/per-user/$user_name/home-manager"
  [ -L "$legacy_profile" ] || return 1
  readlink -f -- "$legacy_profile"
}

# True when before and after are two different commits, so before..after is
# a range worth reporting.
git_head_advanced() {
  [ -n "$1" ] && [ -n "$2" ] && [ "$1" != "$2" ] &&
    git cat-file -e "${1}^{commit}" 2>/dev/null &&
    git cat-file -e "${2}^{commit}" 2>/dev/null
}

print_git_changes() {
  local git_before="$1"
  local git_after="$2"
  local show_changes="$3"

  [ "$show_changes" -eq 1 ] || return 1

  if git_head_advanced "$git_before" "$git_after"; then
    msg
    msg "Committed Git changes:"
    git --no-pager diff --no-ext-diff "${git_before}..${git_after}" --
    return 0
  fi

  local staged_status=0
  git diff --cached --quiet -- || staged_status=$?
  if [ "$staged_status" -gt 1 ]; then
    warn "could not inspect staged changes"
  elif [ "$staged_status" -eq 1 ]; then
    msg
    msg "Staged Git changes:"
    git --no-pager diff --cached --no-ext-diff --
    return 0
  fi

  msg
  msg "No committed or staged Git changes to show."
  return 1
}

print_generation_changelog() {
  local generation_before="$1"
  local generation_after="$2"
  local git_before="$3"
  local git_after="$4"
  local show_changes="$5"
  local shortlog=""
  local reported=0

  section_start "Home Manager generation changelog"

  if [ -n "$generation_before" ] &&
    [ -n "$generation_after" ] &&
    [ "$generation_before" != "$generation_after" ]; then
    printf 'Previous: %s\n' "$generation_before"
    printf 'Current:  %s\n' "$generation_after"
    # Skip repeating `nix store diff-closures` when `print_closure_preview`
    # already succeeded for the exact same (before, after) generation pair.
    if [ "$generation_before" = "$PREVIEWED_HOME_MANAGER_BEFORE" ] &&
      [ "$generation_after" = "$PREVIEWED_HOME_MANAGER_GENERATION" ]; then
      msg "Nix closure changes: (matches planned preview above)"
    else
      msg
      msg "Nix closure changes:"
      if have nix; then
        if ! nix store diff-closures "$generation_before" "$generation_after"; then
          warn "Could not compare the Home Manager generation closures"
        fi
      else
        warn "Cannot compare Home Manager generations (nix not found)"
      fi
    fi
    reported=1
  elif [ -n "$generation_before" ] &&
    [ "$generation_before" = "$generation_after" ]; then
    msg "Home Manager generation is unchanged: $generation_after"
  else
    warn "Could not resolve both Home Manager generation paths"
  fi

  if git_head_advanced "$git_before" "$git_after"; then
    if shortlog="$(
      git shortlog --format='%h %s' --no-merges \
        "${git_before}..${git_after}"
    )" && [ -n "$shortlog" ]; then
      msg
      msg "Repository shortlog:"
      printf '%s\n' "$shortlog"
      reported=1
    fi
  fi

  if print_git_changes "$git_before" "$git_after" "$show_changes"; then
    reported=1
  fi

  if [ "$reported" -eq 1 ]; then
    section_end "done"
  else
    section_end "skipped"
  fi
}

run_home_manager_switch() {
  local status=0
  local generation_before
  local generation_after
  local git_after

  generation_before="$(current_home_manager_generation || true)"

  section_start "Running home-manager switch"

  if ! have home-manager; then
    warn "Cannot activate the Home Manager configuration (home-manager not found)"
    section_end "failed"
    return 127
  fi

  resolve_home_manager_flake || {
    section_end "failed"
    return 1
  }
  home-manager switch \
    --flake "$RESOLVED_HOME_MANAGER_FLAKE" \
    --show-trace \
    --no-update-lock-file || status=$?

  if [ "$status" -ne 0 ]; then
    warn "home-manager switch failed (exit code: $status)"
    section_end "failed"
    return "$status"
  fi

  section_end "done"

  if [ "$MODE" = apply ]; then
    commit_flake_lock "$PWD"
  fi

  generation_after="$(current_home_manager_generation || true)"
  git_after="$(git rev-parse --verify HEAD 2>/dev/null || true)"
  print_generation_changelog \
    "$generation_before" \
    "$generation_after" \
    "$UPDATE_START_GIT_HEAD" \
    "$git_after" \
    "$SHOW_CHANGES"
}

#--------------------------------------------------------------------------------------------------
# Git / submodule helpers
#--------------------------------------------------------------------------------------------------

# The main branch tracks no .gitmodules, and the submodule stages are
# retained deliberately: the script accepts any repository directory, and the
# stages are skipped when no submodule is configured.
has_configured_submodules() {
  [ -f .gitmodules ] &&
    git config -f .gitmodules --get-regexp '^submodule\..*\.path$' >/dev/null 2>&1
}

# `git diff --quiet` exits 0 when there is no difference, 1 when there is one,
# and 2 or more when the comparison itself failed. The functions below keep
# those apart deliberately: collapsing them into `if ! git diff --quiet` would
# report a failed comparison as a dirty tree, or a broken repository as a clean
# one, and both mislead the stash guard that decides whether to move a user's
# uncommitted work.
is_submodule_dirty() {
  local path="$1"
  local status
  local untracked

  if git -C "$path" diff --quiet --ignore-submodules=all --; then
    :
  else
    status=$?
    [ "$status" -eq 1 ] && return 0
    return "$status"
  fi

  if git -C "$path" diff --cached --quiet --; then
    :
  else
    status=$?
    [ "$status" -eq 1 ] && return 0
    return "$status"
  fi

  if ! untracked="$(git -C "$path" ls-files --others --exclude-standard)"; then
    return 2
  fi

  [ -n "$untracked" ]
}

collect_dirty_submodules() {
  local path
  local paths
  local status

  DIRTY_SUBMODULES=()

  # shellcheck disable=SC2016 # Expanded by git submodule foreach's shell.
  if ! paths="$(git submodule foreach --quiet --recursive \
    'printf "%s\n" "$displaypath"')"; then
    warn "failed to enumerate initialized submodules"
    return 2
  fi

  while IFS= read -r path; do
    [ -n "$path" ] || continue
    if is_submodule_dirty "$path"; then
      DIRTY_SUBMODULES+=("$path")
    else
      status=$?
      if [ "$status" -ne 1 ]; then
        warn "failed to inspect submodule state: $path"
        return "$status"
      fi
    fi
  done <<<"$paths"
}

update_submodule_graph() {
  # Advance only submodules recorded by the root repository. Applying
  # --remote recursively would also move descendants away from the gitlinks
  # recorded by their direct parents.
  git submodule update --remote

  # A direct update may replace a parent's .gitmodules. Refresh nested URLs
  # before initializing and aligning the resulting descendant graph.
  git submodule sync --recursive

  # Intentionally top-level-only foreach. The inner update aligns every
  # descendant to its direct parent's gitlink and honors update=none. Do not
  # add --remote or --checkout here.
  git submodule foreach --quiet '
    git submodule update --init --recursive
  '
}

find_untracked_embedded_repositories() {
  local path="$1"
  local result_name="$2"
  local repo_root
  local record
  local candidate
  local candidate_root
  local status_file
  local -n results="$result_name"

  results=()

  if ! repo_root="$(git -C "$path" rev-parse --show-toplevel)"; then
    return 2
  fi

  if ! status_file="$(mktemp "${TMPDIR:-/tmp}/update-embedded.XXXXXX")"; then
    return 2
  fi

  if ! git -C "$path" status \
    --porcelain=v1 -z \
    --untracked-files=all \
    --ignore-submodules=all >"$status_file"; then
    rm -f -- "$status_file"
    return 2
  fi

  while IFS= read -r -d '' record; do
    [[ $record == "?? "* ]] || continue
    candidate=${record:3}
    candidate=${candidate%/}
    [ -d "$path/$candidate" ] || continue

    candidate_root="$(
      git -C "$path/$candidate" rev-parse --show-toplevel 2>/dev/null || true
    )"
    if [ -n "$candidate_root" ] && [ "$candidate_root" != "$repo_root" ]; then
      results+=("$candidate")
    fi
  done <"$status_file"

  rm -f -- "$status_file"
}

stash_has_expected_graph() {
  local path="$1"
  local stash="$2"
  local expected_head="$3"
  local parents
  local head_parent
  local index_parent
  local untracked_parent
  local extra_parent
  local index_parents
  local untracked_parents

  if ! parents="$(git -C "$path" show -s --format=%P "$stash")"; then
    return 2
  fi

  IFS=' ' read -r \
    head_parent index_parent untracked_parent extra_parent <<<"$parents"

  if [ -z "$head_parent" ] ||
    [ -z "$index_parent" ] ||
    [ -z "$untracked_parent" ] ||
    [ -n "$extra_parent" ] ||
    [ "$head_parent" != "$expected_head" ]; then
    return 1
  fi

  if ! index_parents="$(
    git -C "$path" show -s --format=%P "$index_parent"
  )"; then
    return 2
  fi
  [ "$index_parents" = "$expected_head" ] || return 1

  if ! untracked_parents="$(
    git -C "$path" show -s --format=%P "$untracked_parent"
  )"; then
    return 2
  fi
  [ -z "$untracked_parents" ] || return 1
}

# Exit codes here mean the same as in is_submodule_dirty above.
stash_contains_changes() {
  local path="$1"
  local stash="$2"
  local status
  local untracked

  if git -C "$path" diff --quiet "${stash}^1" "${stash}^2" --; then
    :
  else
    status=$?
    [ "$status" -eq 1 ] && return 0
    return "$status"
  fi

  if git -C "$path" diff --quiet "${stash}^2" "$stash" --; then
    :
  else
    status=$?
    [ "$status" -eq 1 ] && return 0
    return "$status"
  fi

  if ! untracked="$(
    git -C "$path" ls-tree -r --name-only "${stash}^3"
  )"; then
    return 2
  fi
  [ -n "$untracked" ] && return 0

  return 1
}

stash_dirty_submodules() {
  local path
  local expected_head
  local stash_before
  local stash_after
  local stash_status
  local status
  local candidate
  local -a embedded_repositories

  for path in "$@"; do
    [ -n "$path" ] || continue

    if is_submodule_dirty "$path"; then
      :
    else
      status=$?
      [ "$status" -eq 1 ] && continue
      die "failed to inspect submodule before auto-stashing: $path"
    fi

    if ! find_untracked_embedded_repositories \
      "$path" embedded_repositories; then
      die "failed to inspect embedded repositories in: $path"
    fi

    if [ "${#embedded_repositories[@]}" -gt 0 ]; then
      warn "cannot auto-stash untracked embedded Git repositories in: $path"
      for candidate in "${embedded_repositories[@]}"; do
        printf '  - %s/%s\n' "$path" "$candidate" >&2
      done
      die "move, remove, ignore, or register the embedded repositories before updating"
    fi

    if ! expected_head="$(git -C "$path" rev-parse --verify HEAD)"; then
      die "failed to resolve submodule HEAD before auto-stashing: $path"
    fi
    stash_before="$(git -C "$path" rev-parse --verify -q refs/stash || true)"

    msg "Stashing dirty submodule: $path"
    if git -C "$path" stash push -u -m "update.sh auto-stash"; then
      stash_status=0
    else
      stash_status=$?
    fi
    stash_after="$(git -C "$path" rev-parse --verify -q refs/stash || true)"

    if [ "$stash_status" -ne 0 ]; then
      if [ -n "$stash_after" ] && [ "$stash_after" != "$stash_before" ]; then
        warn "retained stash created before failure: $stash_after ($path)"
      fi
      die "git stash push failed for: $path (exit code: $stash_status)"
    fi

    if [ -z "$stash_after" ] || [ "$stash_after" = "$stash_before" ]; then
      die "Git reported success but did not create a stash for: $path"
    fi

    if stash_has_expected_graph "$path" "$stash_after" "$expected_head"; then
      :
    else
      status=$?
      warn "retained auto-stash for review: $stash_after ($path)"
      if [ "$status" -eq 1 ]; then
        die "new auto-stash has an unexpected graph: $path"
      fi
      die "could not inspect new auto-stash graph: $path"
    fi

    if stash_contains_changes "$path" "$stash_after"; then
      :
    else
      status=$?
      warn "retained auto-stash for review: $stash_after ($path)"
      if [ "$status" -eq 1 ]; then
        die "new auto-stash has no verified payload: $path"
      fi
      die "could not inspect new auto-stash payload: $path"
    fi

    if is_submodule_dirty "$path"; then
      warn "auto-stash did not leave the submodule clean: $path"
      git -C "$path" --no-pager status --short --untracked-files=all >&2
      die "resolve the remaining submodule state before updating"
    else
      status=$?
      if [ "$status" -ne 1 ]; then
        die "failed to verify submodule state after auto-stashing: $path"
      fi
    fi

    STASHED_SUBMODULES+=("$path")
  done
}

# Everything below runs only when this file is executed. The test suites
# source it to exercise the functions above without performing an update.
main() {
  local section_result status unmerged repo_top branch_ref remote remote_ref fetched pulled_head
  trap cleanup_build_dir EXIT

  # Argument parsing
  #--------------------------------------------------------------------------------------------------

  while [ $# -gt 0 ]; do
    case "$1" in
    check | apply | update)
      if [ "$MODE_SET" -eq 1 ]; then
        die "multiple modes specified: $MODE and $1"
      fi
      MODE="$1"
      MODE_SET=1
      ;;
    --verbose)
      VERBOSE=1
      ;;
    --quiet)
      VERBOSE=0
      ;;
    --show-changes)
      SHOW_CHANGES=1
      ;;
    --confirm)
      CONFIRM=1
      ;;
    -h | --help)
      usage
      exit 0
      ;;
    --skip-pull)
      SKIP_PULL=1
      ;;
    --skip-submodules)
      SKIP_SUBMODULES=1
      ;;
    --skip-status)
      SKIP_STATUS=1
      ;;
    --autostash-submodules)
      AUTO_STASH_SUBMODULES=1
      ;;
    --skip-nix-fmt)
      SKIP_NIX_FMT=1
      ;;
    --skip-nix-flake)
      SKIP_NIX_FLAKE=1
      ;;
    --skip-home-manager)
      SKIP_HOME_MANAGER=1
      ;;
    -*)
      die "unknown option: $1"
      ;;
    *)
      if [ "$REPO_DIR_SET" -eq 1 ]; then
        die "multiple repository directories specified: $REPO_DIR and $1"
      fi
      REPO_DIR="$1"
      REPO_DIR_SET=1
      ;;
    esac
    shift
  done

  resolve_output_options

  if [ "$MODE" = "apply" ] && [ "$SKIP_HOME_MANAGER" -eq 1 ]; then
    die "apply mode cannot be combined with --skip-home-manager; use check mode instead"
  fi

  if [ "$MODE" = "check" ] && [ "$CONFIRM" -eq 1 ]; then
    die "check mode cannot be combined with --confirm; check never mutates the lock or active profile"
  fi

  if [ "$CONFIRM" -eq 1 ] && { [ ! -t 0 ] || [ ! -t 2 ]; }; then
    die "cannot prompt for --confirm without an interactive terminal"
  fi

  # Basic checks
  #--------------------------------------------------------------------------------------------------

  cd "$REPO_DIR"

  if ! have git; then
    die "git not found in PATH"
  fi

  if ! repo_top="$(git rev-parse --show-toplevel 2>/dev/null)"; then
    die "not a git repository"
  fi
  # Submodule detection and the lock commit use top-level paths.
  cd "$repo_top"

  UPDATE_START_GIT_HEAD="$(git rev-parse --verify HEAD)"

  msg "=== Dotfiles $MODE ==="
  msg "Started at: $SCRIPT_START_TS"

  case "$MODE" in
  check)
    print_flake_lock_changes "$UPDATE_START_GIT_HEAD" 0
    run_validation || exit $?
    finish_successfully
    exit 0
    ;;
  apply)
    print_flake_lock_changes "$UPDATE_START_GIT_HEAD" 0
    run_validation || exit $?
    confirm_apply "Activate the validated Home Manager configuration?" || exit 1
    run_home_manager_switch || exit $?
    finish_successfully
    exit 0
    ;;
  update)
    ;;
  *)
    die "internal error: unsupported mode $MODE"
    ;;
  esac

  #--------------------------------------------------------------------------------------------------
  # 1. Updating the main dotfiles repository
  #--------------------------------------------------------------------------------------------------

  if [ "$SKIP_PULL" -eq 0 ]; then
    section_start "Pulling latest changes for main repo"
    if git rev-parse --abbrev-ref --symbolic-full-name '@{u}' >/dev/null 2>&1; then
      lock_status_for_update "$PWD" >/dev/null ||
        die "not pulling with a separately staged or unreadable lock; inspect flake.lock before updating"
      vmsg "Dirty top-level worktree is allowed here via --autostash."
      # Rebase's patch equivalence ignores even whitespace in string literals.
      # Fetch the configured source but never rewrite divergent local history.
      branch_ref=$(git symbolic-ref HEAD)
      remote=$(git for-each-ref --format='%(upstream:remotename)' "$branch_ref")
      remote_ref=$(git for-each-ref --format='%(upstream:remoteref)' "$branch_ref")
      git fetch --no-prune --no-tags -- "$remote" "$remote_ref"
      fetched=$(git rev-parse --verify 'FETCH_HEAD^{commit}')
      if ! git merge-base --is-ancestor HEAD "$fetched" &&
        ! git merge-base --is-ancestor "$fetched" HEAD; then
        die "local history diverges from the fetched upstream; reconcile it manually before updating"
      fi
      git merge --ff-only --no-overwrite-ignore --autostash "$fetched"
      # Git still exits 0 when it cannot restore the autostash; the conflict
      # is left in the index and the stash is kept.
      unmerged="$(git ls-files --unmerged)" ||
        die "unable to read the index after pulling"
      if [ -n "$unmerged" ]; then
        section_end "failed"
        die "the autostash could not be restored; resolve the conflicts, then drop the stash"
      fi
      pulled_head="$(git rev-parse --verify HEAD 2>/dev/null || true)"
      print_pulled_commits "$UPDATE_START_GIT_HEAD" "$pulled_head"
      section_end "done"
    else
      warn "No upstream tracking branch configured; skipping pull (use --skip-pull to suppress this warning)"
      section_end "skipped"
    fi
  else
    section_start "Skipping main repo pull (--skip-pull)"
    section_end "skipped"
  fi

  #--------------------------------------------------------------------------------------------------
  # 2. Sync / init / update git submodules
  #--------------------------------------------------------------------------------------------------

  if ! has_configured_submodules; then
    section_start "Skipping submodule operations (none configured)"
    section_end "skipped"
  elif [ "$SKIP_SUBMODULES" -eq 0 ]; then
    section_start "Syncing submodule URLs"
    git submodule sync --recursive
    section_end "done"

    section_start "Initializing submodules"
    git submodule update --init --recursive
    section_end "done"

    section_start "Checking submodules for local changes"

    if ! collect_dirty_submodules; then
      die "failed to collect dirty submodules"
    fi

    if [ "${#DIRTY_SUBMODULES[@]}" -gt 0 ]; then
      if [ "$AUTO_STASH_SUBMODULES" -eq 1 ]; then
        msg "Dirty submodules detected; auto-stashing them now..."
        stash_dirty_submodules "${DIRTY_SUBMODULES[@]}"
      else
        warn "dirty submodules detected:"
        for path in "${DIRTY_SUBMODULES[@]}"; do
          printf '  - %s\n' "$path" >&2
        done
        printf '\n' >&2
        warn "top-level repo pull is allowed when dirty"
        warn "but dirty submodules must be committed, stashed, or reset first"
        warn "rerun with: --autostash-submodules"
        exit 1
      fi
    else
      vmsg "No dirty submodules found."
    fi

    section_end "done"

    section_start "Updating direct submodules and pinning descendants"
    update_submodule_graph
    section_end "done"
  else
    section_start "Skipping submodule operations (--skip-submodules)"
    section_end "skipped"
  fi

  if has_configured_submodules; then
    if [ "$SKIP_STATUS" -eq 1 ]; then
      section_start "Skipping submodule status (--skip-status)"
      section_end "skipped"
    else
      section_start "Submodule status"
      git submodule status --recursive
      section_end "done"
    fi
  fi

  #--------------------------------------------------------------------------------------------------
  # 3. Run `nix fmt .`
  #--------------------------------------------------------------------------------------------------

  # Without a pull, the formatter or flake update can be the first command
  # that overwrites the working side of a separately staged lock.
  if [ "$SKIP_NIX_FLAKE" -eq 0 ]; then
    lock_status_for_update "$PWD" >/dev/null ||
      die "not rewriting a separately staged or unreadable lock; inspect flake.lock before updating"
  fi

  if [ "$SKIP_NIX_FMT" -eq 1 ]; then
    section_start "Skipping nix fmt (--skip-nix-fmt)"
    section_end "skipped"
  else
    section_start "Formatting flake with nix fmt"

    section_result="done"
    if have nix; then
      status=0
      # `nix fmt` evaluates the flake, and Nix writes flake.lock when the lock
      # disagrees with flake.nix. Before the `nix flake update` below that is
      # harmless, because that step rewrites the lock on purpose. With
      # --skip-nix-flake the inputs are promised to stay locked, so the
      # formatter must fail on such a lock instead of rewriting it.
      if [ "$SKIP_NIX_FLAKE" -eq 1 ]; then
        nix fmt --no-update-lock-file . || status=$?
      else
        nix fmt . || status=$?
      fi

      if [ "$status" -ne 0 ]; then
        warn "nix fmt failed (exit code: $status)"
        section_result="failed"
      fi
    else
      warn "Cannot format the flake (nix not found)"
      section_result="failed"
    fi

    section_end "$section_result"
    abort_failed_section "$section_result"
  fi

  #--------------------------------------------------------------------------------------------------
  # 4. Run `nix flake update`
  #--------------------------------------------------------------------------------------------------

  if [ "$SKIP_NIX_FLAKE" -eq 1 ]; then
    section_start "Skipping nix flake update (--skip-nix-flake)"
    section_end "skipped"
  else
    section_start "Updating flake inputs"

    section_result="done"
    if have nix; then
      status=0
      nix flake update || status=$?

      if [ "$status" -ne 0 ]; then
        warn "nix flake update failed (exit code: $status)"
        section_result="failed"
      fi
    else
      warn "Cannot update flake inputs (nix not found)"
      section_result="failed"
    fi

    section_end "$section_result"
    abort_failed_section "$section_result"
  fi

  if [ "$SKIP_NIX_FLAKE" -eq 0 ]; then
    print_flake_lock_changes "$UPDATE_START_GIT_HEAD" 1
  else
    print_flake_lock_changes "$UPDATE_START_GIT_HEAD" 0
  fi

  #--------------------------------------------------------------------------------------------------
  # 5. Validate the result without changing the active profile
  #--------------------------------------------------------------------------------------------------

  run_validation || exit $?

  if [ "$SKIP_HOME_MANAGER" -eq 1 ]; then
    confirm_apply "Commit any refreshed flake.lock without activating?" || exit 1
  else
    confirm_apply "Commit any refreshed flake.lock and activate Home Manager?" || exit 1
  fi

  # The refreshed lock is part of the validated result; commit it even when
  # activation is deferred with --skip-home-manager.
  commit_flake_lock "$PWD"

  #--------------------------------------------------------------------------------------------------
  # 6. Optionally activate the validated configuration
  #--------------------------------------------------------------------------------------------------

  if [ "$SKIP_HOME_MANAGER" -eq 1 ]; then
    section_start "Skipping home-manager switch (--skip-home-manager)"
    section_end "skipped"
  else
    run_home_manager_switch || exit $?
  fi

  #--------------------------------------------------------------------------------------------------
  # 7. Final summary
  #--------------------------------------------------------------------------------------------------

  finish_successfully
}

if [ "${BASH_SOURCE[0]}" = "$0" ]; then
  main "$@"
fi

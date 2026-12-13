#!/usr/bin/env bash
set -euo pipefail

# shellcheck source-path=SCRIPTDIR
# shellcheck source=lib/report.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib/report.sh"
# shellcheck source-path=SCRIPTDIR
# shellcheck source=lib/git-worktree.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib/git-worktree.sh"
IFS=$'\n\t'

repo_root=$(git rev-parse --show-toplevel)
readonly repo_root

# Refresh origin/main whatever the caller's fetch.prune is: under that setting
# the short refspec main:refs/remotes/origin/main deletes origin/main, so keep
# the source fully qualified and pruning off.
readonly -a origin_main_fetch=(
  fetch --no-prune origin refs/heads/main:refs/remotes/origin/main
)

# The placeholder identity of a portable worktree, as key and value pairs. It
# lives in the worktree's own configuration, which git worktree remove and
# git worktree prune delete, so a branch attached to a new worktree needs it
# set again.
readonly -a portable_worktree_config=(
  user.name "Portable Dotfiles"
  user.email "portable@localhost"
  commit.gpgsign false
  tag.gpgsign false
)

usage() {
  cat <<'EOF'
Usage:
  portable-series.sh start <name> [worktree]
  portable-series.sh export <name> [output-directory]
  portable-series.sh clean <name>

start creates replay/<name> in an isolated worktree rooted at origin/main,
by default ${XDG_STATE_HOME:-~/.local/state}/dotfiles/portable/<name>.
export validates that branch and writes patch artifacts without pushing.
clean removes the worktree and branch of a series whose commits are all
represented in origin/main.
EOF
}

validate_name() {
  [[ $1 =~ ^[a-z0-9][a-z0-9._-]*$ ]] ||
    die "invalid series name: $1"
}

reject_merge_commits() {
  local worktree=$1
  local base=$2
  local merge_commits

  merge_commits=$(
    git -C "$worktree" rev-list --min-parents=2 "$base..HEAD"
  ) || return 1
  [[ -z $merge_commits ]] ||
    { die "portable history contains merge commits" || return 1; }
}

validate_forbidden_pattern() {
  local pattern=$1
  local status

  [[ -n $pattern ]] || return 0
  if grep -Eq -- "$pattern" /dev/null; then
    return 0
  else
    status=$?
  fi
  ((status == 1)) || die "invalid portable forbidden-content pattern"
}

# Combine the optional machine-local pattern file and PORTABLE_FORBIDDEN_PATTERN
# as newline-separated extended regular expressions so grep evaluates each line
# independently without shifting back-reference numbering, and so a
# per-invocation variable can tighten the machine policy without bypassing it.
# Follow the XDG Base Directory specification by ignoring relative
# XDG_CONFIG_HOME values.
resolve_forbidden_pattern() {
  local config_home="$HOME/.config"
  local pattern_file
  local file_pattern=""
  local env_pattern=${PORTABLE_FORBIDDEN_PATTERN:-}
  local line
  local combined=""

  if [[ ${XDG_CONFIG_HOME:-} == /* ]]; then
    config_home=$XDG_CONFIG_HOME
  fi
  pattern_file="$config_home/dotfiles/portable-forbidden-pattern"
  if [[ -e $pattern_file || -L $pattern_file ]]; then
    if [[ ! -f $pattern_file || ! -r $pattern_file ]]; then
      die "unreadable portable forbidden-content pattern file: $pattern_file"
      return 1
    fi
    while IFS= read -r line || [[ -n $line ]]; do
      line=${line%$'\r'}
      [[ $line =~ ^[[:space:]]*(#|$) ]] && continue
      validate_forbidden_pattern "$line" || return 1
      if [[ -n $file_pattern ]]; then
        file_pattern+=$'\n'"$line"
      else
        file_pattern=$line
      fi
    done <"$pattern_file"
    if [[ -z $file_pattern ]]; then
      die "empty portable forbidden-content pattern file: $pattern_file"
      return 1
    fi
  fi
  if [[ -n $env_pattern ]]; then
    validate_forbidden_pattern "$env_pattern" || return 1
  fi
  if [[ -n $file_pattern && -n $env_pattern ]]; then
    combined="$file_pattern"$'\n'"$env_pattern"
  elif [[ -n $file_pattern ]]; then
    combined=$file_pattern
  else
    combined=$env_pattern
  fi
  validate_forbidden_pattern "$combined" || return 1
  printf '%s\n' "$combined"
}

scan_forbidden_content() {
  local pattern=$1
  local category=$2
  local input_path=$3
  local matches
  local status

  [[ -n $pattern ]] || return 0
  if matches=$(grep -Ein -- "$pattern" "$input_path" | cut -d: -f 1); then
    printf 'error: forbidden content found in %s at line(s): %s\n' \
      "$category" "$(printf '%s\n' "$matches" | paste -sd, -)" >&2
    return 1
  else
    status=$?
  fi
  if ((status != 1)); then
    die "failed to scan portable $category"
  fi
}

# Print a commit message read from stdin without its Assisted-by: trailers.
# Each interpret-trailers pass removes only the trailer nearest the end, so
# repeat until a pass changes nothing.
strip_attribution_trailers() {
  local message
  local stripped

  message=$(cat) || return 1
  while :; do
    stripped=$(
      git interpret-trailers \
        --if-exists replace \
        --if-missing doNothing \
        --trim-empty \
        --trailer 'Assisted-by:' <<<"$message"
    ) || return 1
    [[ $stripped != "$message" ]] || break
    message=$stripped
  done
  printf '%s\n' "$message"
}

write_scan_inputs() {
  local worktree=$1
  local base=$2
  local metadata_path=$3
  local content_path=$4
  local commits
  local commit
  local raw_message
  local stripped_message

  : >"$metadata_path" || return 1
  commits=$(git -C "$worktree" rev-list --reverse "$base..HEAD") || return 1
  while IFS= read -r commit; do
    [[ -n $commit ]] || continue
    raw_message=$(git -C "$worktree" show -s --format=%B "$commit") || return 1
    stripped_message=$(strip_attribution_trailers <<<"$raw_message") || return 1
    printf '%s\n\n' "$stripped_message" >>"$metadata_path" || return 1
  done <<<"$commits"
  git -C "$worktree" diff --binary --full-index --unified=0 \
    "$base..HEAD" >"$content_path" || return 1
}

scan_series() {
  local pattern=$1
  local worktree=$2
  local base=$3
  local staging_directory=$4
  local metadata_path="$staging_directory/commit-metadata.txt"
  local content_path="$staging_directory/changed-content.diff"

  [[ -n $pattern ]] || return 0
  write_scan_inputs "$worktree" "$base" "$metadata_path" "$content_path" ||
    return 1
  scan_forbidden_content "$pattern" "commit metadata" "$metadata_path" ||
    return 1
  scan_forbidden_content "$pattern" "changed content" "$content_path" ||
    return 1
}

scan_final_patch() {
  local pattern=$1
  local patch_path=$2
  local staging_directory=$3
  local scan_path="$staging_directory/final-patch.txt"

  [[ -n $pattern ]] || return 0
  local message_buffer=""
  local in_message=true
  local line

  : >"$scan_path" || return 1
  # Strip Assisted-by: trailers from each message header/body before `---` or
  # `diff --git ` with strip_attribution_trailers, leaving body prose and diff
  # lines intact across multi-commit patches.
  while IFS= read -r line || [[ -n $line ]]; do
    if [[ $line =~ ^From\ [0-9a-f]{40}\  ]]; then
      if [[ $in_message == true && -n $message_buffer ]]; then
        strip_attribution_trailers <<<"${message_buffer%$'\n'}" \
          >>"$scan_path" || return 1
        message_buffer=""
      fi
      in_message=true
      printf '%s\n' "$line" >>"$scan_path" || return 1
    elif [[ $in_message == true && ($line == "---" || $line == "diff --git "*) ]]; then
      if [[ -n $message_buffer ]]; then
        strip_attribution_trailers <<<"${message_buffer%$'\n'}" \
          >>"$scan_path" || return 1
        message_buffer=""
      fi
      in_message=false
      printf '%s\n' "$line" >>"$scan_path" || return 1
    elif [[ $in_message == true ]]; then
      message_buffer+="$line"$'\n'
    else
      printf '%s\n' "$line" >>"$scan_path" || return 1
    fi
  done <"$patch_path"
  if [[ $in_message == true && -n $message_buffer ]]; then
    strip_attribution_trailers <<<"${message_buffer%$'\n'}" >>"$scan_path" ||
      return 1
  fi
  scan_forbidden_content "$pattern" "final patch" "$scan_path" || return 1
}

create_bundle() {
  local staging_directory=$1
  local bundle_directory=$2
  local bundle_name=$3
  local bundle_checksum_name=$4
  shift 4
  local artifact_name

  mkdir "$staging_directory/$bundle_directory" || return 1
  for artifact_name in "$@"; do
    if [[ ! -f $staging_directory/$artifact_name ]]; then
      die "staged artifact not found: $artifact_name"
      return 1
    fi
    cp -- "$staging_directory/$artifact_name" \
      "$staging_directory/$bundle_directory/" || return 1
  done
  tar -C "$staging_directory" -czf "$staging_directory/$bundle_name" \
    "$bundle_directory" || return 1
  (
    cd -- "$staging_directory" || exit 1
    sha256sum "$bundle_name" >"$bundle_checksum_name" || exit 1
  ) || return 1
}

publish_artifacts() {
  local staging_directory=$1
  local output_directory=$2
  local checksum_name=$3
  local bundle_checksum_name=$4
  shift 4
  local artifact_name

  for artifact_name in "$@" "$checksum_name" "$bundle_checksum_name"; do
    if [[ ! -f $staging_directory/$artifact_name ]]; then
      die "staged artifact not found: $artifact_name"
      return 1
    fi
  done

  rm -f -- \
    "$output_directory/$checksum_name" \
    "$output_directory/$bundle_checksum_name" || return 1
  for artifact_name in "$@"; do
    mv -f -- "$staging_directory/$artifact_name" "$output_directory/" ||
      return 1
  done
  mv -f -- "$staging_directory/$checksum_name" "$output_directory/" || return 1
  mv -f -- \
    "$staging_directory/$bundle_checksum_name" "$output_directory/" || return 1
}

apply_artifact_name() {
  printf 'apply-dotfiles-%s.sh\n' "$1"
}

print_existing_series_help() {
  local name=$1
  local worktree=$2

  printf '%s\n' \
    "Continue the existing series in: $worktree" \
    "Export it when ready with:" >&2
  printf '  %q export %q\n' \
    "$repo_root/scripts/portable-series.sh" "$name" >&2
}

print_worktree_inspection_help() {
  printf '%s\n' "Inspect worktree registrations with:" >&2
  printf '  git -C %q worktree list --porcelain\n' "$repo_root" >&2
}

print_origin_main_fetch_command() {
  printf '  git -C %q' "$repo_root" >&2
  printf ' %q' "${origin_main_fetch[@]}" >&2
  printf '\n' >&2
}

# Attaching the branch alone would leave the new worktree committing under
# the caller's own identity, which export then refuses.
print_attach_help() {
  local branch=$1
  local index

  printf '%s\n' \
    "Attach the existing branch to a reviewed path and restore the" \
    "placeholder identity with:" >&2
  printf '  git -C %q worktree add <path> %q\n' "$repo_root" "$branch" >&2
  printf '  git -C %q config extensions.worktreeConfig true\n' "$repo_root" >&2
  for ((index = 0; index < ${#portable_worktree_config[@]}; index += 2)); do
    printf '  git -C <path> config --worktree %q %q\n' \
      "${portable_worktree_config[index]}" \
      "${portable_worktree_config[index + 1]}" >&2
  done
}

configure_portable_worktree() {
  local worktree=$1
  local index

  git -C "$repo_root" config extensions.worktreeConfig true || return 1
  for ((index = 0; index < ${#portable_worktree_config[@]}; index += 2)); do
    git -C "$worktree" config --worktree \
      "${portable_worktree_config[index]}" \
      "${portable_worktree_config[index + 1]}" || return 1
  done
}

# The state directory outlives a reboot and tmpfiles ageing, either of which
# would remove a worktree under /tmp and leave its branch behind. Follow the
# XDG Base Directory specification by ignoring a relative XDG_STATE_HOME.
default_series_worktree() {
  local name=$1
  local state_home="$HOME/.local/state"

  if [[ ${XDG_STATE_HOME:-} == /* ]]; then
    state_home=$XDG_STATE_HOME
  fi
  printf '%s\n' "$state_home/dotfiles/portable/$name"
}

start_series() {
  local name=$1
  local worktree=${2:-}
  local branch="replay/$name"
  local branch_ref="refs/heads/$branch"
  local existing_worktree
  local lookup_status

  validate_name "$name" || return 1
  if [[ -z $worktree ]]; then
    worktree=$(default_series_worktree "$name") || return 1
  elif [[ $worktree != /* ]]; then
    # A relative path names a directory beside the caller, but git -C
    # "$repo_root" would resolve it against the repository root.
    worktree="$PWD/$worktree"
  fi
  if git -C "$repo_root" show-ref --verify --quiet "$branch_ref"; then
    if existing_worktree=$(worktree_for_branch "$repo_root" "$branch_ref"); then
      print_existing_series_help "$name" "$existing_worktree"
      die "branch already exists with worktree: $branch ($existing_worktree)"
    else
      lookup_status=$?
      if ((lookup_status == 2)); then
        print_worktree_inspection_help
        die "branch already exists with prunable worktree registration: $branch"
      else
        print_attach_help "$branch"
        die "branch already exists without a worktree: $branch"
      fi
    fi
    return 1
  fi
  if [[ -e $worktree || -L $worktree ]]; then
    die "worktree path already exists: $worktree"
    return 1
  fi

  # Each step returns on failure itself: set -e is inert when a caller tests
  # start_series in a condition.
  git -C "$repo_root" "${origin_main_fetch[@]}" || return 1
  mkdir -p -- "$(dirname -- "$worktree")" || return 1
  git -C "$repo_root" worktree add -b "$branch" "$worktree" origin/main ||
    return 1
  configure_portable_worktree "$worktree" || return 1

  printf '%s\n' \
    "Portable worktree ready: $worktree" \
    "Branch: $branch" \
    "After git cherry-pick, run git commit --amend --no-edit --reset-author." \
    "Nothing was pushed. Develop and commit only portable changes there."
}

# Lint every commit message in base..HEAD. Each message is written under
# message_directory, which the caller owns and removes.
lint_commits() {
  local worktree=$1
  local base=$2
  local message_directory=$3
  local index=0
  local commits
  local commit
  local message
  local message_path

  mkdir -p -- "$message_directory" || return 1
  commits=$(git -C "$worktree" rev-list --reverse "$base..HEAD") || return 1
  while IFS= read -r commit; do
    [[ -n $commit ]] || continue
    printf -v message_path '%s/%03d.md' "$message_directory" "$index"
    # Command substitution drops trailing newlines; the file ends in one.
    message=$(git -C "$worktree" show -s --format=%B "$commit") || return 1
    printf '%s\n' "$message" >"$message_path" || return 1
    python3 "$worktree/scripts/lint_commit_message.py" "$message_path" ||
      return
    index=$((index + 1))
  done <<<"$commits"
}

# Refuse a commit message git am cannot carry. git mailinfo ends the message
# at the first body line it reads as the start of a patch (a line of only
# "---", "--- <name>", "diff -", or "Index: ") and drops the rest, trailers
# included. The subject travels in a mail header, so line 1 is exempt. Only
# the commit and line number are reported: this runs before the linter, and
# the line itself is not needed to find it.
reject_patch_break_lines() {
  local worktree=$1
  local base=$2
  local patch_break='^(diff -|Index: |--- [^[:space:]]|---[[:space:]]*$)'
  local commits
  local commit
  local message
  local line
  local line_number
  local found=false

  commits=$(git -C "$worktree" rev-list --reverse "$base..HEAD") || return 1
  while IFS= read -r commit; do
    [[ -n $commit ]] || continue
    message=$(git -C "$worktree" show -s --format=%B "$commit") || return 1
    line_number=0
    while IFS= read -r line; do
      line_number=$((line_number + 1))
      if ((line_number > 1)) && [[ $line =~ $patch_break ]]; then
        printf 'error: commit %s: message line %d would end the message under git am\n' \
          "$(git -C "$worktree" rev-parse --short "$commit")" \
          "$line_number" >&2
        found=true
      fi
    done <<<"$message"
  done <<<"$commits"
  if [[ $found == true ]]; then
    die "portable history contains a commit message git am would truncate"
    return 1
  fi
}

# Version 3: hash each commit's tree header and original message, skipping
# the identity, parents and signature. Hash the lowercase SHA-256 lines in
# series order. Fixed-size records preserve boundaries even for unusual
# message bytes. The standalone apply script carries the same function.
series_digest() {
  local repository=$1
  local base=$2
  local commits
  local commit
  local digest

  commits=$(git -C "$repository" rev-list --reverse "$base..${3:-HEAD}") || return 1
  digest=$(
    while IFS= read -r commit; do
      [[ -n $commit ]] || continue
      git -C "$repository" cat-file commit "$commit" | sed '2,/^$/d' |
        sha256sum | cut -d ' ' -f 1 || exit 1
    done <<<"$commits" | sha256sum
  ) || return 1
  printf '%s\n' "${digest%% *}"
}

export_series() (
  local name=$1
  local output_directory=${2:-"$HOME/Downloads"}
  local branch="replay/$name"
  local branch_ref="refs/heads/$branch"
  local worktree
  local worktree_status
  local lookup_status
  local base
  local merge_base
  local count
  local changing_count
  local profiles
  local profile
  local -a profile_targets=()
  local format_status
  local patch_name="dotfiles-$name.patch"
  local manifest_name="dotfiles-$name.manifest"
  local checksum_name="dotfiles-$name.sha256"
  local bundle_name="dotfiles-$name.tar.gz"
  local bundle_checksum_name="$bundle_name.sha256"
  local apply_name
  local authors
  local short_commit
  local author_identity
  local -a non_portable_commits=()
  local staging_directory
  local staged_patch_path
  local staged_manifest_path
  local staged_apply_path
  local bundle_directory="dotfiles-$name"
  local patch_sha256
  local validated_series
  local forbidden_pattern

  validate_name "$name" || return 1
  apply_name=$(apply_artifact_name "$name")
  if worktree=$(worktree_for_branch "$repo_root" "$branch_ref"); then
    :
  else
    lookup_status=$?
    if ((lookup_status == 2)); then
      die "worktree registration is prunable for branch: $branch"
    else
      die "no worktree found for $branch"
    fi
    return 1
  fi
  # Each check returns on failure itself: set -e is inert when a caller tests
  # export_series in a condition.
  [[ -d $output_directory ]] ||
    { die "output directory not found: $output_directory" || return 1; }
  worktree_status=$(
    git -C "$worktree" status --porcelain=v1 --untracked-files=all
  ) || { die "unable to read the portable worktree status: $worktree" || return 1; }
  [[ -z $worktree_status ]] ||
    { die "portable worktree is not clean" || return 1; }

  git -C "$repo_root" "${origin_main_fetch[@]}" || return 1
  base=$(git -C "$repo_root" rev-parse origin/main) || return 1
  merge_base=$(git -C "$worktree" merge-base HEAD origin/main) || return 1
  [[ $merge_base == "$base" ]] ||
    { die "portable branch is not based on current origin/main" || return 1; }
  count=$(git -C "$worktree" rev-list --count "$base..HEAD") || return 1
  ((count > 0)) || { die "portable branch contains no commits" || return 1; }
  reject_merge_commits "$worktree" "$base" || return 1
  # Merges are refused above, so a commit that changes no path is empty, and
  # git am refuses an empty patch.
  changing_count=$(git -C "$worktree" rev-list --count "$base..HEAD" -- .) ||
    return 1
  ((changing_count == count)) ||
    { die "portable history contains an empty commit" || return 1; }

  authors=$(
    git -C "$worktree" log --reverse --format=$'%h\t%an <%ae>' "$base..HEAD"
  ) || return 1
  non_portable_commits=()
  while IFS=$'\t' read -r short_commit author_identity; do
    [[ -n $short_commit ]] || continue
    if [[ $author_identity != "Portable Dotfiles <portable@localhost>" ]]; then
      non_portable_commits+=("$short_commit")
    fi
  done <<<"$authors"
  if ((${#non_portable_commits[@]} > 0)); then
    printf 'Non-portable author identity in commit(s): %s\n' \
      "$(printf '%s\n' "${non_portable_commits[@]}" | paste -sd, -)" >&2
    printf '%s\n' \
      "Reset author metadata in the portable worktree with:" >&2
    printf "  git -C %q -c commit.gpgsign=false rebase --no-update-refs --no-autosquash --exec 'git commit --amend --no-edit --author=\"Portable Dotfiles <portable@localhost>\"' origin/main\n" \
      "$worktree" >&2
    die "portable history contains a non-portable author identity"
    return 1
  fi

  forbidden_pattern=$(resolve_forbidden_pattern) || return 1
  staging_directory=$(mktemp -d "$output_directory/.dotfiles-$name.XXXXXX") ||
    return 1
  # Running export_series in a subshell lets this EXIT trap clean up the
  # staging directory without replacing the caller's own EXIT trap.
  trap 'rm -rf -- "$staging_directory"' EXIT

  # Scan before linting: the linter prints a diff of a message it rejects,
  # which would echo forbidden text the scan reports by line number only.
  scan_series "$forbidden_pattern" "$worktree" "$base" "$staging_directory" ||
    return 1
  reject_patch_break_lines "$worktree" "$base" || return 1
  lint_commits "$worktree" "$base" "$staging_directory/messages" || return 1
  (
    cd -- "$worktree" || exit 1
    nix fmt --no-update-lock-file . || exit 1
    # Untracked formatter output is drift too, so compare the full status.
    format_status=$(git status --porcelain=v1 --untracked-files=all) || {
      die "unable to read the portable worktree status after formatting"
      exit 1
    }
    if [[ -n $format_status ]]; then
      printf '%s\n' "$format_status" >&2
      die "formatter changed the portable worktree"
      exit 1
    fi
    nix flake check --show-trace --no-update-lock-file || exit 1
    # Every profile the flake declares, so a new machine cannot escape the
    # validation that gates the series. Building their activation packages in
    # one nix build call evaluates the flake once and builds closures together.
    profiles=$(
      nix eval --no-update-lock-file --raw .#homeConfigurations \
        --apply 'homes: builtins.concatStringsSep "\n" (builtins.attrNames homes) + "\n"'
    ) || exit 1
    profile_targets=()
    while IFS= read -r profile; do
      [[ -n $profile ]] || continue
      profile_targets+=(".#homeConfigurations.\"$profile\".activationPackage")
    done <<<"$profiles"
    if ((${#profile_targets[@]} == 0)); then
      die "no Home Manager profiles found"
      exit 1
    fi
    nix build --no-link --show-trace --no-update-lock-file \
      "${profile_targets[@]}" || exit 1
  ) || return 1

  staged_patch_path="$staging_directory/$patch_name"
  staged_manifest_path="$staging_directory/$manifest_name"
  staged_apply_path="$staging_directory/$apply_name"
  # One message per counted commit: apply rejects any other mailbox size.
  git -C "$worktree" format-patch --stdout --no-cover-letter --base="$base" \
    "$base..HEAD" >"$staged_patch_path" || return 1
  scan_final_patch \
    "$forbidden_pattern" "$staged_patch_path" "$staging_directory" ||
    return 1
  patch_sha256=$(sha256sum "$staged_patch_path" | cut -d ' ' -f 1) ||
    return 1
  validated_series=$(series_digest "$worktree" "$base") || return 1

  cat >"$staged_manifest_path" <<EOF || return 1
version=3
name=$name
base=$base
count=$count
patch=$patch_name
sha256=$patch_sha256
series=$validated_series
EOF
  cp -- "$(dirname -- "${BASH_SOURCE[0]}")/apply-portable-series.sh" \
    "$staged_apply_path" || return 1
  chmod 0755 "$staged_apply_path" || return 1
  (
    cd -- "$staging_directory" || exit 1
    sha256sum "$patch_name" "$manifest_name" "$apply_name" \
      >"$checksum_name"
  ) || return 1

  create_bundle \
    "$staging_directory" \
    "$bundle_directory" \
    "$bundle_name" \
    "$bundle_checksum_name" \
    "$patch_name" \
    "$manifest_name" \
    "$checksum_name" \
    "$apply_name" || return 1
  publish_artifacts \
    "$staging_directory" \
    "$output_directory" \
    "$checksum_name" \
    "$bundle_checksum_name" \
    "$patch_name" \
    "$manifest_name" \
    "$apply_name" \
    "$bundle_name" || return 1

  printf '%s\n' \
    "Portable artifacts written to $output_directory" \
    "$patch_name" "$manifest_name" "$checksum_name" "$apply_name" \
    "$bundle_name" "$bundle_checksum_name" \
    "Nothing was pushed. Transfer, review, and apply them on the destination computer."
)

# Re-authoring changes the commit IDs. The apply workflow nevertheless starts
# at the same base and preserves every tree and stored message in order.
# Later commits on main need not match the series tip.
series_is_upstream() {
  local upstream=$1 branch=$2
  local base count applied_tip applied_base replay_digest applied_digest

  count=$(git -C "$repo_root" rev-list --count "$upstream..$branch") || return 1
  ((count > 0)) || return 0
  base=$(git -C "$repo_root" merge-base "$upstream" "$branch") || return 1
  applied_tip=$(
    git -C "$repo_root" rev-list --reverse --first-parent "$base..$upstream" |
      sed -n "${count}p"
  ) || return 1
  [[ -n $applied_tip ]] || return 1
  applied_base=$(git -C "$repo_root" rev-parse --verify "$applied_tip~$count") || return 1
  [[ $applied_base == "$base" ]] || return 1

  replay_digest=$(series_digest "$repo_root" "$base" "$branch") || return 1
  applied_digest=$(series_digest "$repo_root" "$base" "$applied_tip") || return 1
  [[ $replay_digest == "$applied_digest" ]]
}

clean_series() {
  local name=$1
  local branch="replay/$name"
  local branch_ref="refs/heads/$branch"
  local worktree
  local worktree_status
  local lookup_status
  local branch_tip upstream_tip

  validate_name "$name" || return 1
  branch_tip=$(git -C "$repo_root" rev-parse --verify "$branch_ref^{commit}") || {
    die "no such series: $branch"
    return 1
  }
  upstream_tip=$(git -C "$repo_root" rev-parse --verify 'refs/remotes/origin/main^{commit}') || {
    printf '%s\n' "Fetch origin/main with:" >&2
    print_origin_main_fetch_command
    die "origin/main is not fetched"
    return 1
  }

  # Patch equivalence does not cover a merge's conflict resolutions.
  local merge_commits
  merge_commits=$(
    git -C "$repo_root" rev-list --min-parents=2 \
      "$upstream_tip..$branch_tip"
  ) || {
    die "could not inspect merge history for $branch"
    return 1
  }
  if [[ -n $merge_commits ]]; then
    die "$branch has merge commits not in origin/main; inspect before cleaning"
    return 1
  fi

  if ! series_is_upstream "$upstream_tip" "$branch_tip"; then
    printf '%s\n' "If origin/main is stale, refresh it with:" >&2
    print_origin_main_fetch_command
    die "$branch is not an exact series in origin/main; inspect the branch and base before cleaning"
    return 1
  fi

  if worktree=$(worktree_for_branch "$repo_root" "$branch_ref"); then
    if [[ $worktree == "$repo_root" ]]; then
      die "run clean from the main checkout, not from the series worktree $worktree"
      return 1
    fi
    if ! worktree_status=$(
      git -C "$worktree" -c core.filemode=true status --porcelain=v1 --untracked-files=all --ignored \
        --ignore-submodules=none
    ); then
      die "unable to read the series worktree status: $worktree"
      return 1
    fi
    if [[ -n $worktree_status ]]; then
      die "series worktree is not clean: $worktree"
      return 1
    fi
    # These index bits hide tracked edits even from an otherwise clean status.
    local concealed
    concealed=$(git -C "$worktree" ls-files -v | sed -n '/^[a-zS] /p') || return 1
    if [[ -n $concealed ]]; then
      die "series worktree has assume-unchanged or skip-worktree entries: $worktree"
      return 1
    fi
    [[ $(git -C "$worktree" symbolic-ref -q HEAD) == "$branch_ref" &&
      $(git -C "$worktree" rev-parse HEAD) == "$branch_tip" ]] || {
        die "series worktree changed during cleanup; inspect $worktree"
        return 1
      }
    git -C "$repo_root" worktree remove "$worktree" || return 1
  else
    lookup_status=$?
    if ((lookup_status == 2)); then
      print_worktree_inspection_help
      die "prunable worktree registration for $branch; inspect before cleaning"
      return 1
    fi
  fi
  local attached common gitdir state
  attached=$(git -C "$repo_root" for-each-ref --format='%(worktreepath)' "$branch_ref") || return 1
  [[ -z $attached ]] || { die "$branch is still attached to a worktree" || return 1; }
  # A detached HEAD may still be rebasing or bisecting this branch. Unlike
  # branch -D, update-ref does not check worktree operation state itself.
  common=$(git -C "$repo_root" rev-parse --path-format=absolute --git-common-dir) || return 1
  for gitdir in "$common" "$common"/worktrees/*; do
    for state in "$gitdir"/rebase-{apply,merge}/head-name \
      "$gitdir/rebase-merge/update-refs" "$gitdir/BISECT_START"; do
      [[ -e $state ]] || continue
      if grep -Fqx -e "$branch_ref" -e "$branch" "$state"; then
        die "$branch is in use by a worktree operation; inspect before cleaning"
        return 1
      else
        (($? == 1)) || return 1
      fi
    done
  done
  # Both ends of the upstream proof must still name the commits inspected.
  git -C "$repo_root" update-ref --no-deref --stdin <<EOF || return 1
verify refs/remotes/origin/main $upstream_tip
delete $branch_ref $branch_tip
EOF

  printf 'Removed series %s; nothing was pushed.\n' "$branch"
}

main() {
  local command_name=${1:-}

  case $command_name in
  start)
    (($# >= 2 && $# <= 3)) || {
      usage
      return 2
    }
    start_series "$2" "${3:-}"
    ;;
  export)
    (($# >= 2 && $# <= 3)) || {
      usage
      return 2
    }
    export_series "$2" "${3:-}"
    ;;
  clean)
    (($# == 2)) || {
      usage
      return 2
    }
    clean_series "$2"
    ;;
  *)
    usage
    return 2
    ;;
  esac
}

if [[ ${BASH_SOURCE[0]} == "$0" ]]; then
  main "$@"
fi

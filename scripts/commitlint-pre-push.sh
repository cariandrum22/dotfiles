#!/usr/bin/env bash
#
# Lint the commit messages of a push with commitlint.
#
# This runs as a pre-commit (the hook runner) hook in the pre-push stage. The
# runner consumes git's pre-push stdin and arguments itself, so a hook gets
# neither. The pushed range arrives in the environment instead:
#
#   PRE_COMMIT_FROM_REF / PRE_COMMIT_TO_REF   range to lint (from is exclusive)
#   PRE_COMMIT_REMOTE_NAME                    remote being pushed to
#   PRE_COMMIT_LOCAL_BRANCH                   local ref being pushed
#
# The runner sets no range when the push includes a root commit (for example
# the first push of a repository, or a push to a new remote). Then the range
# starts at the merge base with the remote's default branch. Without one, every
# commit reachable from the pushed tip that is on no remote-tracking ref is
# linted; for a root push that is the whole history.
#
# In every case, a commit that is already on a remote-tracking ref is not
# linted again: it came from upstream (such as a merged default branch, whose
# squash-merge subjects carry a " (#N)" suffix) or was linted when pushed.
#
# Everything else is an error. The hook must never pass without linting.
set -euo pipefail

zero_sha="0000000000000000000000000000000000000000"

die() {
  printf 'commitlint-pre-push: %s\n' "$*" >&2
  exit 1
}

note() {
  printf 'commitlint-pre-push: %s\n' "$*" >&2
}

resolve_commit() {
  git rev-parse --verify --quiet "$1^{commit}"
}

repo_root="$(git rev-parse --show-toplevel)" || die "not inside a git work tree"
config_path="$repo_root/commitlint.config.cjs"
commitlint_bin="${COMMITLINT_BIN:-commitlint}"
from_ref="${PRE_COMMIT_FROM_REF:-}"
to_ref="${PRE_COMMIT_TO_REF:-}"
remote_name="${PRE_COMMIT_REMOTE_NAME:-}"
local_branch="${PRE_COMMIT_LOCAL_BRANCH:-}"

[ -f "$config_path" ] || die "commitlint config not found: $config_path"
command -v "$commitlint_bin" >/dev/null 2>&1 ||
  die "commitlint binary not found: $commitlint_bin"

lint_range() {
  local from_sha="$1" to_sha="$2" count new sha failed=0
  count="$(git rev-list --count "$from_sha..$to_sha")"
  if [ "$count" -eq 0 ]; then
    # commitlint exits 0 on an empty range. That is only legitimate for a push
    # that adds no commits (a rewind), which the hook runner alone can report.
    [ -n "$remote_name" ] || die "no commits in $from_sha..$to_sha"
    note "push to $remote_name adds no commits, nothing to lint"
    return 0
  fi
  # Commits already on a remote-tracking ref came from upstream, for example
  # the default branch merged into this one, whose squash-merge subjects end
  # in " (#N)". They were checked where they were made; lint only the new ones.
  new="$(git rev-list --count "$from_sha..$to_sha" --not --remotes)"
  if [ "$new" -eq "$count" ]; then
    "$commitlint_bin" --config "$config_path" --from "$from_sha" --to "$to_sha"
  elif [ "$new" -eq 0 ]; then
    note "all $count commits in $from_sha..$to_sha are on a remote-tracking ref," \
      "nothing to lint"
  else
    note "skipping $((count - new)) commits that are on a remote-tracking ref," \
      "linting $new commits one by one"
    for sha in $(git rev-list --reverse "$from_sha..$to_sha" --not --remotes); do
      git log -1 --format=%B "$sha" |
        "$commitlint_bin" --config "$config_path" || failed=1
    done
    return "$failed"
  fi
}

# Print the merge base of $1 with the first default branch of the remote that
# shares history with it. Fail when there is none.
default_branch_base() {
  local to_sha="$1" ref base
  for ref in HEAD main master; do
    ref="refs/remotes/$remote_name/$ref"
    git show-ref --verify --quiet "$ref" || continue
    if base="$(git merge-base "$to_sha" "$ref")"; then
      printf '%s\n' "$base"
      return 0
    fi
  done
  return 1
}

# Lint every commit reachable from $1 that is on no remote-tracking ref.
lint_unpushed() {
  local to_sha="$1" count boundaries sha failed=0
  count="$(git rev-list --count "$to_sha" --not --remotes)"
  if [ "$count" -eq 0 ]; then
    note "every commit up to $to_sha is on a remote-tracking ref, nothing to lint"
    return 0
  fi
  # The boundary commits are the remote commits the unpushed ones grow from.
  boundaries="$(git rev-list --boundary "$to_sha" --not --remotes | sed -n 's/^-//p')"
  case "$boundaries" in
  "")
    note "no base found, linting all $count commits up to $to_sha"
    "$commitlint_bin" --config "$config_path" --to "$to_sha"
    ;;
  *$'\n'*)
    note "linting $count commits that are on no remote-tracking ref, one by one"
    for sha in $(git rev-list --reverse "$to_sha" --not --remotes); do
      git log -1 --format=%B "$sha" |
        "$commitlint_bin" --config "$config_path" || failed=1
    done
    return "$failed"
    ;;
  *)
    note "linting $count commits that are on no remote-tracking ref"
    "$commitlint_bin" --config "$config_path" --from "$boundaries" --to "$to_sha"
    ;;
  esac
}

# Lint a push that has no range: the runner sets none when the push includes a
# root commit, and some runners pass the zero SHA for a new ref.
lint_without_range() {
  local tip="$1" label="$2" to_sha base_sha
  to_sha="$(resolve_commit "$tip")" || die "$label is not a commit: $tip"
  if base_sha="$(default_branch_base "$to_sha")" && [ "$base_sha" != "$to_sha" ]; then
    lint_range "$base_sha" "$to_sha"
  else
    lint_unpushed "$to_sha"
  fi
}

if [ "$to_ref" = "$zero_sha" ]; then
  # A deletion pushes no commits; only the hook runner can report one.
  [ -n "$remote_name" ] || die "PRE_COMMIT_TO_REF is the zero SHA outside a push"
  note "push to $remote_name deletes a ref, nothing to lint"
elif [ "$from_ref" = "$zero_sha" ]; then
  [ -n "$to_ref" ] || die "PRE_COMMIT_FROM_REF and PRE_COMMIT_TO_REF must be set together"
  [ -n "$remote_name" ] || die "PRE_COMMIT_FROM_REF is the zero SHA outside a push"
  lint_without_range "$to_ref" PRE_COMMIT_TO_REF
elif [ -n "$from_ref" ] && [ -n "$to_ref" ]; then
  from_sha="$(resolve_commit "$from_ref")" ||
    die "PRE_COMMIT_FROM_REF is not a commit: $from_ref"
  to_sha="$(resolve_commit "$to_ref")" ||
    die "PRE_COMMIT_TO_REF is not a commit: $to_ref"
  lint_range "$from_sha" "$to_sha"
elif [ -n "$from_ref" ] || [ -n "$to_ref" ]; then
  die "PRE_COMMIT_FROM_REF and PRE_COMMIT_TO_REF must be set together"
elif [ -n "$remote_name" ] && [ -n "$local_branch" ]; then
  lint_without_range "$local_branch" PRE_COMMIT_LOCAL_BRANCH
else
  die "no push range in the environment;" \
    "run this through the pre-push stage of pre-commit" \
    "(or: pre-commit run --hook-stage pre-push --from-ref A --to-ref B)"
fi

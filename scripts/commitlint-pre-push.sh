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
# the first push of a repository). Then the range is derived from the remote's
# default branch, and only the tip commit is linted if that fails too.
#
# Everything else is an error. The hook must never pass without linting.
set -euo pipefail

die() {
  printf 'commitlint-pre-push: %s\n' "$*" >&2
  exit 1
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
  local from_sha="$1" to_sha="$2" count
  count="$(git rev-list --count "$from_sha..$to_sha")"
  if [ "$count" -eq 0 ]; then
    # commitlint exits 0 on an empty range. That is only legitimate for a push
    # that adds no commits (a rewind), which the hook runner alone can report.
    [ -n "$remote_name" ] || die "no commits in $from_sha..$to_sha"
    printf 'commitlint-pre-push: push to %s adds no commits, nothing to lint\n' \
      "$remote_name" >&2
    return 0
  fi
  "$commitlint_bin" --config "$config_path" --from "$from_sha" --to "$to_sha"
}

lint_tip() {
  git log -1 --format=%B "$1" | "$commitlint_bin" --config "$config_path"
}

default_branch_base() {
  local to_sha="$1" ref
  for ref in HEAD main master; do
    ref="refs/remotes/$remote_name/$ref"
    if git show-ref --verify --quiet "$ref"; then
      git merge-base "$to_sha" "$ref" || true
      return 0
    fi
  done
}

if [ -n "$from_ref" ] && [ -n "$to_ref" ]; then
  from_sha="$(resolve_commit "$from_ref")" ||
    die "PRE_COMMIT_FROM_REF is not a commit: $from_ref"
  to_sha="$(resolve_commit "$to_ref")" ||
    die "PRE_COMMIT_TO_REF is not a commit: $to_ref"
  lint_range "$from_sha" "$to_sha"
elif [ -n "$from_ref" ] || [ -n "$to_ref" ]; then
  die "PRE_COMMIT_FROM_REF and PRE_COMMIT_TO_REF must be set together"
elif [ -n "$remote_name" ] && [ -n "$local_branch" ]; then
  to_sha="$(resolve_commit "$local_branch")" ||
    die "PRE_COMMIT_LOCAL_BRANCH is not a commit: $local_branch"
  base_sha="$(default_branch_base "$to_sha")"
  if [ -n "$base_sha" ] && [ "$base_sha" != "$to_sha" ]; then
    lint_range "$base_sha" "$to_sha"
  else
    lint_tip "$to_sha"
  fi
else
  die "no push range in the environment;" \
    "run this through the pre-push stage of pre-commit" \
    "(or: pre-commit run --hook-stage pre-push --from-ref A --to-ref B)"
fi

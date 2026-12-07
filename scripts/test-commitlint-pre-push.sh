#!/usr/bin/env bash
#
# Regression test for scripts/commitlint-pre-push.sh.
#
# Drives the script the way pre-commit (the hook runner) does in the pre-push
# stage: no stdin, no arguments, the pushed range in PRE_COMMIT_* variables.

set -euo pipefail

repo_root="$(git rev-parse --show-toplevel)"
commitlint_bin="${COMMITLINT_BIN:-commitlint}"
fixture="$(mktemp -d)"
output_log="$(mktemp)"
trap 'rm -rf "$fixture"; rm -f "$output_log"' EXIT

if ! command -v "$commitlint_bin" >/dev/null 2>&1; then
  echo "commitlint binary not found: $commitlint_bin (set COMMITLINT_BIN)" >&2
  exit 1
fi

fixture_git() {
  env -u GIT_DIR -u GIT_INDEX_FILE -u GIT_WORK_TREE git -C "$fixture" "$@"
}

commit() {
  fixture_git commit -q --allow-empty -m "$1"
  fixture_git rev-parse HEAD
}

# run_hook NAME=VALUE... : run the script in the fixture with only the given
# hook-runner variables set. Stdin is empty, as it is under the hook runner.
run_hook() {
  (
    cd "$fixture"
    env -u GIT_DIR -u GIT_INDEX_FILE -u GIT_WORK_TREE \
      -u PRE_COMMIT_FROM_REF -u PRE_COMMIT_TO_REF \
      -u PRE_COMMIT_REMOTE_NAME -u PRE_COMMIT_LOCAL_BRANCH \
      COMMITLINT_BIN="$commitlint_bin" "$@" \
      bash "$fixture/scripts/commitlint-pre-push.sh"
  ) >"$output_log" 2>&1 </dev/null
}

failures=0

fail() {
  echo "FAIL: $1" >&2
  sed 's/^/    /' "$output_log" >&2
  failures=$((failures + 1))
}

expect_pass() {
  local label="$1"
  shift
  run_hook "$@" || fail "$label: expected the hook to pass"
}

# expect_fail LABEL PATTERN NAME=VALUE... : the hook must fail and say why.
expect_fail() {
  local label="$1" pattern="$2"
  shift 2
  if run_hook "$@"; then
    fail "$label: expected the hook to fail"
  elif ! grep -q -- "$pattern" "$output_log"; then
    fail "$label: expected output matching '$pattern'"
  fi
}

mkdir -p "$fixture/scripts"
cp "$repo_root/scripts/commitlint-pre-push.sh" "$fixture/scripts/"
cp "$repo_root/commitlint.config.cjs" "$fixture/"

fixture_git init -q -b main
fixture_git config user.email test@example.com
fixture_git config user.name Test
fixture_git config commit.gpgsign false
fixture_git add .
fixture_git commit -qm "chore: baseline"
base="$(fixture_git rev-parse HEAD)"
good1="$(commit "feat(hooks): add a thing")"
good2="$(commit "fix: repair the thing")"
bad="$(commit "Broke the Thing.")"
good3="$(commit "docs: describe the thing")"

# The range comes from the environment.
expect_pass "good range" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$good2" PRE_COMMIT_REMOTE_NAME=origin
expect_fail "bad tip" "type-empty" \
  PRE_COMMIT_FROM_REF="$good2" PRE_COMMIT_TO_REF="$bad" PRE_COMMIT_REMOTE_NAME=origin
expect_fail "bad commit below a good tip" "type-empty" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$good3" PRE_COMMIT_REMOTE_NAME=origin
expect_pass "range that starts after the bad commit" \
  PRE_COMMIT_FROM_REF="$bad" PRE_COMMIT_TO_REF="$good3" PRE_COMMIT_REMOTE_NAME=origin
expect_pass "symbolic refs" \
  PRE_COMMIT_FROM_REF="$bad" PRE_COMMIT_TO_REF=refs/heads/main

# Fail closed: nothing to lint is an error, never a pass.
expect_fail "no range" "no push range"
expect_fail "half a range" "must be set together" PRE_COMMIT_TO_REF="$good1"
expect_fail "unresolvable ref" "is not a commit" \
  PRE_COMMIT_FROM_REF=refs/heads/missing PRE_COMMIT_TO_REF="$good1"
expect_fail "empty range" "no commits in" \
  PRE_COMMIT_FROM_REF="$good1" PRE_COMMIT_TO_REF="$good1"
expect_fail "reversed range" "no commits in" \
  PRE_COMMIT_FROM_REF="$good2" PRE_COMMIT_TO_REF="$good1"
expect_fail "missing commitlint binary" "commitlint binary not found" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$good2" \
  COMMITLINT_BIN="$fixture/missing-commitlint"

# A push that rewinds the remote adds no commits; only the hook runner
# (which names the remote) can report that.
expect_pass "rewind push" \
  PRE_COMMIT_FROM_REF="$good2" PRE_COMMIT_TO_REF="$good1" PRE_COMMIT_REMOTE_NAME=origin
grep -q "adds no commits" "$output_log" || fail "rewind push: expected a notice"

# No range from the hook runner (the push includes a root commit): without a
# remote default branch only the tip is linted.
fixture_git branch -q bad-tip "$bad"
expect_pass "no range, good tip" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
expect_fail "no range, bad tip" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/bad-tip
expect_fail "no range, unresolvable branch" "is not a commit" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/missing

# With a remote default branch the range starts at the merge base.
fixture_git update-ref refs/remotes/origin/main "$good1"
expect_fail "no range, bad commit after the merge base" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
fixture_git update-ref refs/remotes/origin/main "$bad"
expect_pass "no range, bad commit before the merge base" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main

rm "$fixture/commitlint.config.cjs"
expect_fail "missing config" "commitlint config not found" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$good2"

if [ "$failures" -ne 0 ]; then
  echo "$failures commitlint-pre-push check(s) failed" >&2
  exit 1
fi

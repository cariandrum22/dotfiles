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

zero=0000000000000000000000000000000000000000

# No range from the hook runner (the push includes a root commit). Without a
# remote default branch, every commit on no remote-tracking ref is linted,
# never only the tip (C-19: a bad commit below a good tip used to pass).
fixture_git branch -q bad-tip "$bad"
fixture_git branch -q good-only "$good2"
expect_fail "no range, bad commit below a good tip" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
expect_pass "no range, good history" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/good-only
grep -q "linting all 3 commits" "$output_log" ||
  fail "no range, good history: expected the whole history to be linted"
expect_fail "no range, bad tip" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/bad-tip
expect_fail "no range, unresolvable branch" "is not a commit" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/missing

# Commits already on a remote-tracking ref of any remote are not linted again.
fixture_git update-ref refs/remotes/mirror/main "$bad"
expect_pass "no range, bad commit already on another remote" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
grep -q "linting 1 commits" "$output_log" ||
  fail "no range, bad commit already on another remote: expected one commit linted"
expect_pass "no range, everything already on a remote" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/bad-tip
grep -q "nothing to lint" "$output_log" ||
  fail "no range, everything already on a remote: expected a notice"

# Unpushed commits that grow from more than one remote commit (a merge).
tree="$(fixture_git rev-parse "HEAD^{tree}")"
bad_side="$(fixture_git commit-tree "$tree" -p "$base" -m "Bad side commit")"
good_side="$(fixture_git commit-tree "$tree" -p "$base" -m "feat: side commit")"
fixture_git update-ref refs/heads/merge-bad \
  "$(fixture_git commit-tree "$tree" -p "$good3" -p "$bad_side" -m "Merge branch 'side'")"
fixture_git update-ref refs/heads/merge-good \
  "$(fixture_git commit-tree "$tree" -p "$good3" -p "$good_side" -m "Merge branch 'side'")"
fixture_git update-ref refs/remotes/mirror/main "$good3"
fixture_git update-ref refs/remotes/mirror/base "$base"
expect_fail "no range, bad commit on a merged side branch" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/merge-bad
expect_pass "no range, good merged side branch" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/merge-good
grep -q "one by one" "$output_log" ||
  fail "no range, good merged side branch: expected per-commit linting"
fixture_git update-ref -d refs/remotes/mirror/main
fixture_git update-ref -d refs/remotes/mirror/base

# A non-origin remote. The first default-branch candidate shares no history
# with the push, so the next one supplies the base (C-19).
orphan="$(fixture_git commit-tree "$tree" -m "chore: unrelated root")"
fixture_git update-ref refs/remotes/upstream/HEAD "$orphan"
fixture_git update-ref refs/remotes/upstream/main "$good1"
expect_fail "non-origin remote, bad commit after the merge base" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=upstream PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
fixture_git update-ref refs/remotes/upstream/main "$bad"
expect_pass "non-origin remote, bad commit before the merge base" \
  PRE_COMMIT_REMOTE_NAME=upstream PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
fixture_git update-ref -d refs/remotes/upstream/HEAD
fixture_git update-ref -d refs/remotes/upstream/main

# The zero SHA: a new ref is linted like a push without a range; a deletion
# pushes nothing, which only the hook runner can report.
expect_fail "zero SHA, new branch with a bad commit" "type-empty" \
  PRE_COMMIT_FROM_REF="$zero" PRE_COMMIT_TO_REF="$good3" PRE_COMMIT_REMOTE_NAME=origin
expect_pass "zero SHA, new good branch" \
  PRE_COMMIT_FROM_REF="$zero" PRE_COMMIT_TO_REF="$good2" PRE_COMMIT_REMOTE_NAME=origin
expect_fail "zero SHA outside a push" "outside a push" \
  PRE_COMMIT_FROM_REF="$zero" PRE_COMMIT_TO_REF="$good2"
expect_pass "zero SHA, deletion" \
  PRE_COMMIT_FROM_REF="$good1" PRE_COMMIT_TO_REF="$zero" PRE_COMMIT_REMOTE_NAME=origin
grep -q "deletes a ref" "$output_log" || fail "zero SHA, deletion: expected a notice"
expect_fail "zero SHA deletion outside a push" "outside a push" \
  PRE_COMMIT_FROM_REF="$good1" PRE_COMMIT_TO_REF="$zero"

# A force push to a diverged branch lints the new side only.
rewrite_good="$(fixture_git commit-tree "$tree" -p "$good1" -m "feat: rewrite")"
rewrite_bad="$(fixture_git commit-tree "$tree" -p "$rewrite_good" -m "Rewrite badly")"
expect_pass "force push, good new side" \
  PRE_COMMIT_FROM_REF="$good3" PRE_COMMIT_TO_REF="$rewrite_good" PRE_COMMIT_REMOTE_NAME=origin
expect_fail "force push, bad new side" "type-empty" \
  PRE_COMMIT_FROM_REF="$good3" PRE_COMMIT_TO_REF="$rewrite_bad" PRE_COMMIT_REMOTE_NAME=origin

# An annotated tag push names the tag object; it is peeled to its commit.
fixture_git tag -a -m "release" v1 "$good3"
tag_object="$(fixture_git rev-parse refs/tags/v1)"
[ "$tag_object" != "$good3" ] || fail "annotated tag: fixture tag is not an object"
expect_fail "annotated tag, bad commit in range" "type-empty" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$tag_object" PRE_COMMIT_REMOTE_NAME=origin
expect_pass "annotated tag, good range" \
  PRE_COMMIT_FROM_REF="$bad" PRE_COMMIT_TO_REF="$tag_object" PRE_COMMIT_REMOTE_NAME=origin
expect_fail "annotated tag, no range" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/tags/v1

# With a remote default branch the range starts at the merge base.
fixture_git update-ref refs/remotes/origin/main "$good1"
expect_fail "no range, bad commit after the merge base" "type-empty" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main
fixture_git update-ref refs/remotes/origin/main "$bad"
expect_pass "no range, bad commit before the merge base" \
  PRE_COMMIT_REMOTE_NAME=origin PRE_COMMIT_LOCAL_BRANCH=refs/heads/main

# N11: a branch that merges the default branch pushes the upstream commits
# too. A squash-merge subject there ends in " (#N)" and can exceed the header
# limit; it is on a remote-tracking ref already, so it is not linted again.
long_subject="feat: $(printf 'x%.0s' $(seq 1 92)) (#12)"
upstream="$(fixture_git commit-tree "$tree" -p "$base" -m "$long_subject")"
feature_old="$(fixture_git commit-tree "$tree" -p "$base" -m "feat: start the feature")"
merge_upstream="$(fixture_git commit-tree "$tree" -p "$feature_old" -p "$upstream" \
  -m "Merge branch 'main' into feature")"
feature_new="$(fixture_git commit-tree "$tree" -p "$merge_upstream" -m "fix: finish it")"
feature_bad="$(fixture_git commit-tree "$tree" -p "$merge_upstream" -m "Finish it.")"
fixture_git update-ref refs/remotes/origin/main "$upstream"
expect_pass "merged default branch, long upstream subject" \
  PRE_COMMIT_FROM_REF="$feature_old" PRE_COMMIT_TO_REF="$feature_new" \
  PRE_COMMIT_REMOTE_NAME=origin
grep -q "skipping 1 commits" "$output_log" ||
  fail "merged default branch: expected the upstream commit to be skipped"
expect_fail "merged default branch, bad new commit" "type-empty" \
  PRE_COMMIT_FROM_REF="$feature_old" PRE_COMMIT_TO_REF="$feature_bad" \
  PRE_COMMIT_REMOTE_NAME=origin
fixture_git update-ref -d refs/remotes/origin/main
expect_fail "long subject not on a remote" "header-max-length" \
  PRE_COMMIT_FROM_REF="$feature_old" PRE_COMMIT_TO_REF="$feature_new" \
  PRE_COMMIT_REMOTE_NAME=origin

rm "$fixture/commitlint.config.cjs"
expect_fail "missing config" "commitlint config not found" \
  PRE_COMMIT_FROM_REF="$base" PRE_COMMIT_TO_REF="$good2"

if [ "$failures" -ne 0 ]; then
  echo "$failures commitlint-pre-push check(s) failed" >&2
  exit 1
fi
echo "commitlint-pre-push checks passed"

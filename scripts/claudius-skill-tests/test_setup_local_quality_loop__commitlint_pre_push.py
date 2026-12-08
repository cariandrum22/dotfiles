#!/usr/bin/env python3
"""Behavior test for setup-local-quality-loop's commitlint-pre-push template.

Finding C-19: without a range the template fell back to HEAD or to the tip
commit and passed with a bad commit below a good tip; half a range fell back
too, and an empty range passed. The template now shares the logic of this
repository's scripts/commitlint-pre-push.sh (tested by
scripts/test-commitlint-pre-push.sh with the real commitlint).

commitlint is replaced by a stub that selects commits like commitlint does
(``--from A --to B`` is ``A..B``, ``--to B`` alone is all of ``B``, no range
reads stdin) and rejects any message without a Conventional Commits type.
"""

from __future__ import annotations

import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-local-quality-loop/assets/commitlint/commitlint-pre-push.sh.template"
ZERO = "0" * 40
STUB_COMMITLINT = r"""
config="" from="" to=""
while [ $# -gt 0 ]; do
  case "$1" in
  --config) config="$2"; shift 2 ;;
  --from) from="$2"; shift 2 ;;
  --to) to="$2"; shift 2 ;;
  *) echo "stub commitlint: unexpected argument $1" >&2; exit 9 ;;
  esac
done
[ -f "$config" ] || { echo "stub commitlint: no config $config" >&2; exit 9; }
check() {
  case "$1" in
  Merge\ *) return 0 ;;
  esac
  if ! printf '%s\n' "$1" | head -n 1 | grep -Eq '^[a-z]+(\([^)]*\))?!?: [^ ]'; then
    printf 'input: %s\ntype may not be empty [type-empty]\n' "$1"
    return 1
  fi
}
status=0
if [ -n "$to" ]; then
  range="$to"
  [ -z "$from" ] || range="$from..$to"
  for sha in $(git rev-list "$range"); do
    echo "linted $sha" >&2
    check "$(git log -1 --format=%B "$sha")" || status=1
  done
else
  echo "linted stdin" >&2
  check "$(cat)" || status=1
fi
exit "$status"
"""


class Fixture:
    def __init__(self, root: Path) -> None:
        self.repo = h.git_repo(root / "repo")
        h.materialise(TEMPLATE, self.repo / "scripts/commitlint-pre-push.sh")
        (self.repo / "commitlint.config.cjs").write_text("module.exports = {};\n")
        self.stub = h.stub_tool(root / "bin", "commitlint", script=STUB_COMMITLINT)
        self.base = h.commit(self.repo, "chore: baseline")
        self.good1 = h.commit(self.repo, "feat(hooks): add a thing")
        self.good2 = h.commit(self.repo, "fix: repair the thing")
        self.bad = h.commit(self.repo, "Broke the Thing.")
        self.good3 = h.commit(self.repo, "docs: describe the thing")
        h.git(self.repo, "branch", "good-only", self.good2)
        h.git(self.repo, "branch", "bad-tip", self.bad)
        self.tree = h.git(self.repo, "rev-parse", "HEAD^{tree}")

    def hook(self, label: str, code: int, needle: str | None, **env: str) -> None:
        result = h.run(
            [h.require_tool("bash"), "scripts/commitlint-pre-push.sh", self.stub],
            cwd=self.repo,
            env={"PRE_COMMIT": "1", **env},
        )
        h.expect(result, code, needle, label)

    def commit_tree(self, message: str, *parents: str) -> str:
        args = [arg for parent in parents for arg in ("-p", parent)]
        return h.git(self.repo, "commit-tree", self.tree, *args, "-m", message)


def push(remote: str = "origin", branch: str = "refs/heads/main") -> dict[str, str]:
    return {"PRE_COMMIT_REMOTE_NAME": remote, "PRE_COMMIT_LOCAL_BRANCH": branch}


def test_ranges(f: Fixture) -> None:
    f.hook(
        "good range",
        0,
        f"linted {f.good2}",
        PRE_COMMIT_FROM_REF=f.base,
        PRE_COMMIT_TO_REF=f.good2,
        PRE_COMMIT_REMOTE_NAME="origin",
    )
    f.hook(
        "bad commit below a good tip",
        1,
        "type-empty",
        PRE_COMMIT_FROM_REF=f.base,
        PRE_COMMIT_TO_REF=f.good3,
    )
    f.hook(
        "rewind push adds nothing",
        0,
        "adds no commits",
        PRE_COMMIT_FROM_REF=f.good2,
        PRE_COMMIT_TO_REF=f.good1,
        PRE_COMMIT_REMOTE_NAME="origin",
    )


def test_nothing_checked(f: Fixture) -> None:
    # C-19: each of these used to fall back to HEAD and pass.
    f.hook("no range at all", 1, "no push range")
    f.hook("half a range", 1, "must be set together", PRE_COMMIT_TO_REF=f.good1)
    f.hook(
        "half a range (from)",
        1,
        "must be set together",
        PRE_COMMIT_FROM_REF=f.good1,
    )
    f.hook(
        "empty range outside a push",
        1,
        "no commits in",
        PRE_COMMIT_FROM_REF=f.good1,
        PRE_COMMIT_TO_REF=f.good1,
    )
    f.hook(
        "unresolvable ref",
        1,
        "is not a commit",
        PRE_COMMIT_FROM_REF="refs/heads/missing",
        PRE_COMMIT_TO_REF=f.good1,
    )
    missing = str(f.stub.parent / "missing-commitlint")
    result = h.run(
        [h.require_tool("bash"), "scripts/commitlint-pre-push.sh", missing],
        cwd=f.repo,
        env={"PRE_COMMIT_FROM_REF": f.base, "PRE_COMMIT_TO_REF": f.good2},
    )
    h.expect(result, 1, "commitlint binary not found", "missing commitlint")


def test_no_range(f: Fixture) -> None:
    # C-19: with no base, the whole unpushed history is linted, not the tip.
    f.hook("no range, bad commit below a good tip", 1, "type-empty", **push())
    f.hook(
        "no range, good history",
        0,
        "linting all 3 commits",
        **push(branch="refs/heads/good-only"),
    )
    h.git(f.repo, "update-ref", "refs/remotes/mirror/main", f.bad)
    f.hook("no range, rest already on another remote", 0, "linting 1 commits", **push())
    f.hook(
        "no range, nothing unpushed",
        0,
        "nothing to lint",
        **push(branch="refs/heads/bad-tip"),
    )
    bad_side = f.commit_tree("Bad side commit", f.base)
    merge = f.commit_tree("Merge branch 'side'", f.good3, bad_side)
    h.git(f.repo, "update-ref", "refs/heads/merge-bad", merge)
    h.git(f.repo, "update-ref", "refs/remotes/mirror/main", f.good3)
    h.git(f.repo, "update-ref", "refs/remotes/mirror/base", f.base)
    f.hook(
        "no range, bad commit on a merged side branch",
        1,
        "type-empty",
        **push(branch="refs/heads/merge-bad"),
    )
    h.git(f.repo, "update-ref", "-d", "refs/remotes/mirror/main")
    h.git(f.repo, "update-ref", "-d", "refs/remotes/mirror/base")


def test_default_branch_candidates(f: Fixture) -> None:
    # C-19: a first candidate without a merge base must not end the search.
    orphan = f.commit_tree("chore: unrelated root")
    h.git(f.repo, "update-ref", "refs/remotes/upstream/HEAD", orphan)
    h.git(f.repo, "update-ref", "refs/remotes/upstream/main", f.good1)
    f.hook(
        "non-origin remote, bad commit after the base",
        1,
        "type-empty",
        **push(remote="upstream"),
    )
    h.git(f.repo, "update-ref", "refs/remotes/upstream/main", f.bad)
    f.hook(
        "non-origin remote, bad commit before the base",
        0,
        f"linted {f.good3}",
        **push(remote="upstream"),
    )
    h.git(f.repo, "update-ref", "-d", "refs/remotes/upstream/HEAD")
    h.git(f.repo, "update-ref", "-d", "refs/remotes/upstream/main")


def test_zero_sha_force_push_and_tag(f: Fixture) -> None:
    f.hook(
        "zero SHA, new branch with a bad commit",
        1,
        "type-empty",
        PRE_COMMIT_FROM_REF=ZERO,
        PRE_COMMIT_TO_REF=f.good3,
        PRE_COMMIT_REMOTE_NAME="origin",
    )
    f.hook(
        "zero SHA, deletion",
        0,
        "deletes a ref",
        PRE_COMMIT_FROM_REF=f.good1,
        PRE_COMMIT_TO_REF=ZERO,
        PRE_COMMIT_REMOTE_NAME="origin",
    )
    f.hook(
        "zero SHA outside a push",
        1,
        "outside a push",
        PRE_COMMIT_FROM_REF=f.good1,
        PRE_COMMIT_TO_REF=ZERO,
    )
    rewrite = f.commit_tree("Rewrite badly", f.commit_tree("feat: rewrite", f.good1))
    f.hook(
        "force push to a diverged branch",
        1,
        "type-empty",
        PRE_COMMIT_FROM_REF=f.good3,
        PRE_COMMIT_TO_REF=rewrite,
        PRE_COMMIT_REMOTE_NAME="origin",
    )
    h.git(f.repo, "tag", "-a", "-m", "release", "v1", f.good3)
    tag = h.git(f.repo, "rev-parse", "refs/tags/v1")
    f.hook(
        "annotated tag, bad commit in range",
        1,
        "type-empty",
        PRE_COMMIT_FROM_REF=f.base,
        PRE_COMMIT_TO_REF=tag,
        PRE_COMMIT_REMOTE_NAME="origin",
    )
    f.hook(
        "annotated tag, good range",
        0,
        f"linted {f.good3}",
        PRE_COMMIT_FROM_REF=f.bad,
        PRE_COMMIT_TO_REF=tag,
        PRE_COMMIT_REMOTE_NAME="origin",
    )


def test_merged_upstream(f: Fixture) -> None:
    # N11: commits merged in from the default branch are on a remote-tracking
    # ref; they are skipped, and the new commits are still linted.
    upstream = f.commit_tree("Upstream subject that fails (#12)", f.base)
    old = f.commit_tree("feat: start the feature", f.base)
    merge = f.commit_tree("Merge branch 'main' into feature", old, upstream)
    h.git(f.repo, "update-ref", "refs/remotes/origin/main", upstream)
    pushed = {"PRE_COMMIT_FROM_REF": old, "PRE_COMMIT_REMOTE_NAME": "origin"}
    f.hook(
        "merged default branch, good new commit",
        0,
        "skipping 1 commits",
        PRE_COMMIT_TO_REF=f.commit_tree("fix: finish it", merge),
        **pushed,
    )
    f.hook(
        "merged default branch, bad new commit",
        1,
        "type-empty",
        PRE_COMMIT_TO_REF=f.commit_tree("Finish it.", merge),
        **pushed,
    )
    h.git(f.repo, "update-ref", "-d", "refs/remotes/origin/main")
    f.hook(
        "upstream commit not on a remote",
        1,
        "type-empty",
        PRE_COMMIT_TO_REF=f.commit_tree("fix: finish it", merge),
        **pushed,
    )


def test_missing_config(f: Fixture) -> None:
    (f.repo / "commitlint.config.cjs").unlink()
    f.hook(
        "missing config",
        1,
        "commitlint config not found",
        PRE_COMMIT_FROM_REF=f.base,
        PRE_COMMIT_TO_REF=f.good2,
    )


def with_fixture(case: object) -> object:
    def run_case() -> None:
        with tempfile.TemporaryDirectory(prefix="commitlint-pre-push-") as tmp:
            case(Fixture(Path(tmp)))  # type: ignore[operator]

    return run_case


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            (case.__name__, with_fixture(case))  # type: ignore[misc]
            for case in (
                test_ranges,
                test_nothing_checked,
                test_no_range,
                test_default_branch_candidates,
                test_zero_sha_force_push_and_tag,
                test_merged_upstream,
                test_missing_config,
            )
        ),
    )

#!/usr/bin/env python3
"""Behavior test for setup-github-guardrails/assets/workflow-credentials-check.

Runs the template against fixture repositories. yq is replaced by a stub that
prints the JSON recorded from mikefarah yq v4.54.1 for each fixture file
(looked up by the SHA-256 of the file), so the test runs without yq. Set
WORKFLOW_CHECK_REAL_YQ to a real yq to run the same cases against it.

Usage: python3 test_setup-github-guardrails__workflow_credentials_check.py
       [TEMPLATE]
Exit 0 when every case behaves as expected, 1 otherwise.
"""

from __future__ import annotations

import hashlib
import json
import os
import shutil
import stat
import subprocess  # noqa: S404 - runs the checked script and the stub
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = (
    ROOT
    / "config/claudius/skills/setup-github-guardrails/assets"
    / "workflow-credentials-check.py.template"
)
YQ_VERSION = "yq (https://github.com/mikefarah/yq/) version v4.54.1"
CONFIG = {
    "version": 1,
    "release_environments": ["release"],
    "additional_release_secret_patterns": [],
    "evidence_steps": [r"\bcargo test\b"],
    "acceptance_steps": [r"protected-inputs-check\.sh"],
}
CLEAN = "0 error(s)"
NOTHING = "nothing was checked"

# name -> (workflow files, expected exit, expected output line fragment)
CASES: dict[str, tuple[dict[str, str], int, str]] = {
    "pass: release job on push in the release environment": (
        {
            "release.yml": """\
on:
  push:
    tags: ["v*"]
permissions: read-all
jobs:
  publish:
    runs-on: ubuntu-latest
    environment: release
    permissions: { contents: read, id-token: write }
    steps:
      - uses: actions/checkout@v4
        with: { ref: "${{ github.sha }}" }
      - run: npm publish
        env: { NODE_AUTH_TOKEN: "${{ secrets.NPM_TOKEN }}" }
""",
        },
        0,
        CLEAN,
    ),
    # M-01 (5): environment names are compared without case.
    "pass: environment Release matches release": (
        {
            "release.yml": """\
on: workflow_dispatch
permissions: {}
jobs:
  publish:
    runs-on: ubuntu-latest
    environment: { name: Release }
    steps:
      - run: "echo ${{ secrets.NPM_TOKEN }}"
""",
        },
        0,
        CLEAN,
    ),
    # C-01: mixed-case secrets context and toJSON(SECRETS).
    "C-01: Secrets.X and toJSON(SECRETS) under pull_request": (
        {
            "ci.yml": """\
on: pull_request
permissions: { contents: read }
jobs:
  test:
    runs-on: ubuntu-latest
    steps:
      - run: echo ${{ Secrets.NPM_TOKEN }} ${{ toJSON(SECRETS) }}
""",
        },
        1,
        "reachable from pull_request and reads all secrets, NPM_TOKEN",
    ),
    # C-01: secrets: inherit compared without case.
    "C-01: secrets: INHERIT on a reusable call": (
        {
            "ci.yml": """\
on: pull_request
permissions: {}
jobs:
  call:
    uses: octo/other/.github/workflows/build.yml@0000000
    secrets: INHERIT
""",
        },
        1,
        "reachable from pull_request and reads all secrets",
    ),
    # C-02 (1): head reference in the workflow-level env.
    "C-02: pull_request_target head sha in workflow env": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
env: { PR_SHA: "${{ github.event.pull_request.head.sha }}" }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - run: git fetch origin "$PR_SHA" && git checkout FETCH_HEAD
""",
        },
        1,
        "with $PR_SHA, set from ${{ github.event.pull_request.head.sha }}",
    ),
    # C-02 (3): issue_comment fetching pull/<n>/head.
    "C-02: issue_comment fetches pull/N/head": (
        {
            "ic.yml": """\
on: issue_comment
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - run: git fetch origin "pull/${{ github.event.issue.number }}/head"
      - run: git checkout FETCH_HEAD
""",
        },
        1,
        "started by issue_comment, runs 'git fetch origin \"pull/",
    ),
    # C-02 (2): action name and head reference in upper case.
    "C-02: Actions/Checkout with an upper-case head ref": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: Actions/Checkout@v4
        with: { ref: "${{ GITHUB.EVENT.PULL_REQUEST.HEAD.SHA }}" }
""",
        },
        1,
        "started by pull_request_target, checks out ref",
    ),
    # C-02: a head reference passed to another action through with:.
    "C-02: head ref in a step with: value": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: Write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: octo/run-build@v4
        with: { sha: "${{ github.event['pull_request']['head']['sha'] }}" }
""",
        },
        1,
        "uses pull request content (github.event.pull_request.head",
    ),
    # M-01 (1): permissions: with no value.
    "M-01: top-level permissions null": (
        {
            "ci.yml": """\
on: push
permissions:
jobs:
  test: { runs-on: ubuntu-latest, steps: [ { run: "true" } ] }
""",
        },
        1,
        "top-level permissions: is null",
    ),
    # M-01 (1): a scalar other than read-all / write-all.
    "M-01: job permissions scalar 'write'": (
        {
            "ci.yml": """\
on: push
permissions: read-all
jobs:
  test:
    runs-on: ubuntu-latest
    permissions: write
    steps: [ { run: "true" } ]
""",
        },
        1,
        "permissions: 'write' is not read-all or a mapping",
    ),
    # M-01 (2): an if: value mixing ${{ }} and bare text.
    "M-01: secrets outside ${{ }} in a mixed if": (
        {
            "ci.yml": """\
on: pull_request
permissions: read-all
jobs:
  test:
    runs-on: ubuntu-latest
    if: ${{ github.ref != '' }} && secrets.NPM_TOKEN != ''
    steps: [ { run: "true" } ]
""",
        },
        1,
        "reachable from pull_request and reads NPM_TOKEN",
    ),
    # M-01 (3): ./.github/workflows/./callee.yml is the same file.
    "M-01: reusable path with ./ is normalised": (
        {
            "caller.yml": """\
on: pull_request
permissions: {}
jobs:
  call:
    uses: ./.github/workflows/./callee.yml
""",
            "callee.yml": """\
on: workflow_call
permissions: {}
jobs:
  inner:
    runs-on: ubuntu-latest
    steps: [ { run: "echo ${{ secrets.API_KEY }}" } ]
""",
        },
        1,
        "callee.yml:inner: reachable from pull_request and reads API_KEY",
    ),
    "M-01: call to a local workflow that was not checked": (
        {
            "caller.yml": """\
on: push
permissions: {}
jobs:
  call:
    uses: ./.github/workflows/missing.yml
""",
        },
        1,
        "calls .github/workflows/missing.yml, which is not a checked workflow",
    ),
    # M-01 (4): release environment allow-list of triggers.
    "M-01: release environment job started by workflow_run": (
        {
            "release.yml": """\
on: workflow_run
permissions: {}
jobs:
  publish:
    runs-on: ubuntu-latest
    environment: Release
    steps: [ { run: "true" } ]
""",
        },
        1,
        "release environment job started by workflow_run",
    ),
    "M-01: release environment job started by pull_request_review": (
        {
            "release.yml": """\
on: [push, pull_request_review]
permissions: {}
jobs:
  publish:
    runs-on: ubuntu-latest
    environment: release
    steps: [ { run: "true" } ]
""",
        },
        1,
        "release environment job started by pull_request_review",
    ),
    # Further bypasses of the same kind: '}}' inside a string literal,
    # double-quoted index, format(), and a YAML alias.
    "bypass: string-literal braces, format(), alias, double quotes": (
        {
            "ci.yml": """\
on: pull_request_review_comment
permissions: {}
x-env: &shared
  A: ${{ format('{0}', secrets.Foo) }}
jobs:
  test:
    runs-on: ubuntu-latest
    env: *shared
    steps:
      - run: |
          echo ${{ format('}}') || secrets
            . BAR }}
      - run: echo ${{ secrets["BAZ"] }}
""",
        },
        1,
        "reachable from pull_request_review_comment and reads BAR, BAZ, FOO",
    ),
    # No false finding: base references, inert keys (if, name, concurrency),
    # a secret in a clone URL, a run id in a branch name, gh api calls.
    "pass: privileged events with base references only": (
        {
            "bot.yml": """\
on: [pull_request_target, issue_comment, workflow_run]
permissions: { contents: write, pull-requests: write }
jobs:
  label:
    if: github.event.pull_request.head.repo.full_name == github.repository
    name: Label ${{ github.head_ref }}
    concurrency: { group: "x-${{ github.event.pull_request.head.ref }}" }
    runs-on: ubuntu-latest
    env:
      GH_TOKEN: ${{ secrets.GITHUB_TOKEN }}
      BASE: ${{ github.event.pull_request.base.ref }}
    steps:
      - uses: actions/checkout@v4
        with:
          Ref: ${{ github.event.pull_request.base.sha }}
          repository: ${{ github.repository }}
      - if: github.event.pull_request.head.repo.fork
        run: gh api "repos/${{ github.repository }}/issues/$N/comments" -f b=1
      - run: |
          git fetch origin "$BASE" ${{ github.base_ref }}
          git checkout -b bot/${{ github.run_id }}
          git clone https://x:${{ secrets.PAT }}@github.com/${{ github.repository }}
""",
        },
        0,
        CLEAN,
    ),
    # R-C1: with: input names are read without case (Ref, Repository), and a
    # checkout ref from a step output is not a base reference.
    "R-C1: checkout Ref from a step output under issue_comment": (
        {
            "ic.yml": """\
on: issue_comment
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - id: pr
        env: { NUM: "${{ github.event.issue.number }}" }
        run: |
          sha="$(gh api "repos/$GITHUB_REPOSITORY/pulls/$NUM" --jq .head.sha)"
          echo "sha=$sha" >>"$GITHUB_OUTPUT"
      - uses: actions/checkout@v4
        with: { Ref: "${{ steps.pr.outputs.sha }}" }
""",
        },
        1,
        "started by issue_comment, checks out ref ${{ steps.pr.outputs.sha }}",
    ),
    "R-C1: checkout Repository from a job output under pull_request_target": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    needs: prep
    steps:
      - uses: actions/checkout@v4
        with: { REPOSITORY: "${{ needs.prep.outputs.repo }}" }
  prep:
    runs-on: ubuntu-latest
    permissions: {}
    steps: [ { run: "true" } ]
""",
        },
        1,
        "checks out repository ${{ needs.prep.outputs.repo }}",
    ),
    # R-C2: a head ref in strategy.matrix reaches a git fetch.
    "R-C2: matrix ref fetched under pull_request_target": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    strategy:
      matrix:
        target: ["refs/pull/${{ github.event.pull_request.number }}/head"]
    steps:
      - run: git fetch origin "${{ matrix.target }}" && git checkout FETCH_HEAD
""",
        },
        1,
        "runs 'git fetch origin \"${{ matrix.target }}\"' with ${{ matrix.target }}",
    ),
    # R-C2: every string under the job is read (strategy, outputs), not only
    # a fixed list of keys.
    "R-C2: head ref in strategy.matrix used through env": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    strategy:
      matrix:
        target: ["refs/pull/${{ github.event.pull_request.number }}/head"]
    steps:
      - run: ./scripts/build.sh
""",
        },
        1,
        "uses pull request content (refs/pull/",
    ),
    "R-C2: head sha in job outputs": (
        {
            "wr.yml": """\
on: workflow_run
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    outputs:
      sha: ${{ github.event.workflow_run.head_sha }}
    steps: [ { run: "true" } ]
""",
        },
        1,
        "uses pull request content (github.event.workflow_run.head_",
    ),
    # R-C2 (same kind): a git command steered through an env: variable, and
    # '||' inside an expression that must not split the command.
    "R-C2: git fetch of an env variable set from a job output": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - env: { SHA: "${{ needs.prep.outputs.sha }}" }
        run: git fetch origin "$SHA" && git checkout FETCH_HEAD
""",
        },
        1,
        "with $SHA, set from ${{ needs.prep.outputs.sha }}",
    ),
    "R-C2: '||' inside an expression in a git command": (
        {
            "wr.yml": """\
on: workflow_run
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - run: git checkout ${{ github.sha || inputs.ref }}
""",
        },
        1,
        "with ${{ github.sha || inputs.ref }}",
    ),
    # R-M1: actions/github-script reading the head from context.payload.
    "R-M1: github-script context.payload.workflow_run.head_sha": (
        {
            "wr.yml": """\
on: workflow_run
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/github-script@v7
        with:
          script: |
            const sha = context.payload.workflow_run.head_sha;
            await exec.exec('git', ['fetch', 'origin', sha]);
""",
        },
        1,
        "uses pull request content (context.payload.workflow_run.head_",
    ),
    "R-M1: github-script context.payload['pull_request'].head": (
        {
            "pt.yml": """\
on: pull_request_target
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/github-script@v7
        with:
          script: return context.payload['pull_request'].head.sha
""",
        },
        1,
        "uses pull request content (context.payload.pull_request.head",
    ),
    # R-M1: an artifact download action other than actions/download-artifact.
    "R-M1: dawidd6/action-download-artifact under workflow_run": (
        {
            "wr.yml": """\
on: workflow_run
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: dawidd6/action-download-artifact@v6
        with: { workflow: ci.yml, name: dist }
      - run: ./out/build.sh
""",
        },
        1,
        "downloads artifacts with dawidd6/action-download-artifact@v6",
    ),
    "R-M1: download from another run under issue_comment": (
        {
            "ic.yml": """\
on: issue_comment
permissions: { contents: write }
jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/download-artifact@v4
        with: { name: dist, Run-Id: "12345", github-token: x }
""",
        },
        1,
        "downloads artifacts with actions/download-artifact@v4",
    ),
    # --repo: a same-repository call by OWNER/REPO/path@ref is followed.
    "--repo: OWNER/REPO reusable call followed like a local one": (
        {
            "caller.yml": """\
on: pull_request
permissions: {}
jobs:
  call:
    uses: Octo/App/.github/workflows/callee.yml@main
""",
            "callee.yml": """\
on: workflow_call
permissions: {}
jobs:
  inner:
    runs-on: ubuntu-latest
    steps: [ { run: "echo ${{ secrets.API_KEY }}" } ]
""",
        },
        1,
        "callee.yml:inner: reachable from pull_request and reads API_KEY",
    ),
    "--repo: same-repository call to a missing file": (
        {
            "caller.yml": """\
on: push
permissions: {}
jobs:
  call:
    uses: octo/app/.github/workflows/missing.yml@v1
""",
        },
        1,
        "calls .github/workflows/missing.yml, which is not a checked workflow",
    ),
    "nothing checked: --repo is not OWNER/REPO": (
        {"ci.yml": "on: push\n"},
        2,
        "--repo must be OWNER/REPO",
    ),
    "nothing checked: no workflow files": ({}, 2, NOTHING),
}
# Extra arguments for a case (default: none).
CASE_ARGS: dict[str, list[str]] = {
    "--repo: OWNER/REPO reusable call followed like a local one": [
        "--repo",
        "octo/app",
    ],
    "--repo: same-repository call to a missing file": ["--repo", "octo/app"],
    "nothing checked: --repo is not OWNER/REPO": ["--repo", "octo"],
}


def write_stub_yq(bin_dir: Path, recorded: Path) -> None:
    """Write a yq stub that prints recorded output for known files only."""
    stub = bin_dir / "yq"
    stub.write_text(
        f"""#!{sys.executable}
import hashlib, json, sys
if sys.argv[1:] == ["--version"]:
    print({YQ_VERSION!r})
    raise SystemExit(0)
table = json.load(open({str(recorded)!r}, encoding="utf-8"))
digest = hashlib.sha256(open(sys.argv[-1], "rb").read()).hexdigest()
if digest not in table:
    sys.stderr.write("stub yq: no recorded output for " + sys.argv[-1] + "\\n")
    raise SystemExit(1)
sys.stdout.write(table[digest])
""",
        encoding="utf-8",
    )
    stub.chmod(stub.stat().st_mode | stat.S_IXUSR)


def run_case(
    script: Path,
    yq: str,
    files: dict[str, str],
    tmp: Path,
    args: list[str],
) -> subprocess.CompletedProcess[str]:
    """Build one fixture repository and run the check on it."""
    repo = tmp / "repo"
    workflows = repo / ".github/workflows"
    workflows.mkdir(parents=True)
    (repo / ".github/credential-contexts.json").write_text(
        json.dumps(CONFIG),
        encoding="utf-8",
    )
    for name, text in files.items():
        (workflows / name).write_text(text, encoding="utf-8")
    return subprocess.run(
        [sys.executable, "-B", str(script), "--root", str(repo), "--yq", yq, *args],
        capture_output=True,
        text=True,
        check=False,
        env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
    )


def check_unfilled_template(script: Path, tmp: Path, failures: list[str]) -> None:
    """The unfilled configuration template checks nothing and exits 2."""
    repo = tmp / "unfilled"
    (repo / ".github/workflows").mkdir(parents=True)
    (repo / ".github/workflows/ci.yml").write_text("on: push\n", encoding="utf-8")
    shutil.copy(
        TEMPLATE.parent / "credential-contexts.json.template",
        repo / ".github/credential-contexts.json",
    )
    result = subprocess.run(
        [sys.executable, "-B", str(script), "--root", str(repo)],
        capture_output=True,
        text=True,
        check=False,
        env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
    )
    if result.returncode != 2 or NOTHING not in result.stderr:  # noqa: PLR2004
        failures.append(
            f"unfilled template: exit {result.returncode}, expected 2 with"
            f" '{NOTHING}'\n{result.stdout}{result.stderr}",
        )


def main() -> int:
    """Run every case and report the ones that misbehave."""
    if sys.version_info < (3, 15):
        sys.stderr.write(f"Python 3.15 or later is required, found {sys.version}\n")
        return 1
    template = Path(sys.argv[1]) if len(sys.argv) > 1 else TEMPLATE
    failures: list[str] = []
    with tempfile.TemporaryDirectory(prefix="credentials-test-") as raw:
        tmp = Path(raw)
        script = tmp / "workflow-credentials-check.py"
        shutil.copy(template, script)
        recorded = tmp / "recorded.json"
        recorded.write_text(
            json.dumps({k: json.dumps(v) for k, v in RECORDED.items()}),
            encoding="utf-8",
        )
        (tmp / "bin").mkdir()
        write_stub_yq(tmp / "bin", recorded)
        yq = os.environ.get("WORKFLOW_CHECK_REAL_YQ") or str(tmp / "bin/yq")
        for index, (name, (files, code, line)) in enumerate(CASES.items()):
            case_dir = tmp / f"case{index}"
            case_dir.mkdir()
            result = run_case(script, yq, files, case_dir, CASE_ARGS.get(name, []))
            output = result.stdout + result.stderr
            if result.returncode != code or line not in output:
                failures.append(
                    f"{name}: exit {result.returncode}, expected {code} with"
                    f" {line!r}\n{output}",
                )
        check_unfilled_template(script, tmp, failures)
    for failure in failures:
        sys.stderr.write(f"FAIL {failure}\n")
    sys.stdout.write(
        f"workflow-credentials-check: {len(CASES) + 1 - len(failures)}"
        f"/{len(CASES) + 1} cases passed\n",
    )
    return 1 if failures else 0


def record(yq: str) -> dict[str, object]:
    """Return real yq output for every fixture file (maintenance helper)."""
    table = {}
    with tempfile.TemporaryDirectory() as raw:
        for files, _, _ in CASES.values():
            for text in files.values():
                path = Path(raw) / "w.yml"
                path.write_text(text, encoding="utf-8")
                out = subprocess.run(
                    [
                        yq,
                        "--input-format=yaml",
                        "--output-format=json",
                        "--indent=0",
                        "explode(.)",
                        str(path),
                    ],
                    capture_output=True,
                    text=True,
                    check=True,
                ).stdout
                table[hashlib.sha256(text.encode()).hexdigest()] = json.loads(out)
    return table


# Output of mikefarah yq v4.54.1 for each fixture, parsed, keyed by SHA-256
# of the file. Regenerate with: python3 -c 'import runpy; m = runpy.run_path(
# "<this file>"); print(m["record"]("yq"))'
RECORDED: dict[str, object] = {
    "da326a06d2830581b15a7b1a3a3bdb86a2069984ab7a580aa9f7f6b998518cd1": {
        "on": {"push": {"tags": ["v*"]}},
        "permissions": "read-all",
        "jobs": {
            "publish": {
                "runs-on": "ubuntu-latest",
                "environment": "release",
                "permissions": {"contents": "read", "id-token": "write"},
                "steps": [
                    {
                        "uses": "actions/checkout@v4",
                        "with": {"ref": "${{ github.sha }}"},
                    },
                    {
                        "run": "npm publish",
                        "env": {"NODE_AUTH_TOKEN": "${{ secrets.NPM_TOKEN }}"},
                    },
                ],
            },
        },
    },
    "45f248c5af7cfeba9de13da873885c782fb7de348cc3757bbd424bc6c8b3f1cc": {
        "on": "workflow_dispatch",
        "permissions": {},
        "jobs": {
            "publish": {
                "runs-on": "ubuntu-latest",
                "environment": {"name": "Release"},
                "steps": [{"run": "echo ${{ secrets.NPM_TOKEN }}"}],
            },
        },
    },
    "2f95b9a021c89976b1820cd0debda515a1a76d7c60e9cd475293e0fb27667022": {
        "on": "pull_request",
        "permissions": {"contents": "read"},
        "jobs": {
            "test": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {"run": "echo ${{ Secrets.NPM_TOKEN }} ${{ toJSON(SECRETS) }}"},
                ],
            },
        },
    },
    "221360f77fcebce7e953960a6d7dc76bd524331d97780e578fb561ae4e83a951": {
        "on": "pull_request",
        "permissions": {},
        "jobs": {
            "call": {
                "uses": "octo/other/.github/workflows/build.yml@0000000",
                "secrets": "INHERIT",
            },
        },
    },
    "e229bcaf5dbd1aeccbc9fedbf87f897017d82f4c9795ef1fdc55d0bfb0235451": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "env": {"PR_SHA": "${{ github.event.pull_request.head.sha }}"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {"run": 'git fetch origin "$PR_SHA" && git checkout FETCH_HEAD'},
                ],
            },
        },
    },
    "b11c0a68d224ceb34844bd4d83bff2b081839adb3d2e68a208a5ce07f2a66c8f": {
        "on": "issue_comment",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "run": "git "
                        "fetch "
                        "origin "
                        '"pull/${{ '
                        "github.event.issue.number "
                        '}}/head"',
                    },
                    {"run": "git checkout FETCH_HEAD"},
                ],
            },
        },
    },
    "3de13e8bfd68c8fa3ad83cb39442fbce701bc290eaee193d65151200cdabd1fa": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "Actions/Checkout@v4",
                        "with": {"ref": "${{ GITHUB.EVENT.PULL_REQUEST.HEAD.SHA }}"},
                    },
                ],
            },
        },
    },
    "2c5687b63660f69dcd2c02103dcb7e6739774bbea03799afa5ed171e3f925930": {
        "on": "pull_request_target",
        "permissions": {"contents": "Write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "octo/run-build@v4",
                        "with": {
                            "sha": "${{ github.event['pull_request']['head']['sha'] }}",
                        },
                    },
                ],
            },
        },
    },
    "1750334801368922d1d04aa6cf6df2fcbd2c03fa625338faa51671d14c83d7b6": {
        "on": "push",
        "permissions": None,
        "jobs": {"test": {"runs-on": "ubuntu-latest", "steps": [{"run": "true"}]}},
    },
    "bcae5ec5b8dc13762f4c5c5354abbc7e7e04527b0b041aa0139d0d657edcaffc": {
        "on": "push",
        "permissions": "read-all",
        "jobs": {
            "test": {
                "runs-on": "ubuntu-latest",
                "permissions": "write",
                "steps": [{"run": "true"}],
            },
        },
    },
    "c07297acefa16a9db448d91ff528f777a9cfaac8881795f56c3851b922ff8250": {
        "on": "pull_request",
        "permissions": "read-all",
        "jobs": {
            "test": {
                "runs-on": "ubuntu-latest",
                "if": "${{ github.ref != '' }} && secrets.NPM_TOKEN != ''",
                "steps": [{"run": "true"}],
            },
        },
    },
    "c43b1624b3a39404ff9b8e961caab06087db51f070c4a87c84fdaa9b52ed2c9a": {
        "on": "pull_request",
        "permissions": {},
        "jobs": {"call": {"uses": "./.github/workflows/./callee.yml"}},
    },
    "393912fe91ed422c00ea0298868e16513aab560fc4f0c0d582bf0ddb079d671c": {
        "on": "workflow_call",
        "permissions": {},
        "jobs": {
            "inner": {
                "runs-on": "ubuntu-latest",
                "steps": [{"run": "echo ${{ secrets.API_KEY }}"}],
            },
        },
    },
    "4c267dcb16ab9aa598bd51a63b911c76d3298cd9ca521951e2ca3be2a819c6f2": {
        "on": "push",
        "permissions": {},
        "jobs": {"call": {"uses": "./.github/workflows/missing.yml"}},
    },
    "6323bee715515437f6938f5c29b6b4468d324a8ba68ceab263c05f62b35402f8": {
        "on": "workflow_run",
        "permissions": {},
        "jobs": {
            "publish": {
                "runs-on": "ubuntu-latest",
                "environment": "Release",
                "steps": [{"run": "true"}],
            },
        },
    },
    "a21f17791e75182aff9cee8df56029071bd9beae8215e292ae4b75ce21d16b68": {
        "on": ["push", "pull_request_review"],
        "permissions": {},
        "jobs": {
            "publish": {
                "runs-on": "ubuntu-latest",
                "environment": "release",
                "steps": [{"run": "true"}],
            },
        },
    },
    "0f008ad06fc5bdf2e60d19432ac1f205527825026ca53a044801a1a68928f1a9": {
        "on": "pull_request_review_comment",
        "permissions": {},
        "x-env": {"A": "${{ format('{0}', secrets.Foo) }}"},
        "jobs": {
            "test": {
                "runs-on": "ubuntu-latest",
                "env": {"A": "${{ format('{0}', secrets.Foo) }}"},
                "steps": [
                    {"run": "echo ${{ format('}}') || secrets\n  . BAR }}\n"},
                    {"run": 'echo ${{ secrets["BAZ"] }}'},
                ],
            },
        },
    },
    "7555a17f50f52c534df1e071ce4f23263451f4e1c9bcb5a772efd5bdfa5081b8": {
        "on": ["pull_request_target", "issue_comment", "workflow_run"],
        "permissions": {"contents": "write", "pull-requests": "write"},
        "jobs": {
            "label": {
                "if": "github.event.pull_request.head.repo.full_name "
                "== "
                "github.repository",
                "name": "Label ${{ github.head_ref }}",
                "concurrency": {"group": "x-${{ github.event.pull_request.head.ref }}"},
                "runs-on": "ubuntu-latest",
                "env": {
                    "GH_TOKEN": "${{ secrets.GITHUB_TOKEN }}",
                    "BASE": "${{ github.event.pull_request.base.ref }}",
                },
                "steps": [
                    {
                        "uses": "actions/checkout@v4",
                        "with": {
                            "Ref": "${{ github.event.pull_request.base.sha }}",
                            "repository": "${{ github.repository }}",
                        },
                    },
                    {
                        "if": "github.event.pull_request.head.repo.fork",
                        "run": "gh "
                        "api "
                        '"repos/${{ '
                        "github.repository "
                        '}}/issues/$N/comments" '
                        "-f "
                        "b=1",
                    },
                    {
                        "run": "git "
                        "fetch "
                        "origin "
                        '"$BASE" '
                        "${{ "
                        "github.base_ref "
                        "}}\n"
                        "git "
                        "checkout "
                        "-b "
                        "bot/${{ "
                        "github.run_id "
                        "}}\n"
                        "git "
                        "clone "
                        "https://x:${{ "
                        "secrets.PAT "
                        "}}@github.com/${{ "
                        "github.repository "
                        "}}\n",
                    },
                ],
            },
        },
    },
    "a65b43a4bbb533bb7a72af5541d330c72754f3180aa7cf80683f9fff262b7faa": {
        "on": "issue_comment",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "id": "pr",
                        "env": {"NUM": "${{ github.event.issue.number }}"},
                        "run": 'sha="$(gh '
                        "api "
                        '"repos/$GITHUB_REPOSITORY/pulls/$NUM" '
                        "--jq "
                        '.head.sha)"\n'
                        "echo "
                        '"sha=$sha" '
                        '>>"$GITHUB_OUTPUT"\n',
                    },
                    {
                        "uses": "actions/checkout@v4",
                        "with": {"Ref": "${{ steps.pr.outputs.sha }}"},
                    },
                ],
            },
        },
    },
    "854fe68af8cf3b0bf5eb1a8cb4990b1e3903b299c23d1d87a98cf5c91e2f1f5b": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "needs": "prep",
                "steps": [
                    {
                        "uses": "actions/checkout@v4",
                        "with": {"REPOSITORY": "${{ needs.prep.outputs.repo }}"},
                    },
                ],
            },
            "prep": {
                "runs-on": "ubuntu-latest",
                "permissions": {},
                "steps": [{"run": "true"}],
            },
        },
    },
    "4906d1f712e13a20916d2ff87636e18928a13a7d2d2e3c35a7af6cd3489c3a02": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "strategy": {
                    "matrix": {
                        "target": [
                            "refs/pull/${{ github.event.pull_request.number }}/head",
                        ],
                    },
                },
                "steps": [
                    {
                        "run": "git "
                        "fetch "
                        "origin "
                        '"${{ '
                        "matrix.target "
                        '}}" '
                        "&& "
                        "git "
                        "checkout "
                        "FETCH_HEAD",
                    },
                ],
            },
        },
    },
    "0cb90622470034e8005318835eca2a1544fbfe4799e218ad2090b88098b3f0f7": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "strategy": {
                    "matrix": {
                        "target": [
                            "refs/pull/${{ github.event.pull_request.number }}/head",
                        ],
                    },
                },
                "steps": [{"run": "./scripts/build.sh"}],
            },
        },
    },
    "2c035bb7c3cb338b5bc645bd1991e12fdd841036aa2c1c51d11eba9c0aef47ed": {
        "on": "workflow_run",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "outputs": {"sha": "${{ github.event.workflow_run.head_sha }}"},
                "steps": [{"run": "true"}],
            },
        },
    },
    "962a359222fb8eb9646979fb7ec69509f45ca649a744a75cb0b37f7eec07fe20": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "env": {"SHA": "${{ needs.prep.outputs.sha }}"},
                        "run": 'git fetch origin "$SHA" && git checkout FETCH_HEAD',
                    },
                ],
            },
        },
    },
    "3a2ea0acb79b567bd902da7d22a7415fa361c152d5c434ee3913f53cb7b8d556": {
        "on": "workflow_run",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [{"run": "git checkout ${{ github.sha || inputs.ref }}"}],
            },
        },
    },
    "e93c450b30ce96baf589c081089c64e99435b574952bcc7467a2ff43b5949061": {
        "on": "workflow_run",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "actions/github-script@v7",
                        "with": {
                            "script": "const "
                            "sha "
                            "= "
                            "context.payload.workflow_run.head_sha;\n"
                            "await "
                            "exec.exec('git', "
                            "['fetch', "
                            "'origin', "
                            "sha]);\n",
                        },
                    },
                ],
            },
        },
    },
    "12dcf92dbe97ef45aceaa1667a41482103d4d9fe8703332f7afc24827973a6d1": {
        "on": "pull_request_target",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "actions/github-script@v7",
                        "with": {
                            "script": "return context.payload['pull_request'].head.sha",
                        },
                    },
                ],
            },
        },
    },
    "81757a6de950faaa2a4ebf12dee3f2f55157c4ddf99b6b3c0bb36413172b29d1": {
        "on": "workflow_run",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "dawidd6/action-download-artifact@v6",
                        "with": {"workflow": "ci.yml", "name": "dist"},
                    },
                    {"run": "./out/build.sh"},
                ],
            },
        },
    },
    "77ad3eea0175acd25a79b7e19876df939f47dfee05f3f2dca1ced0b9ce370e64": {
        "on": "issue_comment",
        "permissions": {"contents": "write"},
        "jobs": {
            "build": {
                "runs-on": "ubuntu-latest",
                "steps": [
                    {
                        "uses": "actions/download-artifact@v4",
                        "with": {
                            "name": "dist",
                            "Run-Id": "12345",
                            "github-token": "x",
                        },
                    },
                ],
            },
        },
    },
    "68906dc1991434730a03747a5abbe406daa622f124c279ec68282a3ff4d2b5c9": {
        "on": "pull_request",
        "permissions": {},
        "jobs": {"call": {"uses": "Octo/App/.github/workflows/callee.yml@main"}},
    },
    "4b2f604d4c4805cea1f26381b2460cd6322e8fb822ef7515554a909c86ce9aad": {
        "on": "push",
        "permissions": {},
        "jobs": {"call": {"uses": "octo/app/.github/workflows/missing.yml@v1"}},
    },
    "b602f7ad4316adfd9f3e5ca998773702a5db1a1f1599a14516f40101665fb6d2": {"on": "push"},
}

if __name__ == "__main__":
    raise SystemExit(main())

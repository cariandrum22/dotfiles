#!/usr/bin/env python3
"""Behavior test for the 'Create draft release' step of release.yml.template.

M-05 (1): the tag can be moved while the release job waits for approval.
The step must create the draft release only while the tag still resolves
to the built and attested commit (github.sha).

The test extracts the step's run script from the template, runs it as
GitHub Actions does (bash --noprofile --norc -eo pipefail), and replaces
`gh` with a stub. The stub prints, for `gh api <path> --jq ...`, the text
that jq filter yields for the case's objects, and records `release create`.

Usage: python3 test_setup-release-provenance__release_workflow.py [TEMPLATE]
Exit 0 when every case behaves as expected, 1 otherwise.
"""

from __future__ import annotations

import os
import shutil
import stat
import subprocess  # noqa: S404 - runs the extracted step
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = (
    ROOT / "config/claudius/skills/setup-release-provenance/assets/release.yml.template"
)
STEP = "- name: Create draft release"
BUILT = "a" * 40
MOVED = "b" * 40
TAG_OBJECT = "c" * 40
TAG_OBJECT_2 = "d" * 40
REPOSITORY = "octo/app"
TAG = "v1.2.3"
REF_PATH = f"repos/{REPOSITORY}/git/ref/tags/{TAG}"
NOT_BUILT = "not the built and attested"

STUB = """#!/bin/sh
# Stub gh: `api <path>` prints $STUB_DIR/api/<path with / as _>, or fails
# like a 404; `release create` is recorded in $STUB_DIR/created. Like the
# URL gh builds from <path>, everything from the first '#' or '?' is dropped.
if [ "$1" = "api" ]; then
  path="${2%%[#?]*}"
  file="$STUB_DIR/api/$(printf '%s' "$path" | tr / _)"
  if [ -f "$file" ]; then
    cat "$file"
    exit 0
  fi
  echo "gh: Not Found (HTTP 404)" >&2
  exit 1
fi
if [ "$1 $2" = "release create" ]; then
  printf '%s\\n' "$*" >"$STUB_DIR/created"
  exit 0
fi
echo "stub gh: unexpected call: $*" >&2
exit 64
"""


def extract_step(template: Path) -> str:
    """Return the run script of the 'Create draft release' step."""
    lines = template.read_text(encoding="utf-8").splitlines()
    start = next(i for i, line in enumerate(lines) if line.strip() == STEP)
    run_at = next(i for i in range(start, len(lines)) if lines[i].strip() == "run: |")
    indent = len(lines[run_at]) - len(lines[run_at].lstrip())
    body = []
    for line in lines[run_at + 1 :]:
        if line.strip() and len(line) - len(line.lstrip()) <= indent:
            break
        body.append(line)
    width = min(len(x) - len(x.lstrip()) for x in body if x.strip())
    script = "\n".join(line[width:] for line in body) + "\n"
    return script.replace("__ARTIFACT_NAME__", "app.tar.gz")


# name -> (gh api answers, expected exit, expected output, release created)
CASES: dict[str, tuple[dict[str, str], int, str, bool]] = {
    "pass: lightweight tag at the built commit": (
        {REF_PATH: f"commit {BUILT}"},
        0,
        "",
        True,
    ),
    "pass: annotated tag at the built commit": (
        {
            REF_PATH: f"tag {TAG_OBJECT}",
            f"repos/{REPOSITORY}/git/tags/{TAG_OBJECT}": f"commit {BUILT}",
        },
        0,
        "",
        True,
    ),
    "M-05: lightweight tag moved": (
        {REF_PATH: f"commit {MOVED}"},
        1,
        NOT_BUILT,
        False,
    ),
    "M-05: annotated tag moved": (
        {
            REF_PATH: f"tag {TAG_OBJECT}",
            f"repos/{REPOSITORY}/git/tags/{TAG_OBJECT}": f"commit {MOVED}",
        },
        1,
        NOT_BUILT,
        False,
    ),
    "M-05: tag of a tag that never reaches a commit": (
        {
            REF_PATH: f"tag {TAG_OBJECT}",
            f"repos/{REPOSITORY}/git/tags/{TAG_OBJECT}": f"tag {TAG_OBJECT_2}",
            f"repos/{REPOSITORY}/git/tags/{TAG_OBJECT_2}": f"tag {TAG_OBJECT}",
        },
        1,
        NOT_BUILT,
        False,
    ),
    # R-L3: a tag name that would address another ref through the API path.
    "R-L3: '#' in the tag name truncates the API path": (
        {f"repos/{REPOSITORY}/git/ref/tags/v1.2.3": f"commit {BUILT}"},
        1,
        "is not a plain tag name",
        False,
    ),
    "R-L3: '?' in the tag name": (
        {f"repos/{REPOSITORY}/git/ref/tags/v1.2.3": f"commit {BUILT}"},
        1,
        "is not a plain tag name",
        False,
    ),
    "R-L3: '%' in the tag name": ({}, 1, "is not a plain tag name", False),
    "R-L3: '..' in the tag name": ({}, 1, "is not a plain tag name", False),
    "R-L3: empty tag name": ({}, 1, "is not a plain tag name", False),
    "pass: tag name with '/', '+', '_', and '-'": (
        {f"repos/{REPOSITORY}/git/ref/tags/rel/v1.2.3+b_1-x": f"commit {BUILT}"},
        0,
        "",
        True,
    ),
    "nothing checked: tag lookup fails": ({}, 1, "HTTP 404", False),
}
# The tag name of a case, when it is not TAG.
CASE_TAG = {
    "R-L3: '#' in the tag name truncates the API path": "v1.2.3#x",
    "R-L3: '?' in the tag name": "v1.2.3?x=1",
    "R-L3: '%' in the tag name": "v1.2.3%2F..%2Fheads%2Fmain",
    "R-L3: '..' in the tag name": "v1/../../heads/main",
    "R-L3: empty tag name": "",
    "pass: tag name with '/', '+', '_', and '-'": "rel/v1.2.3+b_1-x",
}


def main() -> int:
    """Run every case and report the ones that misbehave."""
    if sys.version_info < (3, 15):
        sys.stderr.write(f"Python 3.15 or later is required, found {sys.version}\n")
        return 1
    shell = os.environ.get("BASH_UNDER_TEST", "bash")
    if not shutil.which(shell):
        sys.stderr.write(f"{shell} is required and was not found\n")
        return 1
    template = Path(sys.argv[1]) if len(sys.argv) > 1 else TEMPLATE
    script_text = extract_step(template)
    failures = []
    with tempfile.TemporaryDirectory(prefix="release-workflow-test-") as raw:
        tmp = Path(raw)
        (tmp / "bin").mkdir()
        stub = tmp / "bin/gh"
        stub.write_text(STUB, encoding="utf-8")
        stub.chmod(stub.stat().st_mode | stat.S_IXUSR)
        script = tmp / "step.sh"
        script.write_text(script_text, encoding="utf-8")
        for index, (name, (answers, code, line, created)) in enumerate(CASES.items()):
            case_dir = tmp / f"case{index}"
            (case_dir / "api").mkdir(parents=True)
            for path, text in answers.items():
                (case_dir / "api" / path.replace("/", "_")).write_text(
                    f"{text}\n",
                    encoding="utf-8",
                )
            result = subprocess.run(
                [shell, "--noprofile", "--norc", "-eo", "pipefail", str(script)],
                cwd=case_dir,
                capture_output=True,
                text=True,
                check=False,
                env={
                    **os.environ,
                    "PATH": f"{tmp / 'bin'}{os.pathsep}{os.environ['PATH']}",
                    "STUB_DIR": str(case_dir),
                    "GH_TOKEN": "stub",
                    "TAG": CASE_TAG.get(name, TAG),
                    "REPOSITORY": REPOSITORY,
                    "BUILT_SHA": BUILT,
                },
            )
            output = result.stdout + result.stderr
            was_created = (case_dir / "created").exists()
            ok_code = result.returncode == code if code == 0 else result.returncode != 0
            if not ok_code or line not in output or was_created != created:
                failures.append(
                    f"{name}: exit {result.returncode} (expected"
                    f" {'0' if code == 0 else 'non-zero'}), release created"
                    f" {was_created} (expected {created}), expected output"
                    f" {line!r}\n{output}",
                )
    for failure in failures:
        sys.stderr.write(f"FAIL {failure}\n")
    sys.stdout.write(
        f"release workflow step: {len(CASES) - len(failures)}/{len(CASES)}"
        " cases passed\n",
    )
    return 1 if failures else 0


if __name__ == "__main__":
    raise SystemExit(main())

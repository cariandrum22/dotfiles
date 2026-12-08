#!/usr/bin/env python3
"""Behavior test for setup-release-provenance release-binding-check.sh.

Runs the template with a stub `gh` on PATH. The stub answers `auth status`
and `attestation verify ... --jq <fields>` with the tab-separated certificate
fields the check's own jq filter selects (commit, run, ref, signer), as
chosen by each case; it fails when the pinned --source-digest differs from
the attested commit, as `gh` does. The shell under test is
$BASH_UNDER_TEST (default: bash on PATH).

Usage: python3 test_setup-release-provenance__release_binding_check.py
       [TEMPLATE]
Exit 0 when every case behaves as expected, 1 otherwise.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import stat
import subprocess  # noqa: S404 - runs the checked script
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = (
    ROOT
    / "config/claudius/skills/setup-release-provenance/assets"
    / "release-binding-check.sh.template"
)
RECORD_TEMPLATE = TEMPLATE.parent / "release-binding.md.template"
COMMIT = "1" * 40
OTHER = "2" * 40
RUN = "https://github.com/octo/app/actions/runs/1/attempts/1"
REF = "refs/tags/v1.2.3"
SIGNER = "https://github.com/octo/app/.github/workflows/release.yml@refs/tags/v1.2.3"
CONFIG_TEXT = "RELEASE_CONFIG_PROFILE=release\n"
CONFIG_DIGEST = "sha256:" + hashlib.sha256(CONFIG_TEXT.encode()).hexdigest()
NOTHING = "nothing was checked"
NOT_ESTABLISHED = "release binding NOT established"
ESTABLISHED = "PASS: binding established for the checked items."

STUB = """#!/bin/sh
# Stub gh: answers from STUB_* variables set by the test.
case "$1 $2" in
"auth status") exit 0 ;;
"attestation verify") ;;
*) echo "stub gh: unexpected call: $*" >&2; exit 64 ;;
esac
file="$3"
digest=""
pinned=0
while [ "$#" -gt 0 ]; do
  case "$1" in
  --source-digest) digest="$2"; pinned=1 ;;
  esac
  shift
done
case "$file" in
*configuration*) commit="$STUB_CONFIG_COMMIT" run="$STUB_CONFIG_RUN" ;;
*) commit="$STUB_ARTIFACT_COMMIT" run="$STUB_ARTIFACT_RUN" ;;
esac
if [ "$pinned" = 1 ] && [ "$digest" != "$commit" ]; then
  echo "expected SourceRepositoryDigest $digest, got $commit" >&2
  exit 1
fi
printf '%s\\t%s\\t%s\\t%s\\n' "$commit" "$run" "$STUB_REF" "$STUB_SIGNER"
"""


def record(**fields: str) -> str:
    """Fill the record template the way instructions Step 4 does."""
    text = RECORD_TEMPLATE.read_text(encoding="utf-8").replace("__VERSION__", "v1.2.3")
    defaults = {
        "Source record": "CLM-001",
        "Verified source revision": COMMIT,
        "Verified configuration digest": CONFIG_DIGEST,
        "Configuration difference basis": "none: identical",
    }
    defaults.update(fields)
    lines = []
    for line in text.splitlines():
        for name, value in defaults.items():
            if line.startswith(f"- {name}: TODO"):
                line = f"- {name}: {value}"  # noqa: PLW2901 - rewritten line
        lines.append(line)
    return "\n".join(lines) + "\n"


def run_case(
    script: Path,
    tmp: Path,
    record_text: str | None,
    stub_env: dict[str, str],
) -> subprocess.CompletedProcess[str]:
    """Write the fixture files and run the check."""
    (tmp / "artifact.bin").write_bytes(b"artifact\n")
    (tmp / "release-configuration.txt").write_text(CONFIG_TEXT, encoding="utf-8")
    if record_text is not None:
        (tmp / "binding.md").write_text(record_text, encoding="utf-8")
    env = {
        **os.environ,
        "PATH": f"{tmp.parent / 'bin'}{os.pathsep}{os.environ['PATH']}",
        "STUB_ARTIFACT_COMMIT": COMMIT,
        "STUB_CONFIG_COMMIT": COMMIT,
        "STUB_ARTIFACT_RUN": RUN,
        "STUB_CONFIG_RUN": RUN,
        "STUB_REF": REF,
        "STUB_SIGNER": SIGNER,
        **stub_env,
    }
    return subprocess.run(
        [
            os.environ.get("BASH_UNDER_TEST", "bash"),
            str(script),
            "--artifact",
            "artifact.bin",
            "--configuration",
            "release-configuration.txt",
            "--repo",
            "octo/app",
            "--signer-workflow",
            "octo/app/.github/workflows/release.yml",
            "--source-ref",
            REF,
            "--record",
            "binding.md",
        ],
        cwd=tmp,
        capture_output=True,
        text=True,
        check=False,
        env=env,
    )


# name -> (record text or None, stub variables, exit, expected output)
CASES: dict[str, tuple[str | None, dict[str, str], int, str]] = {
    "pass": (record(), {}, 0, ESTABLISHED),
    "nothing checked: no record": (None, {}, 2, NOTHING),
    "nothing checked: unfilled template": (
        RECORD_TEMPLATE.read_text(encoding="utf-8"),
        {},
        2,
        "'Verified source revision' is not filled in",
    ),
    # M-05 (2): TODO after other text was accepted before.
    "M-05: TODO in the middle of a field": (
        record(**{"Configuration difference basis": "none: identical TODO check"}),
        {},
        2,
        "'Configuration difference basis' is not filled in",
    ),
    "M-05: TODO after the source record": (
        record(**{"Source record": "CLM-001 (TODO(user) confirm)"}),
        {},
        2,
        "'Source record' is not filled in",
    ),
    "attested commit differs": (
        record(),
        {"STUB_ARTIFACT_COMMIT": OTHER},
        1,
        NOT_ESTABLISHED,
    ),
    "artifact and configuration from different runs": (
        record(),
        {"STUB_CONFIG_RUN": RUN.replace("runs/1", "runs/2")},
        1,
        "attested by different runs",
    ),
    "configuration digest differs": (
        record(**{"Verified configuration digest": "sha256:" + "0" * 64}),
        {},
        1,
        "differs from the configuration the evidence covers",
    ),
}


def main() -> int:
    """Run every case and report the ones that misbehave."""
    if sys.version_info < (3, 15):
        sys.stderr.write(f"Python 3.15 or later is required, found {sys.version}\n")
        return 1
    if not shutil.which(os.environ.get("BASH_UNDER_TEST", "bash")):
        sys.stderr.write("bash is required and was not found\n")
        return 1
    template = Path(sys.argv[1]) if len(sys.argv) > 1 else TEMPLATE
    failures = []
    with tempfile.TemporaryDirectory(prefix="release-binding-test-") as raw:
        tmp = Path(raw)
        script = tmp / "release-binding-check.sh"
        shutil.copy(template, script)
        (tmp / "bin").mkdir()
        stub = tmp / "bin/gh"
        stub.write_text(STUB, encoding="utf-8")
        stub.chmod(stub.stat().st_mode | stat.S_IXUSR)
        for index, (name, (text, stub_env, code, line)) in enumerate(CASES.items()):
            case_dir = tmp / f"case{index}"
            case_dir.mkdir()
            result = run_case(script, case_dir, text, stub_env)
            output = result.stdout + result.stderr
            if result.returncode != code or line not in output:
                failures.append(
                    f"{name}: exit {result.returncode}, expected {code} with"
                    f" {line!r}\n{output}",
                )
    for failure in failures:
        sys.stderr.write(f"FAIL {failure}\n")
    sys.stdout.write(
        f"release-binding-check: {len(CASES) - len(failures)}/{len(CASES)}"
        " cases passed\n",
    )
    return 1 if failures else 0


if __name__ == "__main__":
    raise SystemExit(main())

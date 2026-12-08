#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-lean-lint/assets/lean-lint-check.sh.template.

lake is a stub. `lake --version` prints the line recorded from Lake 5.0.0
(`Lake version 5.0.0-src+611c117 (Lean version 4.36.0)`); the build, check,
and lint commands exit 0. Set CLAUDIUS_TEST_BASH to run with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-lean-lint/assets/lean-lint-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = """#!/bin/sh
if [ "$1" = --version ]; then
  if [ -n "$LAKE_VERSION_FAILS" ]; then echo "error: unknown toolchain" >&2; exit 1; fi
  echo "Lake version 5.0.0-src+611c117 (Lean version 4.36.0)"
fi
exit 0
"""

FAILURES: list[str] = []


def run(
    toolchain: str,
    *,
    version_fails: bool = False,
) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        (bin_dir / "lake").write_text(STUB, encoding="utf-8")
        (bin_dir / "lake").chmod(stat.S_IRWXU)
        script = repo / "lean-lint-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        (repo / "lean-toolchain").write_text(toolchain, encoding="utf-8")
        (repo / "lake-manifest.json").write_text(
            '{"version": "1.1.0", "packages": []}\n',
            encoding="utf-8",
        )
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env.pop("LEAN_LINT_ALLOW_NO_DRIVER", None)
        if version_fails:
            env["LAKE_VERSION_FAILS"] = "1"
        return subprocess.run(
            [BASH, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )


def expect(
    name: str,
    result: subprocess.CompletedProcess[str],
    code: int,
    text: str,
) -> None:
    output = result.stdout + result.stderr
    if result.returncode != code or text not in output:
        FAILURES.append(
            f"{name}: expected exit {code} with {text!r}, got {result.returncode}:\n{output}",
        )
    else:
        print(f"ok - {name}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    passed = "lean-lint-check: build (warnings as failures) and lint passed."
    expect(
        "pass: leanprover/lean4:v4.36.0",
        run("leanprover/lean4:v4.36.0\n"),
        0,
        passed,
    )
    # L-01: a pin without 'v' is compared too.
    expect(
        "L-01 pass: leanprover/lean4:4.36.0",
        run("leanprover/lean4:4.36.0\n"),
        0,
        passed,
    )
    expect(
        "L-01 mismatch without v",
        run("leanprover/lean4:4.12.0\n"),
        1,
        "lean-toolchain pins 4.12.0 but lake runs Lean 4.36.0; nothing was checked",
    )
    expect(
        "mismatch with v",
        run("leanprover/lean4:v4.12.0-rc1\n"),
        1,
        "lean-toolchain pins 4.12.0-rc1",
    )
    # L-01: a failing `lake --version` ends with a message, not silently.
    expect(
        "L-01 lake --version fails",
        run("leanprover/lean4:v4.36.0\n", version_fails=True),
        1,
        "'lake --version' failed: error: unknown toolchain",
    )
    expect(
        "nightly is not compared",
        run("leanprover/lean4:nightly-2026-11-01\n"),
        0,
        "pins leanprover/lean4:nightly-2026-11-01; lake runs Lean 4.36.0 (not compared)",
    )
    expect("empty toolchain", run("\n"), 1, "lean-toolchain is empty")

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all lean-lint-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

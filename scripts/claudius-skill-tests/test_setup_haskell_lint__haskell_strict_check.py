#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-haskell-lint/assets/haskell-strict-check.sh.template.

cabal and stack are stubs that record their arguments and exit 0, as a
successful build does. The test checks which project files the gate accepts
and that it passes the strict options. Set CLAUDIUS_TEST_BASH to run the
script with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SKILL = REPO / "config/claudius/skills/setup-haskell-lint/assets"
TEMPLATE = SKILL / "haskell-strict-check.sh.template"
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = '#!/bin/sh\necho "$(basename "$0") $*" >>"$STUB_LOG"\nexit 0\n'

FAILURES: list[str] = []


def run(files: dict[str, str]) -> tuple[subprocess.CompletedProcess[str], str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        for name in ("cabal", "stack"):
            (bin_dir / name).write_text(STUB, encoding="utf-8")
            (bin_dir / name).chmod(stat.S_IRWXU)
        script = repo / "haskell-strict-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for name, text in files.items():
            (repo / name).write_text(text, encoding="utf-8")
        log = root / "calls.log"
        log.write_text("", encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["STUB_LOG"] = str(log)
        env.pop("HASKELL_BUILD_TOOL", None)
        result = subprocess.run(
            [BASH, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        return result, log.read_text(encoding="utf-8")


def expect(
    name: str,
    outcome: tuple[subprocess.CompletedProcess[str], str],
    code: int,
    text: str,
) -> None:
    result, calls = outcome
    output = result.stdout + result.stderr + calls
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
    cabal_template = (SKILL / "cabal.project.template").read_text(encoding="utf-8")
    stack_template = "resolver: lts-24.0\npackages: [.]\n" + (
        SKILL / "stack-ghc-options.yaml.template"
    ).read_text(encoding="utf-8")

    expect(
        "pass: cabal.project template",
        run({"cabal.project": cabal_template}),
        0,
        "cabal build all --enable-tests --enable-benchmarks --builddir=dist-newstyle/strict-check "
        "--ghc-options=-Werror --ghc-options=-fforce-recomp",
    )
    expect(
        "pass: stack.yaml template",
        run({"stack.yaml": stack_template}),
        0,
        "haskell-strict-check: all local components built without warnings.",
    )

    # M-07 item 2: a flag in a trailing comment is not a warning set.
    expect(
        "M-07.2 cabal trailing comment",
        run({"cabal.project": "packages: . -- -Wall\n"}),
        1,
        "cabal.project does not set -Wall for the local packages.",
    )
    expect(
        "M-07.2 cabal full-line comment",
        run({"cabal.project": "packages: .\n-- ghc-options: -Wall\n"}),
        1,
        "cabal.project does not set -Wall",
    )
    expect(
        "M-07.2 stack trailing comment",
        run({"stack.yaml": "resolver: lts-24.0\npackages: [.] # -Wall\n"}),
        1,
        "stack.yaml does not set -Wall",
    )
    expect("no project file", run({}), 1, "neither cabal.project nor stack.yaml found")

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all haskell-strict-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

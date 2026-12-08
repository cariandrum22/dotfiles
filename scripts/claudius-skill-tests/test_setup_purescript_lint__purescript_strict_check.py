#!/usr/bin/env python3
# ruff: noqa: E501, PLR2004, S108, S404
"""Behavior test of setup-purescript-lint/assets/purescript-strict-check.sh.template.

spago and psa are stubs that record their arguments and exit 0. The test
checks the arguments the gate passes, in particular that the output directory
stays one argument when TMPDIR contains a space. Set CLAUDIUS_TEST_BASH to run
the script with another bash.
"""

import os
import shlex
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO
    / "config/claudius/skills/setup-purescript-lint/assets/purescript-strict-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

# Prints each argument on its own line, so a split argument is visible.
STUB = (
    '#!/bin/sh\nfor a in "$@"; do printf "arg:%s\\n" "$a"; done >>"$STUB_LOG"\nexit 0\n'
)

FAILURES: list[str] = []


def run(project: str) -> tuple[subprocess.CompletedProcess[str], list[str]]:
    with tempfile.TemporaryDirectory(prefix="purs strict ") as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        tmp = root / "tmp with space"
        for path in (repo, bin_dir, tmp):
            path.mkdir()
        for name in ("spago", "psa"):
            (bin_dir / name).write_text(STUB, encoding="utf-8")
            (bin_dir / name).chmod(stat.S_IRWXU)
        script = repo / "purescript-strict-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        if project:
            (repo / project).write_text("{}\n", encoding="utf-8")
        log = root / "calls.log"
        log.write_text("", encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["STUB_LOG"] = str(log)
        env["TMPDIR"] = str(tmp)
        env.pop("PURESCRIPT_BUILD_TOOL", None)
        env.pop("PURESCRIPT_STRICT_PSA_ARGS", None)
        result = subprocess.run(
            [BASH, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        args = [line[4:] for line in log.read_text(encoding="utf-8").splitlines()]
        return result, args


def check(name: str, condition: bool, detail: str) -> None:  # noqa: FBT001
    if condition:
        print(f"ok - {name}")
    else:
        FAILURES.append(f"{name}: {detail}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1

    result, args = run("spago.yaml")
    # M-07 item 4: --output is one argument even under a TMPDIR with a space.
    check(
        "M-07.4 spago.yaml with a space in TMPDIR",
        result.returncode == 0
        and args[:4] == ["build", "--strict", "--pedantic-packages", "--output"]
        and len(args) == 5
        and "tmp with space/purescript-strict." in args[4],
        f"exit {result.returncode}, args {args}\n{result.stderr}",
    )

    result, args = run("spago.dhall")
    purs_args = args[2].split() if len(args) == 3 else []
    check(
        "M-07.4 spago.dhall builds outside a TMPDIR with a space",
        result.returncode == 0
        and args[:2] == ["build", "--purs-args"]
        and purs_args[:3] == ["--strict", "--censor-lib", "--output"]
        and len(purs_args) == 4
        and purs_args[3].startswith("/tmp/purescript-strict."),
        f"exit {result.returncode}, args {shlex.join(args)}\n{result.stderr}",
    )

    result, _ = run("")
    check(
        "no build tool detected",
        result.returncode == 1 and "unable to detect" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all purescript-strict-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

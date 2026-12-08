#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-python-lint/assets/python-lint-check.sh.template.

ruff and mypy are stubs that print output recorded from ruff 0.15.14 and
mypy 1.20.1. The fixture's pyproject.toml carries a marker that selects the
recorded case. Set CLAUDIUS_TEST_BASH to run the script with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO
    / "config/claudius/skills/setup-python-lint/assets/python-lint-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

# Recorded: with `[tool.ruff.format] exclude = ["*"]` ruff 0.15.14 prints
# nothing for `ruff format --check` and exits 0, while `ruff check
# --show-files` still lists the files.
RUFF = r"""#!/bin/sh
case "$1 $2" in
"check --show-files") echo "$PWD/pkg/a.py"; echo "$PWD/pyproject.toml" ;;
"check --no-fix") echo "All checks passed!" ;;
"format --check")
  if grep -q 'case=format-excludes-all' pyproject.toml; then exit 0; fi
  echo "1 file already formatted" ;;
*) exit 2 ;;
esac
"""

MYPY = r"""#!/bin/sh
if grep -q 'case=mypy-zero' pyproject.toml; then
  echo "Success: no issues found in 0 source files"
elif grep -q 'case=mypy-silent' pyproject.toml; then
  :
else
  echo "Success: no issues found in 1 source file"
fi
"""

FAILURES: list[str] = []


def run(gate: str, case: str = "") -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        (repo / "pkg").mkdir(parents=True)
        bin_dir.mkdir()
        for name, text in (("ruff", RUFF), ("mypy", MYPY)):
            (bin_dir / name).write_text(text, encoding="utf-8")
            (bin_dir / name).chmod(stat.S_IRWXU)
        script = repo / "python-lint-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        (repo / "pyproject.toml").write_text(
            f'# case={case}\n[project]\nname = "x"\nversion = "0"\n',
            encoding="utf-8",
        )
        (repo / "pkg/a.py").write_text("x = 1\n", encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env.pop("PYTHON_LINT_RUNNER", None)
        return subprocess.run(
            [BASH, str(script), gate],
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
    for gate in ("ruff-check", "ruff-format-check", "mypy-check"):
        expect(f"pass: {gate}", run(gate), 0, f"python-lint-check: {gate} passed.")

    # C-14: a format run that checked no file, and mypy over 0 source files.
    expect(
        "C-14 ruff format excludes every file",
        run("ruff-format-check", "format-excludes-all"),
        1,
        "ruff format --check reported no formatted file, so nothing was checked.",
    )
    expect(
        "C-14 mypy checked 0 source files",
        run("mypy-check", "mypy-zero"),
        1,
        "mypy did not report checking at least one source file",
    )
    expect(
        "C-14 mypy printed no summary",
        run("mypy-check", "mypy-silent"),
        1,
        "mypy did not report checking at least one source file",
    )
    expect(
        "unknown gate",
        run("lint"),
        1,
        "expected one of: ruff-check, ruff-format-check, mypy-check.",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all python-lint-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

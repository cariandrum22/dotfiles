#!/usr/bin/env python3
# ruff: noqa: E501, PLR2004, S404
"""Behavior test of setup-tofu-project/assets/tftpl/tftpl-validate.sh.template.

tofu is a stub: `tofu -chdir=<dir> console` reads the expression from
standard input, records it, and fails when the template file named in it
contains BROKEN. Set CLAUDIUS_TEST_BASH to run with another bash (C-15: the
script must run on macOS /bin/bash 3.2, which has no mapfile).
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
    / "config/claudius/skills/setup-tofu-project/assets/tftpl/tftpl-validate.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = r"""#!/bin/sh
expr="$(cat)"
echo "$expr" >>"$STUB_LOG"
file="$(printf '%s' "$expr" | sed -n 's/^templatefile("\([^"]*\)".*/\1/p')"
if grep -q BROKEN "$file"; then echo "Error: Invalid template" >&2; exit 1; fi
exit 0
"""

FAILURES: list[str] = []


def run(
    files: dict[str, str],
    *,
    git: bool = True,
) -> tuple[subprocess.CompletedProcess[str], str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        (repo / "scripts").mkdir(parents=True)
        bin_dir.mkdir()
        (bin_dir / "tofu").write_text(STUB, encoding="utf-8")
        (bin_dir / "tofu").chmod(stat.S_IRWXU)
        script = repo / "scripts/tftpl-validate.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for name, text in files.items():
            path = repo / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8")
        env = {
            k: v for k, v in os.environ.items() if not k.startswith(("GIT_", "TFTPL_"))
        }
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True, env=env)
            subprocess.run(["git", "add", "-A"], cwd=repo, check=True, env=env)
        log = root / "calls.log"
        log.write_text("", encoding="utf-8")
        env["STUB_LOG"] = str(log)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        result = subprocess.run(
            [BASH, str(script)],
            cwd=repo / "scripts",
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        return result, log.read_text(encoding="utf-8")


def check(name: str, condition: bool, detail: str) -> None:  # noqa: FBT001
    if condition:
        print(f"ok - {name}")
    else:
        FAILURES.append(f"{name}: {detail}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    files = {
        "tftpl.vars.json": "{}\n",
        "modules/a/user-data.tftpl": "hello\n",
        "modules/b/config file.tftpl": "x\n",
    }
    # C-15: the tracked-file list is read without mapfile.
    result, calls = run(files)
    check(
        "C-15 every tracked template is rendered",
        result.returncode == 0
        and calls.count("templatefile(") == 2
        and "modules/b/config file.tftpl" in calls,
        f"exit {result.returncode}\n{result.stderr}\n{calls}",
    )

    result, _ = run({**files, "modules/a/user-data.tftpl": "BROKEN\n"})
    check(
        "render failure",
        result.returncode == 1 and "failed to render" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    result, _ = run({"modules/a/user-data.tftpl": "x\n"})
    check(
        "missing variables file",
        result.returncode == 1 and "no variables file" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    result, _ = run({"README.md": "x\n"})
    check(
        "no template",
        result.returncode == 1 and "no tracked .tftpl files" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    result, _ = run(files, git=False)
    check(
        "not a git work tree",
        result.returncode == 1 and "not inside a git work tree" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all tftpl-validate cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

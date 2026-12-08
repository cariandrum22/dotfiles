#!/usr/bin/env python3
# ruff: noqa: E501, S404, TRY003
"""Behavior test of the `_meta-fmt` recipe in setup-just/assets/lint/recipes.just.template.

The recipe body is a bash script. The test extracts it as `just` would
(dedent, `{{ just_executable() }}` and `{{ mode }}` substituted) and runs it
with a stub `just` that records which file it was asked to check. Set
CLAUDIUS_TEST_BASH to run the body with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = REPO / "config/claudius/skills/setup-just/assets/lint/recipes.just.template"
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = (
    '#!/bin/sh\necho "$2" >>"$STUB_LOG"\ngrep -q UNFORMATTED "$2" && exit 1\nexit 0\n'
)

FAILURES: list[str] = []


def recipe_body(just: str) -> str:
    lines = TEMPLATE.read_text(encoding="utf-8").splitlines()
    start = lines.index("_meta-fmt mode:") + 1
    body = []
    for line in lines[start:]:
        if line and not line.startswith("    "):
            break
        body.append(line[4:])
    text = "\n".join(body) + "\n"
    for key, value in (("{{ just_executable() }}", just), ("{{ mode }}", "--check")):
        if key not in text:
            raise SystemExit(f"precondition failed: {key} not in the recipe")
        text = text.replace(key, value)
    return text


def run(files: dict[str, str]) -> tuple[subprocess.CompletedProcess[str], list[str]]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        repo.mkdir()
        stub = root / "just"
        stub.write_text(STUB, encoding="utf-8")
        stub.chmod(stat.S_IRWXU)
        script = root / "meta-fmt.sh"
        script.write_text(recipe_body(str(stub)), encoding="utf-8")
        for name, text in files.items():
            path = repo / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8")
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        subprocess.run(["git", "init", "-q"], cwd=repo, check=True, env=env)
        subprocess.run(["git", "add", "-A"], cwd=repo, check=True, env=env)
        log = root / "calls.log"
        log.write_text("", encoding="utf-8")
        env["STUB_LOG"] = str(log)
        result = subprocess.run(
            [BASH, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        return result, sorted(log.read_text(encoding="utf-8").split())


def check(name: str, condition: bool, detail: str) -> None:  # noqa: FBT001
    if condition:
        print(f"ok - {name}")
    else:
        FAILURES.append(f"{name}: {detail}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    # L-03: Justfile and .justfile (any case, any directory) are checked.
    files = {
        "Justfile": "x:\n",
        "tools/.justfile": "x:\n",
        "sub/JUSTFILE": "x:\n",
        "mod/build.just": "x:\n",
        "docs/notjustfile": "x:\n",
    }
    result, checked = run(files)
    expected = ["Justfile", "mod/build.just", "sub/JUSTFILE", "tools/.justfile"]
    check(
        "L-03 Justfile and .justfile are checked",
        result.returncode == 0 and checked == expected,
        f"exit {result.returncode}, checked {checked}\n{result.stderr}",
    )

    result, checked = run({"justfile": "x:\n", "sub/.Justfile": "UNFORMATTED\n"})
    check(
        "drift in .Justfile fails",
        result.returncode == 1 and "sub/.Justfile" in checked,
        f"exit {result.returncode}, checked {checked}\n{result.stderr}",
    )

    result, _ = run({"README.md": "x\n"})
    check(
        "no justfile",
        result.returncode == 1 and "no tracked justfile found" in result.stderr,
        f"exit {result.returncode}\n{result.stderr}",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all recipes.just cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

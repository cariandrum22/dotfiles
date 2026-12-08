#!/usr/bin/env python3
# ruff: noqa: ANN001, ARG005, C901, E501, PLR0913, PLR0915, S404, TRY003
"""Behavior test of setup-c-lint/assets/clang-tidy-check.sh.template.

clang-tidy is a stub that prints output recorded from clang-tidy 21.1.8
(`--version` and `--verify-config`) and reports no finding for each file.
jq is the real parser and must be on PATH. Set CLAUDIUS_TEST_BASH to run the
script with another bash.
"""

import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-c-lint/assets/clang-tidy-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = """#!/bin/sh
case "$1" in
--version)
  echo "LLVM (http://llvm.org/):"
  echo "  LLVM version 21.1.8"
  echo "  Optimized build."
  exit 0 ;;
--config-file=*)
  if [ "$2" = --verify-config ]; then echo "No config errors detected."; exit 0; fi ;;
esac
exit 0
"""

SYSTEM_TOOLS = (
    "bash",
    "cat",
    "comm",
    "dirname",
    "basename",
    "getconf",
    "git",
    "grep",
    "mktemp",
    "rm",
    "sed",
    "sort",
    "xargs",
    "sh",
    "tr",
)

FAILURES: list[str] = []


def run(
    entries,
    *,
    args=(),
    git=True,
    omit_jq=False,
    extra=None,
    cwd=".",
) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        (repo / "src/lib").mkdir(parents=True)
        (repo / "build").mkdir()
        (repo / "scripts").mkdir()
        bin_dir.mkdir()
        (bin_dir / "clang-tidy").write_text(STUB, encoding="utf-8")
        (bin_dir / "clang-tidy").chmod(stat.S_IRWXU)
        script = repo / "scripts/clang-tidy-check.sh"
        script.write_text(
            TEMPLATE
            .read_text(encoding="utf-8")
            .replace("{{LLVM_MAJOR}}", "21")
            .replace("{{BUILD_DIR}}", "build"),
            encoding="utf-8",
        )
        (repo / ".clang-tidy").write_text('Checks: "-*,bugprone-*"\n', encoding="utf-8")
        (repo / "src/main.c").write_text(
            "int main(void) { return 0; }\n",
            encoding="utf-8",
        )
        (repo / "src/lib/util.c").write_text(
            "int util(void) { return 1; }\n",
            encoding="utf-8",
        )
        database = entries(repo) if callable(entries) else entries
        text = database if isinstance(database, str) else json.dumps(database)
        (repo / "build/compile_commands.json").write_text(text, encoding="utf-8")
        if extra:
            extra(repo, root)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "-A"], cwd=repo, check=True)
        env = dict(os.environ)
        path = env.get("PATH", "")
        if omit_jq:
            sysbin = root / "sysbin"
            sysbin.mkdir()
            for name in SYSTEM_TOOLS:
                found = shutil.which(name)
                if found is None:
                    raise SystemExit(f"precondition: {name} not on PATH")
                (sysbin / name).symlink_to(found)
            path = str(sysbin)
        env["PATH"] = f"{bin_dir}{os.pathsep}{path}"
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        env.pop("CLANG_TIDY_BUILD_DIR", None)
        resolved_args = [a(repo) if callable(a) else a for a in args]
        return subprocess.run(
            [BASH, str(script), *resolved_args],
            cwd=repo / cwd,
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


def own_directories(repo: Path) -> list[dict[str, str]]:
    # Each "file" is relative to its own "directory", as Meson and Bear write it.
    return [
        {"directory": str(repo / "src"), "file": "main.c", "command": "cc -c main.c"},
        {
            "directory": str(repo / "src/lib"),
            "file": "util.c",
            "command": "cc -c util.c",
        },
    ]


def main() -> int:
    for tool in ("git", "jq"):
        if shutil.which(tool) is None:
            sys.stderr.write(f"precondition failed: {tool} is not on PATH\n")
            return 1

    expect(
        "pass: file relative to its own directory (L-03)",
        run(own_directories),
        0,
        "clang-tidy-check: 2 translation unit(s) analysed (clang-tidy 21), no findings.",
    )

    def build_relative(repo: Path) -> list[dict[str, str]]:
        return [
            {"directory": ".", "file": "../src/main.c"},
            {"directory": str(repo / "build"), "file": str(repo / "src/lib/util.c")},
        ]

    expect(
        "pass: relative directory and absolute file",
        run(build_relative),
        0,
        "no findings.",
    )

    # C-13 item 2: an absolute path argument must be compared, not dropped.
    def only_main(repo: Path) -> list[dict[str, str]]:
        return [{"directory": str(repo / "src"), "file": "main.c"}]

    expect(
        "C-13.2 absolute path argument missing from the database",
        run(only_main, args=(lambda repo: str(repo / "src/lib/util.c"),)),
        1,
        "not in the database: ",
    )
    expect(
        "C-13.2 absolute path argument in the database",
        run(only_main, args=(lambda repo: str(repo / "src/main.c"),)),
        0,
        "1 translation unit(s) analysed",
    )
    expect(
        "C-13.2 source that does not exist",
        run(own_directories, args=("src/gone.c",)),
        1,
        "source file src/gone.c does not exist.",
    )

    # R-L4: a relative argument is resolved from the caller's directory.
    expect(
        "R-L4 relative argument from a subdirectory",
        run(own_directories, args=("lib/util.c",), cwd="src"),
        0,
        "1 translation unit(s) analysed",
    )
    expect(
        "R-L4 relative argument from a subdirectory, not in the database",
        run(only_main, args=("lib/util.c",), cwd="src"),
        1,
        "not in the database: ",
    )

    def stale(repo: Path) -> list[dict[str, str]]:
        return [
            *own_directories(repo),
            {"directory": str(repo / "src"), "file": "removed.c"},
        ]

    expect(
        "C-13.2 stale database entry",
        run(stale),
        1,
        "does not exist; the database is stale",
    )

    # L-03: resolving against the database directory would miss these.
    def wrong_base(repo: Path) -> list[dict[str, str]]:
        return [{"directory": str(repo / "src"), "file": "main.c"}]

    expect(
        "L-03 source missing from the database",
        run(wrong_base),
        1,
        "source files are missing from build/compile_commands.json",
    )

    expect(
        "malformed database",
        run('[{"directory": "/x"'),
        1,
        "cannot read build/compile_commands.json",
    )
    expect("empty database", run("[]"), 1, "not a non-empty JSON array")
    expect(
        "entry without file",
        run(lambda repo: [{"directory": str(repo)}]),
        1,
        'an entry lacks a string "directory" or "file"',
    )

    # C-13 item 1: a failing `git rev-parse` must stop the gate.
    expect(
        "C-13.1 not a git work tree",
        run(own_directories, git=False),
        1,
        "FAIL: not inside a git work tree.",
    )
    expect("jq missing", run(own_directories, omit_jq=True), 1, "jq not found on PATH")

    def no_sources(repo: Path, root: Path) -> None:
        del root
        shutil.rmtree(repo / "src")

    expect(
        "nothing to analyse",
        run(lambda repo: [{"directory": "/", "file": "x.c"}], extra=no_sources),
        1,
        "no tracked C or C++ source files to analyse.",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all clang-tidy-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

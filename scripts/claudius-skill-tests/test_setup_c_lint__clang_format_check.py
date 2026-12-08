#!/usr/bin/env python3
# ruff: noqa: ANN001, C901, E501, S404
"""Behavior test of setup-c-lint/assets/clang-format-check.sh.template.

clang-format is a stub that prints output recorded from clang-format 21.1.8:
the version line, an excerpt of `--dump-config` (the resolved
`DisableFormat` value), the `--verbose --dry-run --Werror` lines, and
`<file>: No such file or directory` with exit 1 for a missing file. Which
recorded output it prints depends on markers in the fixture files. Set
CLAUDIUS_TEST_BASH to run the script with another bash.
"""

import os
import shutil
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-c-lint/assets/clang-format-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

# Recorded: `clang-format --dump-config` resolves `DisableFormat: True`,
# `yes`, and `ON` (also in a `Language: Cpp` section) to `true`.
STUB = r"""#!/bin/sh
style=""
dump=0
files=""
for arg in "$@"; do
  case "$arg" in
  --version) echo "clang-format version 21.1.8"; exit 0 ;;
  --style=*) style="${arg#--style=}" ;;
  --dump-config) dump=1 ;;
  --assume-filename=* | --verbose | --dry-run | --Werror) ;;
  -*) echo "stub: unexpected option $arg" >&2; exit 2 ;;
  *) files="$files $arg" ;;
  esac
done
case "$style" in
file:/*/.clang-format) ;;
*) echo "stub: style is not pinned to the root file: '$style'" >&2; exit 2 ;;
esac
path="${style#file:}"
if [ "$dump" -eq 1 ]; then
  echo "---"
  echo "Language:        C"
  echo "AccessModifierOffset: -2"
  if grep -Eiq 'DisableFormat:[[:space:]]*(true|yes|on)' "$path"; then
    echo "DisableFormat:   true"
  else
    echo "DisableFormat:   false"
  fi
  exit 0
fi
total=0
for f in $files; do total=$((total + 1)); done
i=0
status=0
for f in $files; do
  i=$((i + 1))
  if [ ! -f "$f" ]; then
    echo "$f: No such file or directory" >&2
    exit 1
  fi
  if [ -f .clang-format-ignore ] && grep -qx '\*' .clang-format-ignore; then
    continue
  fi
  echo "Formatting [$i/$total] $f" >&2
  if grep -q 'MISFORMATTED' "$f"; then
    echo "$f:1:11: error: code should be clang-formatted [-Wclang-format-violations]" >&2
    status=1
  fi
done
exit "$status"
"""

FAILURES: list[str] = []


def run(
    setup,
    *,
    git: bool = True,
    args: tuple[str, ...] = (),
    cwd: str = ".",
) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        (bin_dir / "clang-format").write_text(STUB, encoding="utf-8")
        (bin_dir / "clang-format").chmod(stat.S_IRWXU)
        script = repo / "scripts/clang-format-check.sh"
        script.parent.mkdir()
        script.write_text(
            TEMPLATE.read_text(encoding="utf-8").replace("{{LLVM_MAJOR}}", "21"),
            encoding="utf-8",
        )
        (repo / ".clang-format").write_text(
            "BasedOnStyle: LLVM\nColumnLimit: 100\n",
            encoding="utf-8",
        )
        (repo / "src").mkdir()
        (repo / "src/a.c").write_text(
            "int main(void) { return 0; }\n",
            encoding="utf-8",
        )
        (repo / "src/b.h").write_text("int b(void);\n", encoding="utf-8")
        setup(repo)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "-A"], cwd=repo, check=True)
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        for key in ("GIT_DIR", "GIT_WORK_TREE"):
            env.pop(key, None)
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        return subprocess.run(
            [BASH, str(script), *args],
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


def write(repo: Path, name: str, text: str) -> None:
    path = repo / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def main() -> int:
    if shutil.which("git") is None or not TEMPLATE.is_file():
        sys.stderr.write("precondition failed: git or the template is missing\n")
        return 1

    expect(
        "pass",
        run(lambda _: None),
        0,
        "2 of 2 file(s) checked against .clang-format (clang-format 21)",
    )

    # R-L4: a relative argument is resolved from the caller's directory.
    expect(
        "R-L4 relative argument from a subdirectory",
        run(lambda _: None, args=("a.c",), cwd="src"),
        0,
        "1 of 1 file(s) checked against .clang-format",
    )

    # C-13 item 1: a failing `git rev-parse` must stop the gate.
    expect(
        "C-13.1 not a git work tree",
        run(lambda _: None, git=False),
        1,
        "FAIL: not inside a git work tree.",
    )

    # M-07 item 1: DisableFormat in other spellings and sections.
    for spelling in (
        "DisableFormat: True",
        "DisableFormat: yes",
        "---\nLanguage: Cpp\nDisableFormat: ON\n...",
    ):

        def disabled(repo: Path, spelling: str = spelling) -> None:
            write(repo, ".clang-format", f"BasedOnStyle: LLVM\n{spelling}\n")

        expect(
            f"M-07.1 {spelling.splitlines()[-2] if '---' in spelling else spelling}",
            run(disabled),
            1,
            ".clang-format sets DisableFormat for probe.c",
        )

    # M-07 item 1: nested style files.
    def nested(repo: Path) -> None:
        write(repo, "src/vendor/.clang-format", "DisableFormat: true\n")

    expect(
        "M-07.1 nested .clang-format",
        run(nested),
        1,
        "nested style file: src/vendor/.clang-format",
    )

    def nested_underscore(repo: Path) -> None:
        write(repo, "src/_clang-format", "BasedOnStyle: Google\n")

    expect(
        "M-07.1 nested _clang-format",
        run(nested_underscore),
        1,
        "nested style file: src/_clang-format",
    )

    def ignore_all(repo: Path) -> None:
        write(repo, ".clang-format-ignore", "*\n")

    expect(
        "every file ignored",
        run(ignore_all),
        1,
        ".clang-format-ignore skips all 2 file(s); nothing was checked.",
    )

    def drift(repo: Path) -> None:
        write(repo, "src/a.c", "int main(void){return 0;} /* MISFORMATTED */\n")

    expect(
        "formatting drift",
        run(drift),
        1,
        "formatting drift or a clang-format error",
    )

    def no_root(repo: Path) -> None:
        (repo / ".clang-format").unlink()

    expect(
        "no root .clang-format",
        run(no_root),
        1,
        "no .clang-format in the repository root",
    )

    def no_sources(repo: Path) -> None:
        shutil.rmtree(repo / "src")

    expect(
        "nothing to check",
        run(no_sources),
        1,
        "no tracked C or C++ files to check.",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all clang-format-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

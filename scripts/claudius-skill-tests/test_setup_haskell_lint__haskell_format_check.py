#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-haskell-lint/assets/haskell-format-check.sh.template.

ormolu is a stub that records its arguments and prints output recorded from
ormolu 0.8.0.2 (`--mode check`): nothing with exit 0 for formatted files,
the file name and a diff with exit 100 for a file that is not formatted, and
a parse error with exit 3 for a file that does not parse. Which output it
prints depends on markers in the fixture files. Set CLAUDIUS_TEST_BASH to
run the script with another bash.

R-M7: this template had no behavior test.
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
    REPO
    / "config/claudius/skills/setup-haskell-lint/assets/haskell-format-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = r"""#!/bin/sh
echo "ormolu $*" >>"$STUB_LOG"
[ "$1" = --mode ] && [ "$2" = check ] || { echo "stub: unexpected argv: $*" >&2; exit 2; }
shift 2
status=0
for f in "$@"; do
  if grep -q 'f=1' "$f"; then
    printf '%s\n@@ -1,4 +1,5 @@\n  module B where\n- f  ::  Int\n- f=1\n\n+ f :: Int\n+ f = 1\n+\n' "$f" >&2
    [ "$status" -eq 0 ] && status=100
  elif grep -q 'f = ($' "$f"; then
    printf '%s:3:1\n  The GHC parser (in Haddock mode) failed:\n  [GHC-58481] parse error (possibly incorrect indentation or mismatched brackets)\n' "$f" >&2
    status=3
  fi
done
exit "$status"
"""

GOOD = "module A where\n\nf :: Int\nf = 1\n"
BAD = "module B where\nf  ::  Int\nf=1\n"
BROKEN = "module C where\nf = (\n"

FAILURES: list[str] = []


def link_tools(bin_dir: Path, tools: tuple[str, ...]) -> None:
    """Put only these tools on PATH; a missing one fails the precondition."""
    for tool in tools:
        found = shutil.which(tool)
        if found is None:
            sys.stderr.write(f"precondition failed: {tool} not found\n")
            raise SystemExit(1)
        (bin_dir / tool).symlink_to(found)


def write_files(repo: Path, files: dict[str, str | None]) -> None:
    """Write each file, or delete it when its text is None."""
    for name, text in files.items():
        path = repo / name
        if text is None:
            path.unlink()
            continue
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")


def run(
    files: dict[str, str | None],
    *,
    git: bool = True,
    stub: bool = True,
    after_add: dict[str, str | None] | None = None,
) -> tuple[subprocess.CompletedProcess[str], str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        # Only the stubbed tools and git: a real ormolu must not be found.
        link_tools(bin_dir, ("git", "grep") if stub else ("git",))
        if stub:
            (bin_dir / "ormolu").write_text(STUB, encoding="utf-8")
            (bin_dir / "ormolu").chmod(stat.S_IRWXU)
        script = root / "haskell-format-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        write_files(repo, files)
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True, env=env)
            subprocess.run(["git", "add", "-A"], cwd=repo, check=True, env=env)
        write_files(repo, after_add or {})
        log = root / "calls.log"
        log.write_text("", encoding="utf-8")
        env["PATH"] = str(bin_dir)
        env["STUB_LOG"] = str(log)
        result = subprocess.run(
            [shutil.which(BASH) or BASH, str(script)],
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
    texts: tuple[str, ...],
) -> None:
    result, calls = outcome
    output = result.stdout + result.stderr + calls
    missing = [text for text in texts if text not in output]
    if result.returncode != code or missing:
        FAILURES.append(
            f"{name}: expected exit {code} with {missing!r}, got {result.returncode}:\n{output}",
        )
    else:
        print(f"ok - {name}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    expect(
        "pass: every tracked and untracked source, ignored and deleted files left out",
        run(
            {
                "src/A.hs": GOOD,
                "src/A.hs-boot": "module A where\n",
                "src/Sig.hsig": "signature Sig where\n",
                "Gone.hs": GOOD,
                "build/Gen.hs": BAD,
                ".gitignore": "build/\n",
            },
            after_add={"Gone.hs": None, "New.hs": GOOD},
        ),
        0,
        (
            "haskell-format-check: 4 files match the Ormolu style.",
            "ormolu --mode check New.hs src/A.hs src/A.hs-boot src/Sig.hsig\n",
        ),
    )
    outcome = run({"A.hs": GOOD, "B.hs": BAD})
    expect(
        "Ormolu diff (exit 100)",
        outcome,
        1,
        (
            "B.hs\n@@ -1,4 +1,5 @@",
            "run 'ormolu --mode inplace' on the files above",
            "haskell-format-check: FAIL: formatting differs from the Ormolu style.",
        ),
    )
    expect(
        "unexpected non-zero exit (parse error)",
        run({"A.hs": GOOD, "C.hs": BROKEN}),
        1,
        (
            "[GHC-58481] parse error",
            "haskell-format-check: FAIL: ormolu exited with status 3",
        ),
    )
    expect(
        "ormolu missing",
        run({"A.hs": GOOD}, stub=False),
        1,
        ("haskell-format-check: FAIL: ormolu not found on PATH.",),
    )
    expect(
        "not a git repository",
        run({"A.hs": GOOD}, git=False),
        1,
        ("haskell-format-check: FAIL: not inside a git work tree",),
    )
    expect(
        "zero Haskell files: nothing was checked",
        run({"README.md": "x\n", "build/Gen.hs": GOOD, ".gitignore": "build/\n"}),
        1,
        (
            "haskell-format-check: FAIL: no Haskell source files found, so nothing was checked.",
        ),
    )
    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all haskell-format-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

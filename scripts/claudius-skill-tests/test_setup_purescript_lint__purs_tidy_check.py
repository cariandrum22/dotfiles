#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-purescript-lint/assets/purs-tidy-check.sh.template.

purs-tidy is a stub that prints the messages of purs-tidy's `check` command
(bin/src/Main.purs): "All files are formatted." with exit 0, or "Some files
are not formatted:" and the files with exit 1. Set CLAUDIUS_TEST_BASH to run
the script with another bash.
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
    / "config/claudius/skills/setup-purescript-lint/assets/purs-tidy-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = r"""#!/bin/sh
[ "$1" = check ] || exit 2
shift
echo "$*" >"$STUB_ARGS"
bad=""
for f in "$@"; do
  if grep -q UNFORMATTED "$f"; then bad="$bad $f"; fi
done
if [ -n "$bad" ]; then
  echo "Some files are not formatted:"
  for f in $bad; do echo "  $f"; done
  exit 1
fi
if grep -q SILENT "$STUB_MODE" 2>/dev/null; then exit 0; fi
echo "All files are formatted."
"""

FAILURES: list[str] = []


def run(
    files: dict[str, str],
    *,
    git: bool = True,
    mode: str = "",
) -> tuple[subprocess.CompletedProcess[str], str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        (bin_dir / "purs-tidy").write_text(STUB, encoding="utf-8")
        (bin_dir / "purs-tidy").chmod(stat.S_IRWXU)
        script = repo / "scripts/purs-tidy-check.sh"
        script.parent.mkdir()
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for name, text in files.items():
            path = repo / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8")
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True, env=env)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["STUB_ARGS"] = str(root / "args")
        env["STUB_MODE"] = str(root / "mode")
        (root / "mode").write_text(mode, encoding="utf-8")
        env.pop("PURS_TIDY", None)
        result = subprocess.run(
            [BASH, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        args = (
            (root / "args").read_text(encoding="utf-8")
            if (root / "args").exists()
            else ""
        )
        return result, args


def expect(
    name: str,
    outcome: tuple[subprocess.CompletedProcess[str], str],
    code: int,
    text: str,
) -> None:
    result, args = outcome
    output = result.stdout + result.stderr + "\nARGS: " + args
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
    module = "module Main where\n"
    workspace = {
        "packages/core/src/Core.purs": module,
        "packages/app/test/Main.purs": module,
        ".spago/p/src/Dep.purs": module,
        "output/Main/x.purs": module,
    }
    # M-07 item 4: a multi-package layout outside src/ and test/ is checked.
    expect(
        "M-07.4 multi-package workspace",
        run(workspace),
        0,
        "purs-tidy-check: 2 PureScript file(s) are formatted.",
    )
    expect(
        "M-07.4 .spago and output are skipped",
        run(workspace),
        0,
        "ARGS: packages/app/test/Main.purs packages/core/src/Core.purs",
    )
    expect(
        "M-07.4 no PureScript file",
        run({"README.md": "x\n"}),
        1,
        "no PureScript source files found; nothing was checked.",
    )
    expect(
        "drift",
        run({"src/Main.purs": "module Main where -- UNFORMATTED\n"}),
        1,
        "formatting drift or a purs-tidy error (status 1)",
    )
    expect(
        "exit 0 without the summary",
        run({"src/Main.purs": module}, mode="SILENT"),
        1,
        "purs-tidy exited 0 without reporting that the files are formatted.",
    )
    expect(
        "glob character in a file name",
        run({"src/Ma[in].purs": module}),
        1,
        "file name with a glob character: src/Ma[in].purs",
    )
    expect(
        "not a git work tree",
        run({"src/Main.purs": module}, git=False),
        1,
        "FAIL: not inside a git work tree.",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all purs-tidy-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

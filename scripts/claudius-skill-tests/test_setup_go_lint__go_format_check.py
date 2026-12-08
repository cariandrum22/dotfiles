#!/usr/bin/env python3
# ruff: noqa: C901, E501, S404
"""Behavior test of setup-go-lint/assets/go-format-check.sh.template.

golangci-lint is a stub that prints output recorded from golangci-lint
2.15.0: `formatters` (goimports enabled or not), and `fmt --diff` for a
misformatted file (a diff, exit 1) and for a file that does not parse (a
warning, exit 0). Set CLAUDIUS_TEST_BASH to run the script with another bash.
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
    REPO / "config/claudius/skills/setup-go-lint/assets/go-format-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

STUB = r"""#!/bin/sh
command="$1"
shift
config=""
files=""
while [ "$#" -gt 0 ]; do
  case "$1" in
  --config) config="$2"; shift ;;
  --diff) ;;
  *) files="$files $1" ;;
  esac
  shift
done
case "$command" in
formatters)
  echo "Enabled by your configuration formatters:"
  if grep -q goimports "$config"; then
    echo "goimports: Checks if the code and import statements are formatted according to the 'goimports' command."
  fi
  echo ""
  echo "Disabled by your configuration formatters:"
  echo "gci: Check if code and import statements are formatted, with additional rules."
  echo "gofmt: Check if the code is formatted according to 'gofmt' command."
  exit 0 ;;
fmt)
  status=0
  for f in $files; do
    if grep -q BROKEN "$f"; then
      echo "level=warning msg=\"(goimports) formatting file $f: $f:2:6: expected 'IDENT', found '{'\""
    elif grep -q MISFORMATTED "$f"; then
      echo "diff $f.orig $f"
      echo "--- $f.orig"
      echo "+++ $f"
      echo "@@ -1,8 +1,8 @@"
      echo " import ("
      echo '-	"os"'
      echo ' 	"fmt"'
      echo '+	"os"'
      status=1
    fi
  done
  exit "$status" ;;
esac
exit 3
"""

CONFIG = """version: "2"
formatters:
  enable:
    - goimports
  settings:
    goimports:
      local-prefixes:
        - example.com/demo
"""

FAILURES: list[str] = []


def run(setup, *, git: bool = True) -> subprocess.CompletedProcess[str]:  # noqa: ANN001
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        (repo / "scripts").mkdir(parents=True)
        bin_dir.mkdir()
        (bin_dir / "golangci-lint").write_text(STUB, encoding="utf-8")
        (bin_dir / "golangci-lint").chmod(stat.S_IRWXU)
        script = repo / "scripts/go-format-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        (repo / "go.mod").write_text(
            "module example.com/demo\n\ngo 1.24\n",
            encoding="utf-8",
        )
        (repo / ".golangci.yml").write_text(CONFIG, encoding="utf-8")
        (repo / "a.go").write_text("package demo\n", encoding="utf-8")
        (repo / "w_windows.go").write_text(
            "//go:build windows\n\npackage demo\n",
            encoding="utf-8",
        )
        setup(repo)
        if git:
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["GIT_CEILING_DIRECTORIES"] = str(root)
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
        "go-format-check: 2 Go file(s) match the formatters in .golangci.yml.",
    )

    # C-12: git failure and an empty file list are failures.
    expect(
        "C-12 not a git work tree",
        run(lambda _: None, git=False),
        1,
        "FAIL: not inside a git work tree.",
    )

    def no_go(repo: Path) -> None:
        (repo / "a.go").unlink()
        (repo / "w_windows.go").unlink()
        write(repo, "vendor/x/v.go", "package x\n")

    expect("C-12 no Go file", run(no_go), 1, "no Go files found; nothing was checked.")

    # A build-constrained file is checked too (`golangci-lint run` skips it).
    def drift_windows(repo: Path) -> None:
        write(
            repo,
            "w_windows.go",
            "//go:build windows\n\npackage demo\n// MISFORMATTED\n",
        )

    expect(
        "drift in a build-constrained file",
        run(drift_windows),
        1,
        "+++ w_windows.go",
    )

    def broken(repo: Path) -> None:
        write(repo, "a.go", "package demo\nfunc { // BROKEN\n")

    expect(
        "file that does not parse (exit 0 with a warning)",
        run(broken),
        1,
        "a file that does not parse, or a golangci-lint error (status 0)",
    )

    def no_goimports(repo: Path) -> None:
        write(
            repo,
            ".golangci.yml",
            'version: "2"\nformatters:\n  enable:\n    - gofumpt\n',
        )

    expect(
        "goimports not enabled",
        run(no_goimports),
        1,
        ".golangci.yml does not enable goimports under formatters; nothing would be checked.",
    )

    def no_config(repo: Path) -> None:
        (repo / ".golangci.yml").unlink()

    expect(
        "no configuration",
        run(no_config),
        1,
        "no golangci-lint configuration in the repository root.",
    )

    def two_configs(repo: Path) -> None:
        write(repo, ".golangci.yaml", CONFIG)

    expect(
        "two configurations",
        run(two_configs),
        1,
        "more than one golangci-lint configuration",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all go-format-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

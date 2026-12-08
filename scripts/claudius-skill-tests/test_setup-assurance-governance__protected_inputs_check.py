#!/usr/bin/env python3
"""Behavior test for setup-assurance-governance protected-inputs-check.sh.

Builds temporary git repositories, runs the template in its identity mode
and its --changed-since mode, and checks the exit status and a key output
line of each case. The shell under test is $BASH_UNDER_TEST (default: bash
on PATH); run it with macOS /bin/bash 3.2 and with bash 5.

Usage: python3 test_setup-assurance-governance__protected_inputs_check.py
       [TEMPLATE]
Exit 0 when every case behaves as expected, 1 otherwise.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess  # noqa: S404 - runs git and the checked script
import sys
import tempfile
from pathlib import Path
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from collections.abc import Callable

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = (
    ROOT
    / "config/claudius/skills/setup-assurance-governance/assets/protected-inputs"
    / "protected-inputs-check.sh.template"
)
MANIFEST = "docs/assurance/protected-inputs.sha256"
SCRIPT = "scripts/protected-inputs-check.sh"
NOT_VERIFIED = "nothing was verified"
GATE = "".join(f"echo gate step {n}\n" for n in range(20))
GIT_ENV = {
    "GIT_CONFIG_GLOBAL": os.devnull,
    "GIT_CONFIG_NOSYSTEM": "1",
    "GIT_AUTHOR_NAME": "test",
    "GIT_AUTHOR_EMAIL": "test@example.invalid",
    "GIT_COMMITTER_NAME": "test",
    "GIT_COMMITTER_EMAIL": "test@example.invalid",
}


class Repo:
    """A temporary git repository with helpers for fixtures."""

    def __init__(self, path: Path) -> None:
        """Create the repository at path."""
        self.path = path
        path.mkdir(parents=True)
        self.git("init", "-q", "-b", "main")

    def git(self, *args: str) -> str:
        """Run git in the repository and return its output."""
        result = subprocess.run(
            ["git", *args],
            cwd=self.path,
            capture_output=True,
            text=True,
            check=True,
            env={**os.environ, **GIT_ENV},
        )
        return result.stdout.strip()

    def write(self, rel: str, text: str) -> None:
        """Write a file, creating its directories."""
        target = self.path / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")

    def digest(self, rel: str) -> str:
        """Return the SHA-256 of a file in the working tree."""
        return hashlib.sha256((self.path / rel).read_bytes()).hexdigest()

    def manifest(self, entries: list[str], dirs: list[str] = ()) -> None:
        """Write the manifest with entries for files and directory lines."""
        lines = [f"#@protected-dir {d}" for d in dirs]
        lines += [f"{self.digest(rel)}  {rel}" for rel in entries]
        self.write(MANIFEST, "".join(f"{line}\n" for line in lines))

    def commit(self, message: str = "c") -> str:
        """Commit everything and return the commit id."""
        self.git("add", "-A")
        self.git("commit", "-q", "--allow-empty", "-m", message)
        return self.git("rev-parse", "HEAD")


def base_repo(path: Path, template: Path) -> Repo:
    """A repository with a protected scripts/ directory and one other file."""
    repo = Repo(path)
    (repo.path / "scripts").mkdir()
    shutil.copy(template, repo.path / SCRIPT)
    repo.write("scripts/gate.sh", GATE)
    repo.write("src/app.rs", "fn main() {}\n")
    repo.manifest([SCRIPT, "scripts/gate.sh"], ["scripts"])
    return repo


def run(repo: Repo, *args: str) -> subprocess.CompletedProcess[str]:
    """Run the check from the repository root."""
    shell = os.environ.get("BASH_UNDER_TEST", "bash")
    return subprocess.run(
        [shell, SCRIPT, *args],
        cwd=repo.path,
        capture_output=True,
        text=True,
        check=False,
        env={**os.environ, **GIT_ENV},
    )


def manifest_state(repo: Repo) -> tuple[object, ...]:
    """Return the manifest's state, compared before and after each run.

    Its bytes; or its link target and the bytes the link resolves to; or
    that it is absent.
    """
    path = repo.path / MANIFEST
    if path.is_symlink():
        target = path.resolve()
        content = target.read_bytes() if target.is_file() else None
        return ("symlink", str(path.readlink()), content)
    if path.is_file():
        return ("file", path.read_bytes())
    return ("other",) if path.exists() else ("absent",)


def case_pass(repo: Repo) -> tuple[list[str], int, str]:
    """Identity mode: everything listed and matching."""
    repo.commit()
    return [], 0, "2 file(s) match the manifest; 1 protected director(ies)"


def case_empty_manifest(repo: Repo) -> tuple[list[str], int, str]:
    """Nothing checked: a manifest with no entries fails."""
    repo.write(MANIFEST, "#@protected-dir scripts\n")
    return [], 1, "lists no files, so no identity was checked"


def case_missing_manifest(repo: Repo) -> tuple[list[str], int, str]:
    """Nothing checked: no manifest at all."""
    (repo.path / MANIFEST).unlink()
    return [], 1, NOT_VERIFIED


def case_c04_newline_name(repo: Repo) -> tuple[list[str], int, str]:
    """C-04: an unlisted 'gate.sh<newline>' next to the listed gate.sh."""
    repo.write("scripts/gate.sh\n", "echo unreviewed\n")
    return [], 1, "contains a newline"


def case_unlisted_file(repo: Repo) -> tuple[list[str], int, str]:
    """An unlisted file under a protected directory fails."""
    repo.write("scripts/new-gate.sh", "echo new\n")
    return [], 1, "scripts/new-gate.sh is under protected directory scripts"


def case_c03_rename_out(repo: Repo) -> tuple[list[str], int, str]:
    """C-03: move a protected file out of protection and drop its entry."""
    base = repo.commit()
    repo.git("mv", "scripts/gate.sh", "src/gate.sh")
    repo.write("src/gate.sh", GATE + "echo edited\n")
    repo.manifest([SCRIPT], ["scripts"])
    repo.commit()
    return ["--changed-since", base], 1, "together with other files"


def case_c03_rename_in(repo: Repo) -> tuple[list[str], int, str]:
    """C-03: move an unprotected file into a protected directory."""
    base = repo.commit()
    repo.git("mv", "src/app.rs", "scripts/app.rs")
    repo.manifest([SCRIPT, "scripts/gate.sh", "scripts/app.rs"], ["scripts"])
    repo.commit()
    return ["--changed-since", base], 1, "together with other files"


def case_mixed(repo: Repo) -> tuple[list[str], int, str]:
    """A protected file and another file in one range fail."""
    base = repo.commit()
    repo.write("scripts/gate.sh", "echo changed\n")
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "together with other files"


def case_protected_only(repo: Repo) -> tuple[list[str], int, str]:
    """Only protected inputs changed: passes with a notice."""
    base = repo.commit()
    repo.write("scripts/gate.sh", "echo changed\n")
    repo.manifest([SCRIPT, "scripts/gate.sh"], ["scripts"])
    repo.commit()
    return ["--changed-since", base], 0, "NOTICE: this change touches only"


def case_other_only(repo: Repo) -> tuple[list[str], int, str]:
    """Only other files changed: passes."""
    base = repo.commit()
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 0, "no protected input changed"


def case_first_entries(repo: Repo) -> tuple[list[str], int, str]:
    """The change that adds the first entries to an empty manifest passes."""
    repo.write(MANIFEST, "# no entries yet\n")
    base = repo.commit()
    repo.manifest([SCRIPT, "scripts/gate.sh"], ["scripts"])
    repo.commit()
    return ["--changed-since", base], 0, "NOTICE: this change touches only"


def case_m02_no_entries(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: no manifest lists a file, so nothing is protected."""
    repo.write(MANIFEST, "# no entries\n")
    base = repo.commit()
    repo.write("scripts/gate.sh", "echo changed\n")
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "lists no files at the merge base"


def case_m02_trailing_slash(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: '#@protected-dir scripts/' at the base is rejected, not ignored."""
    repo.manifest([SCRIPT], ["scripts/"])
    base = repo.commit()
    repo.write("scripts/gate.sh", "echo changed\n")
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "not a plain relative path: scripts/"


def case_m02_noncanonical_entry(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: './scripts/gate.sh' at the base is rejected, not ignored."""
    repo.write(MANIFEST, f"{repo.digest('scripts/gate.sh')}  ./scripts/gate.sh\n")
    base = repo.commit()
    repo.write("scripts/gate.sh", "echo changed\n")
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "entry is not canonical"


def case_m02_symlink_manifest(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: a manifest that is a symbolic link in the commit is rejected."""
    real = "docs/assurance/real.sha256"
    shutil.move(repo.path / MANIFEST, repo.path / real)
    (repo.path / MANIFEST).symlink_to("real.sha256")
    base = repo.commit()
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "is not a regular file"


def case_m02_symlink_entry(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: an entry that is a symbolic link in the commit is rejected."""
    (repo.path / "gate-link.sh").symlink_to("scripts/gate.sh")
    repo.write(
        MANIFEST,
        f"{repo.digest('scripts/gate.sh')}  gate-link.sh\n",
    )
    base = repo.commit()
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "which is not a regular file at"


def case_m02_missing_dir(repo: Repo) -> tuple[list[str], int, str]:
    """M-02: a declared directory that is not a directory in the commit."""
    repo.manifest([SCRIPT], ["scripts", "policy"])
    base = repo.commit()
    repo.write("src/app.rs", "fn main() { }\n")
    repo.commit()
    return ["--changed-since", base], 1, "protected directory policy is not a"


def case_bad_base(repo: Repo) -> tuple[list[str], int, str]:
    """Nothing checked: the base revision is not a commit."""
    repo.commit()
    return ["--changed-since", "0" * 40], 1, NOT_VERIFIED


CASES: dict[str, Callable[[Repo], tuple[list[str], int, str]]] = {
    "pass": case_pass,
    "nothing checked: empty manifest": case_empty_manifest,
    "nothing checked: missing manifest": case_missing_manifest,
    "nothing checked: bad base revision": case_bad_base,
    "C-04: file name with a trailing newline": case_c04_newline_name,
    "unlisted file under a protected directory": case_unlisted_file,
    "C-03: rename out of protection": case_c03_rename_out,
    "C-03: rename into protection": case_c03_rename_in,
    "mixed change": case_mixed,
    "protected inputs only": case_protected_only,
    "other files only": case_other_only,
    "first entries added to an empty manifest": case_first_entries,
    "M-02: no entries at either revision": case_m02_no_entries,
    "M-02: trailing-slash directory at the base": case_m02_trailing_slash,
    "M-02: non-canonical entry at the base": case_m02_noncanonical_entry,
    "M-02: symbolic-link manifest at the base": case_m02_symlink_manifest,
    "M-02: symbolic-link entry at the base": case_m02_symlink_entry,
    "M-02: declared directory missing at the base": case_m02_missing_dir,
}


def main() -> int:
    """Run every case and report the ones that misbehave."""
    if sys.version_info < (3, 15):
        sys.stderr.write(f"Python 3.15 or later is required, found {sys.version}\n")
        return 1
    for tool in ("git", os.environ.get("BASH_UNDER_TEST", "bash")):
        if not shutil.which(tool):
            sys.stderr.write(f"{tool} is required and was not found\n")
            return 1
    template = Path(sys.argv[1]) if len(sys.argv) > 1 else TEMPLATE
    failures = []
    with tempfile.TemporaryDirectory(prefix="protected-inputs-test-") as raw:
        for index, (name, build) in enumerate(CASES.items()):
            repo = base_repo(Path(raw) / f"case{index}", template)
            args, code, line = build(repo)
            before = manifest_state(repo)
            result = run(repo, *args)
            output = result.stdout + result.stderr
            if result.returncode != code or line not in output:
                failures.append(
                    f"{name}: exit {result.returncode}, expected {code} with"
                    f" {line!r}\n{output}",
                )
            # R-M8: check-only, so no run may change the manifest.
            if (after := manifest_state(repo)) != before:
                failures.append(
                    f"{name}: the run changed {MANIFEST}: {before!r} -> {after!r}",
                )
    for failure in failures:
        sys.stderr.write(f"FAIL {failure}\n")
    sys.stdout.write(
        f"protected-inputs-check: {len(CASES) - len(failures)}/{len(CASES)}"
        " cases passed\n",
    )
    return 1 if failures else 0


if __name__ == "__main__":
    raise SystemExit(main())

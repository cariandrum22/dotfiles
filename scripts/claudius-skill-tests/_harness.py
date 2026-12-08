"""Shared helpers for the behavior tests of Claudius skill templates.

Each ``test_<skill>__<script-stem>.py`` in this directory is a plain script:
it materialises a template into a temporary directory, builds fixtures, runs
the script, and exits non-zero with a clear message on any failure. A test
never skips: a missing tool or interpreter is a failure (``require_tool``,
``python315``), and external tools are replaced by stubs (``stub_tool``).
"""

from __future__ import annotations

import os
import re
import shlex
import shutil
import subprocess  # noqa: S404 - Runs only local fixtures.
import sys
from pathlib import Path
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from collections.abc import Callable, Iterable, Mapping, Sequence

ROOT = Path(__file__).resolve().parents[2]
SKILLS = ROOT / "config/claudius/skills"
PLACEHOLDER = re.compile(r"__[A-Z][A-Z0-9_]*__|\{\{\s*[A-Za-z_][A-Za-z0-9_]*\s*\}\}")
DEFAULT_TIMEOUT = 120
GIT_IDENTITY = {
    "GIT_AUTHOR_NAME": "Test Author",
    "GIT_AUTHOR_EMAIL": "author@example.com",
    "GIT_AUTHOR_DATE": "2026-01-02T03:04:05+00:00",
    "GIT_COMMITTER_NAME": "Test Author",
    "GIT_COMMITTER_EMAIL": "author@example.com",
    "GIT_COMMITTER_DATE": "2026-01-02T03:04:05+00:00",
}
# Variables of the caller's git or hook runner that would leak into fixtures.
LEAKY_ENV = (
    "GIT_DIR",
    "GIT_INDEX_FILE",
    "GIT_WORK_TREE",
    "GIT_PREFIX",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
    "PRE_COMMIT",
    "PRE_COMMIT_FROM_REF",
    "PRE_COMMIT_TO_REF",
    "PRE_COMMIT_REMOTE_NAME",
    "PRE_COMMIT_REMOTE_URL",
    "PRE_COMMIT_REMOTE_BRANCH",
    "PRE_COMMIT_LOCAL_BRANCH",
    "PRE_COMMIT_ORIGINAL_FILENAME",
)


class TestFailureError(AssertionError):
    """A behavior test failed; the message says which case and why."""


def fail(message: str) -> None:
    """Fail the current test with ``message``."""
    raise TestFailureError(message)


def template_path(template: str | Path) -> Path:
    """Resolve a template given absolutely, from the repo root, or from skills."""
    path = Path(template)
    candidates = [path] if path.is_absolute() else [ROOT / path, SKILLS / path]
    for candidate in candidates:
        if candidate.is_file():
            return candidate
    fail(f"template not found: {template}")
    raise AssertionError  # unreachable


def materialise(
    template: str | Path,
    dest: str | Path,
    replacements: Mapping[str, str] | None = None,
    *,
    allowed: Iterable[str] = (),
    executable: bool | None = None,
) -> Path:
    """Copy ``template`` to ``dest`` with ``replacements`` applied in order.

    Every key must occur in the template. Any ``__NAME__`` or ``{{NAME}}``
    placeholder left afterwards fails the test unless it is in ``allowed``.
    ``dest`` may be a directory; then the template's name without
    ``.template`` is used. Scripts are made executable.
    """
    source = template_path(template)
    text = source.read_text(encoding="utf-8")
    for key, value in (replacements or {}).items():
        if key not in text:
            fail(f"{source.relative_to(ROOT)}: replacement key not found: {key!r}")
        text = text.replace(key, value)
    allowed_set = set(allowed)
    left = sorted({m.group(0) for m in PLACEHOLDER.finditer(text)} - allowed_set)
    if left:
        fail(f"{source.relative_to(ROOT)}: placeholders left: {', '.join(left)}")
    target = Path(dest)
    if target.is_dir():
        target /= source.name.removesuffix(".template")
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(text, encoding="utf-8")
    if executable is None:
        executable = target.suffix in {".sh", ".py", ".mjs"} or text.startswith("#!")
    if executable:
        target.chmod(0o755)
    return target


def clean_env(extra: Mapping[str, str | None] | None = None) -> dict[str, str]:
    """Return the current environment without git/hook-runner leaks, plus extra.

    A value of None in ``extra`` removes the variable.
    """
    env = {k: v for k, v in os.environ.items() if k not in LEAKY_ENV}
    env.setdefault("LC_ALL", "C")
    for key, value in (extra or {}).items():
        if value is None:
            env.pop(key, None)
        else:
            env[key] = value
    return env


def run(  # noqa: PLR0913 - keyword-only options of one subprocess call
    cmd: Sequence[str | Path],
    cwd: str | Path | None = None,
    env: Mapping[str, str | None] | None = None,
    timeout: float = DEFAULT_TIMEOUT,
    *,
    stdin: str | None = None,
    path: Sequence[str | Path] | None = None,
) -> subprocess.CompletedProcess[str]:
    """Run ``cmd`` and capture its output; never raises on a non-zero exit.

    ``env`` is merged onto a clean copy of the environment (see clean_env).
    ``path`` entries are prepended to PATH. The result has an extra
    ``output`` attribute: stdout followed by stderr. A timeout fails the test.
    """
    merged = clean_env(env)
    if path:
        merged["PATH"] = os.pathsep.join([*map(str, path), merged.get("PATH", "")])
    try:
        result = subprocess.run(
            [str(part) for part in cmd],
            cwd=cwd,
            env=merged,
            input=stdin if stdin is not None else "",
            capture_output=True,
            text=True,
            timeout=timeout,
            check=False,
        )
    except subprocess.TimeoutExpired:
        fail(f"timed out after {timeout}s: {' '.join(map(str, cmd))}")
        raise  # unreachable
    result.output = result.stdout + result.stderr  # type: ignore[attr-defined]
    return result


def expect(
    result: subprocess.CompletedProcess[str],
    code: int,
    needle: str | None = None,
    label: str = "",
) -> None:
    """Fail unless ``result`` exited with ``code`` and printed ``needle``."""
    output = result.stdout + result.stderr
    problems = []
    if result.returncode != code:
        problems.append(f"exit {result.returncode}, want {code}")
    if needle is not None and needle not in output:
        problems.append(f"output lacks {needle!r}")
    if problems:
        indented = "\n".join(f"    {line}" for line in output.splitlines())
        fail(f"{label or result.args}: {'; '.join(problems)}\n{indented}")


def require_tool(name: str) -> str:
    """Return the absolute path of ``name`` on PATH, or fail (never skip)."""
    found = shutil.which(name)
    if found is None:
        fail(f"required tool not found on PATH: {name}")
    return str(found)


def python315() -> str:
    """Return a Python 3.15 or newer interpreter, or fail."""
    if sys.version_info >= (3, 15):
        return sys.executable
    found = shutil.which("python3.15")
    if found is None:
        fail("Python 3.15 or newer is required to run the skill checks")
    return str(found)


def stub_tool(  # noqa: PLR0913 - the stub is described by its arguments
    directory: str | Path,
    name: str,
    stdout: str = "",
    *args: str | int,
    stderr: str = "",
    exit_code: int = 0,
    record: str | Path | None = None,
    script: str | None = None,
) -> Path:
    """Write an executable stub ``directory/name`` and return its path.

    The stub prints ``stdout`` and ``stderr`` verbatim and exits with
    ``exit_code``. Positional arguments after ``stdout`` may give ``stderr``
    (a str) and ``exit_code`` (an int) in either order. With ``record``, each
    call appends its arguments, one per line, then a ``--`` line. With
    ``script``, that bash body runs instead (after recording).
    """
    for value in args:
        if isinstance(value, int):
            exit_code = value
        else:
            stderr = value
    bash = require_tool("bash")
    folder = Path(directory)
    folder.mkdir(parents=True, exist_ok=True)
    lines = [f"#!{bash}"]
    if record is not None:
        lines.append(f"printf '%s\\n' \"$@\" -- >>{shlex.quote(str(record))}")
    if script is not None:
        lines.append(script)
    else:
        lines += [
            # Builtins only: the stub works on a PATH without coreutils.
            f"printf '%s' {shlex.quote(stdout)}",
            f"printf '%s' {shlex.quote(stderr)} >&2",
            f"exit {int(exit_code)}",
        ]
    stub = folder / name
    stub.write_text("\n".join(lines) + "\n", encoding="utf-8")
    stub.chmod(0o755)
    return stub


def git(repo: str | Path, *args: str, check: bool = True) -> str:
    """Run git in ``repo`` with a fixed identity and date; return stdout."""
    result = run(["git", *args], cwd=repo, env=GIT_IDENTITY)
    if check and result.returncode != 0:
        fail(f"git {' '.join(args)} failed in {repo}:\n{result.stderr}")
    return result.stdout.strip()


def git_repo(directory: str | Path, branch: str = "main") -> Path:
    """Initialise a git repository with a deterministic identity and date."""
    repo = Path(directory)
    repo.mkdir(parents=True, exist_ok=True)
    git(repo, "init", "-q", "-b", branch)
    git(repo, "config", "user.name", GIT_IDENTITY["GIT_AUTHOR_NAME"])
    git(repo, "config", "user.email", GIT_IDENTITY["GIT_AUTHOR_EMAIL"])
    git(repo, "config", "commit.gpgsign", "false")
    git(repo, "config", "tag.gpgsign", "false")
    git(repo, "config", "core.autocrlf", "false")
    return repo


def commit(
    repo: str | Path,
    message: str,
    files: Mapping[str, str] | None = None,
) -> str:
    """Write ``files``, stage everything, commit, and return the new SHA."""
    root = Path(repo)
    for relative, text in (files or {}).items():
        target = root / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")
    git(root, "add", "-A")
    git(root, "commit", "-q", "--allow-empty", "-m", message)
    return git(root, "rev-parse", "HEAD")


def write(root: str | Path, files: Mapping[str, str]) -> None:
    """Write ``files`` (relative path -> text) under ``root``."""
    for relative, text in files.items():
        target = Path(root) / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")


def main(cases: Iterable[tuple[str, Callable[[], object]]]) -> int:
    """Run named zero-argument callables; report each; return the exit code.

    A test that runs no case fails: nothing was checked.
    """
    failures = 0
    count = 0
    for name, case in cases:
        count += 1
        try:
            case()
        except TestFailureError as error:
            failures += 1
            print(f"FAIL {name}: {error}", file=sys.stderr)
        else:
            print(f"ok   {name}")
    if count == 0:
        print("FAIL: no cases ran, nothing was checked", file=sys.stderr)
        return 1
    if failures:
        print(f"{failures} of {count} case(s) failed", file=sys.stderr)
        return 1
    print(f"all {count} case(s) passed")
    return 0

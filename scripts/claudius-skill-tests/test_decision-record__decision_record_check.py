#!/usr/bin/env python3
"""Behavior tests for the decision-record skill's decision-record-check.py."""

import os
import shutil
import subprocess  # noqa: S404 - runs the check and git with fixed arguments
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SKILL = ROOT / "config/claudius/skills/decision-record/assets"
TEMPLATE = SKILL / "decision-record-check.py.template"
FAILURES: list[str] = []

README = """# Decision records

## Authority functions

- Acceptance: Alice
- Release: Bob

#@claim-status-function Acceptance
"""
DEC = "docs/decisions/DEC-2026-01-02-accept.md"
RECORD = """# DEC-2026-01-02-accept: Accept

<!-- comments are not read -->

- Authority function: Acceptance
- Subject: the adder
- Decided by: Alice
- Date: 2026-01-02
- Governing requirement: the adder requirement
- Related records: none

## Decision

Accepted as recorded.

## Evidence considered

| Evidence | Location | Produced by | Producer kind |
| --- | --- | --- | --- |
| test log | ci | the CI runner | tool |

## Review and independence

- Reviewed by: Bob
- Assessed by a person other than the decider: Bob
- Roles held by the decider: decided
- Limits of independence: none

## Dissent

- Dissent and objections: none

## Exception

- Exception granted: no

## Reopen when

- Reopen when: the adder changes

## Not decided here

- Not decided here: release
"""
EXCEPTION = """- Exception granted: yes
- Affected release: v1
- Unmet requirement: the adder requirement
- Affected claims: none
- Impact: low
- Compensating measures: review
- Accountable owner: Alice
- Expiry: 2026-02-01
- Reassessment conditions: none
- Disposition at expiry: stop
"""


def python315() -> str:
    """Return a Python 3.15 interpreter, or fail the test run."""
    if sys.version_info >= (3, 15):
        return sys.executable
    found = shutil.which("python3.15")
    if not found:
        sys.exit("FAIL: Python 3.15 is required to run the check; none found")
    return found


def write(root: Path, files: dict[str, str | None]) -> None:
    """Write (or, for None, delete) files under root."""
    for relative, text in files.items():
        path = root / relative
        if text is None:
            path.unlink()
            continue
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")


def git(root: Path, *arguments: str) -> None:
    """Run git in root, isolated from the user's configuration."""
    env = {
        **os.environ,
        "GIT_AUTHOR_NAME": "t",
        "GIT_AUTHOR_EMAIL": "t@example.invalid",
        "GIT_COMMITTER_NAME": "t",
        "GIT_COMMITTER_EMAIL": "t@example.invalid",
        "GIT_CONFIG_GLOBAL": os.devnull,
        "GIT_CONFIG_NOSYSTEM": "1",
    }
    subprocess.run(
        ["git", "-c", f"core.excludesFile={os.devnull}", "-C", str(root), *arguments],
        check=True,
        capture_output=True,
        env=env,
    )


def expect(  # noqa: PLR0913 - one call states a whole case
    name: str,
    files: dict[str, str | None],
    arguments: list[str],
    want: int,
    needle: str,
    *,
    repo: Path | None = None,
) -> None:
    """Run the check on files (in repo when given) and assert exit and output."""
    with tempfile.TemporaryDirectory() as tmp:
        root = repo or Path(tmp)
        write(root, files)
        result = subprocess.run(
            [python315(), str(TEMPLATE), *arguments],
            cwd=root,
            capture_output=True,
            text=True,
            check=False,
        )
    output = result.stdout + result.stderr
    if result.returncode != want or needle not in output:
        FAILURES.append(
            f"{name}: exit {result.returncode} (want {want}), "
            f"'{needle}' {'found' if needle in output else 'missing'}\n{output}",
        )


def good(record: str = RECORD, readme: str = README) -> dict[str, str | None]:
    """Return a folder whose one record passes the check."""
    return {"docs/decisions/README.md": readme, DEC: record}


def edited(old: str, new: str) -> dict[str, str | None]:
    """Return the passing files with one replacement in the record."""
    if old not in RECORD:
        sys.exit(f"FAIL: fixture text '{old}' not found")
    return good(RECORD.replace(old, new))


def form_cases() -> None:
    """Cases that need no git history."""
    expect("pass", good(), [], 0, "1 record(s): 0 error(s), 0 open")
    expect(
        "nothing checked",
        {"docs/decisions/README.md": README},
        ["--require-decisions"],
        2,
        "nothing was checked",
    )
    expect("no records notice", {}, [], 0, "NOTICE no decision records")
    # M-04: a misnamed record is an error, not skipped.
    expect(
        "M-04 misnamed",
        {**good(), "docs/decisions/accept.md": RECORD},
        [],
        1,
        "file name must be DEC-YYYY-MM-DD-<slug>.md",
    )
    # M-04: a function listed twice; the later holder must not count.
    twice = README.replace("- Release: Bob", "- Release: Bob\n- acceptance: Mallory")
    expect(
        "M-04 duplicate function",
        good(readme=twice),
        [],
        1,
        "listed more than once",
    )
    # M-04: an exception that expires before it was granted.
    expect(
        "M-04 expiry before date",
        edited(
            "- Exception granted: no\n",
            EXCEPTION.replace("2026-02-01", "2025-12-01"),
        ),
        [],
        1,
        "Expiry 2025-12-01 is earlier than the Date 2026-01-02",
    )
    expect(
        "exception complete",
        edited("- Exception granted: no\n", EXCEPTION),
        [],
        0,
        "0 error(s)",
    )


def parser_cases() -> None:
    """C-09: fences are not read; repeated fields and sections are errors."""
    # The reviewer's case: a granted exception with its fields omitted and a
    # fenced "no" that the old parser read last.
    expect(
        "C-09 fenced field",
        edited(
            "- Exception granted: no\n",
            "- Exception granted: yes\n\n```md\n- Exception granted: no\n```\n",
        ),
        [],
        1,
        "Exception: field 'Expiry' is missing",
    )
    expect(
        "C-09 fenced content ignored",
        edited(
            "Accepted as recorded.",
            "Accepted as recorded.\n\n~~~~\n## Dissent\n- Decided by: x\n~~~~",
        ),
        [],
        0,
        "0 error(s)",
    )
    expect(
        "C-09 repeated field",
        edited(
            "- Exception granted: no\n",
            "- Exception granted: yes\n- Exception granted: no\n",
        ),
        [],
        1,
        "field 'Exception granted' appears more than once",
    )
    expect(
        "C-09 repeated section",
        edited(
            "## Reopen when",
            "## Exception\n\n- Exception granted: no\n\n## Reopen when",
        ),
        [],
        1,
        "section '## Exception' appears twice",
    )
    expect(
        "C-09 indented field",
        edited(
            "- Exception granted: no\n",
            "- Exception granted: no\n\n  - Exception granted: yes\n",
        ),
        [],
        1,
        "is not read by the check",
    )


def range_cases() -> None:
    """M-04: recorded decisions are kept across a range."""
    draft = RECORD.replace("- Decided by: Alice", "- Decided by: TODO(user)")
    scenarios: list[tuple[str, str, dict[str, str | None], int, str]] = [
        ("M-04 deleted", RECORD, {DEC: None}, 1, "deleted or renamed in the range"),
        (
            "M-04 changed",
            RECORD,
            {DEC: RECORD.replace("Accepted as recorded.", "Accepted, with changes.")},
            1,
            "changed in the range",
        ),
        (
            "M-04 renamed",
            RECORD,
            {
                DEC: None,
                "docs/decisions/DEC-2026-01-02-other.md": RECORD.replace(
                    "DEC-2026-01-02-accept:",
                    "DEC-2026-01-02-other:",
                ),
            },
            1,
            "ERROR docs/decisions/DEC-2026-01-02-accept.md: deleted or renamed",
        ),
        ("draft completed", draft, {DEC: RECORD}, 0, "NOTICE"),
        ("unchanged", RECORD, {"other.txt": "x"}, 0, "1 record(s): 0 error(s)"),
    ]
    for name, base, change, want, needle in scenarios:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            git(root, "init", "-q")
            write(root, good(base))
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "base")
            git(root, "branch", "base")
            write(root, change)
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "head")
            expect(name, {}, ["base..HEAD"], want, needle, repo=root)


def head_cases() -> None:
    """R-C3: with <base>..<head>, every check reads the <head> commit."""
    broken = RECORD.replace("- Decided by: Alice", "- Decided by: Mallory")
    needle = "Decided by 'Mallory' is not a listed holder"
    # Repro 2: main has no records; feature adds a broken one; main is out.
    for name, base in (
        ("R-C3 added on another branch", {"docs/decisions/README.md": README}),
        ("R-C3 no README on main", {"other.txt": "x"}),
    ):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            git(root, "init", "-q", "-b", "main")
            write(root, base)
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "base")
            git(root, "checkout", "-q", "-b", "feature")
            write(root, good(broken))
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "feature")
            git(root, "checkout", "-q", "main")
            expect(name, {}, ["main..feature"], 1, needle, repo=root)
    # R-C3: a fix left uncommitted does not hide a broken commit, and an
    # uncommitted break does not fail a good one.
    for name, committed, worktree, want, wanted in (
        ("R-C3 uncommitted fix", broken, RECORD, 1, needle),
        ("R-C3 uncommitted break", RECORD, broken, 0, "1 record(s): 0 error(s)"),
    ):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            git(root, "init", "-q", "-b", "main")
            write(root, {"other.txt": "x"})
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "base")
            write(root, good(committed))
            git(root, "add", "-A")
            git(root, "commit", "-q", "-m", "head")
            expect(name, {DEC: worktree}, ["main..HEAD"], want, wanted, repo=root)


def review_cases() -> None:
    """R-L1: an indented field, heading, or table row is not a continuation."""
    for label, line in (
        ("R-L1 indented field", "  - Decided by: Mallory"),
        ("R-L1 indented heading", "  ## Fake"),
        ("R-L1 indented table row", "  | a | b |"),
    ):
        expect(
            label,
            edited("- Subject: the adder\n", f"- Subject: the adder\n{line}\n"),
            [],
            1,
            f"'{line.strip()}' is not read by the check",
        )
    expect(
        "R-L1 plain continuation",
        edited("- Subject: the adder\n", "- Subject: the adder\n  and the parser\n"),
        [],
        0,
        "0 error(s)",
    )
    # N16: a value that is only an autolink is filled; a <placeholder> is not.
    expect(
        "N16 autolink-only value",
        edited("- Subject: the adder\n", "- Subject: <https://example.invalid/1>\n"),
        [],
        0,
        "1 record(s): 0 error(s), 0 open",
    )
    expect(
        "N16 placeholder value",
        edited("- Subject: the adder\n", "- Subject: <subject>\n"),
        ["--allow-open"],
        0,
        "Subject is not filled in",
    )


def main() -> int:
    """Run every case and report failures."""
    if not TEMPLATE.is_file():
        sys.exit(f"FAIL: {TEMPLATE} is missing")
    python315()
    form_cases()
    parser_cases()
    range_cases()
    head_cases()
    review_cases()
    for failure in FAILURES:
        sys.stderr.write(f"FAIL {failure}\n")
    if FAILURES:
        return 1
    sys.stdout.write("decision-record-check behavior tests passed\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

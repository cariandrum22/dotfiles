#!/usr/bin/env python3
"""Behavior tests for the claim skill's claim-record-check.py template."""

import hashlib
import os
import shutil
import subprocess  # noqa: S404 - runs the check and git with fixed arguments
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = ROOT / "config/claudius/skills/claim/assets/claim-record-check.py.template"
FAILURES: list[str] = []
CLM = "docs/claims/CLM-001-add.md"

SPEC = "# Adding\n\nThe sum of two numbers.\n"
SPEC_SHA = hashlib.sha256(SPEC.encode()).hexdigest()
DECISION = """# {ident}: Accept

- Authority function: Acceptance
- Subject: CLM-001
- Decided by: Alice
- Date: {date}
- Related records: none
"""
HISTORY = "| 2026-01-02 | Active | accepted | Alice | DEC-2026-01-02-accept |\n"
WITHDRAWN = (
    "| 2026-01-03 | Withdrawn | no longer required | Alice | DEC-2026-01-03-retire |\n"
)


def claim(status: str = "Active", history: str = HISTORY, title: str = "Add") -> str:
    """Return a complete claim record with the given status and history rows."""
    return f"""# CLM-001: {title}

<!-- comments are not read -->

- Status: {status}
- Owner: Alice
- Governing requirement: the adder requirement

## Statement

The adder in `src/add.rs` returns the sum of two numbers.

## Scope

- Subject: `src/add.rs`
- Included: addition
- Excluded: overflow
- Dependencies: none
- Effect paths and closure: n/a: no effects

## Criticality

- Harm: low
- Irreversibility: none
- Adversarial reachability: none
- Shared-dependency impact: none
- Proposed classification: not critical
- Determination: not critical
- Determined by: Alice
- Decision record: DEC-2026-01-02-accept
- Reassess determination when: the adder changes

## Property and specification

- Product requirement: addition
- Governing specification: `specs/add.md`
- Specification kind: independent
- Embedded-specification conditions: n/a: independent
- Specification validated by: Alice
- Formal property: add_total
- Other specifications: none

## Verification route

- Assurance profile: base
- Route: tests
- Route decision: default route
- Commands: cargo test
- Bounds and exclusions: none

| Obligation | Kind | Location | Assumptions | Result |
| --- | --- | --- | --- | --- |
| total | test | `tests/add.rs` | none | pass |

## Verified identity

- Source revision: abc
- Dependency locks: none
- Verification toolchain: rustc
- Production toolchain: rustc
- Target and features: default
- Configuration differences: none
- Verified configuration digest: n/a: no release binding
- Artifact identifiers: none

## Chain of connections

| Link | Basis | Evidence | Owner |
| --- | --- | --- | --- |
| spec to code | tested | `tests/add.rs` | Alice |

## Assumptions and trusted base

- Trusted base: rustc

| Assumption | Owner | Enforcement or review | Detection and response |
| --- | --- | --- | --- |
| compiler is right | Alice | review | bug reports |

## Protected acceptance inputs

| Input | Path | SHA-256 |
| --- | --- | --- |
| Spec | `specs/add.md` | {SPEC_SHA} |

- Fixed identity: digest
- Integrity at evaluation: digest check
- Controlled change: review
- Procedural protection: none

## Negative controls

| Control | Rejects | Evidence | Result |
| --- | --- | --- | --- |
| mutant | wrong sum | `tests/add.rs` | rejected |

- Known-valid controls: none

## Authorship and review

- Produced by: Alice
- Directed by: Alice
- Reviewed by: Bob
- Assessed by another person: Bob
- Limits of independence: none

## Exceptions

- Exceptions: none

## Re-evaluation

- Watch paths: `specs/**`, `src/add.rs`
- Other conditions: none

## Status history

| Date | Status | Reason | Decided by | Decision record |
| --- | --- | --- | --- | --- |
{history}"""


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


def base_files() -> dict[str, str | None]:
    """Return a repository whose one Active Claim passes the check."""
    readme = "## Authority functions\n\n- Acceptance: Alice\n\n"
    return {
        "specs/add.md": SPEC,
        "src/add.rs": "fn add() {}\n",
        "tests/add.rs": "#[test] fn t() {}\n",
        "docs/decisions/README.md": f"{readme}#@claim-status-function Acceptance\n",
        "docs/decisions/DEC-2026-01-02-accept.md": DECISION.format(
            ident="DEC-2026-01-02-accept",
            date="2026-01-02",
        ),
        "docs/decisions/DEC-2026-01-03-retire.md": DECISION.format(
            ident="DEC-2026-01-03-retire",
            date="2026-01-03",
        ),
        "docs/claims/CLM-001-add.md": claim(),
    }


def git(root: Path, *arguments: str) -> None:
    """Run git in root; fail the test on error."""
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


def commit(root: Path, message: str) -> None:
    """Commit everything in root."""
    git(root, "add", "-A")
    git(root, "commit", "-q", "-m", message)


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


def changed(text: str, old: str, new: str) -> dict[str, str | None]:
    """Return the passing files with one replacement in the claim record."""
    if old not in text:
        sys.exit(f"FAIL: fixture text '{old}' not found")
    return {**base_files(), "docs/claims/CLM-001-add.md": text.replace(old, new)}


def form_cases() -> None:
    """Cases that need no git history."""
    good = claim()
    expect("pass", base_files(), [], 0, "1 record(s): 0 error(s)")
    expect("nothing checked", {}, ["--require-claims"], 2, "nothing was checked")
    expect("unknown id", base_files(), ["CLM-009"], 2, "nothing was checked")
    # C-07: a path without backticks, a missing file, a directory, two paths.
    row = f"| Spec | `specs/add.md` | {SPEC_SHA} |"
    for label, cell, needle in (
        ("C-07 bare path", "specs/add.md", "must be exactly one `path`"),
        ("C-07 missing", "`specs/none.md`", "does not exist"),
        ("C-07 directory", "`specs`", "is not a regular file"),
        ("C-07 two paths", "`specs/add.md` `src/add.rs`", "exactly one `path`"),
    ):
        bad = row.replace("`specs/add.md`", cell)
        expect(label, changed(good, row, bad), [], 1, needle)
    expect(
        "C-07 directory evidence",
        changed(good, "`tests/add.rs` | Alice", "`tests/` | Alice"),
        [],
        1,
        "is not a repository-relative file path",
    )
    expect(
        "C-07 bare evidence path",
        changed(good, "`tests/add.rs` | Alice", "tests/add.rs | Alice"),
        [],
        1,
        "in backticks",
    )
    expect(
        "C-07 bare governing specification",
        changed(good, "`specs/add.md`\n- Spec", "specs/add.md\n- Spec"),
        [],
        1,
        "Governing specification: must be exactly one `path`",
    )
    expect(
        "C-07 bare watch path",
        changed(good, "`specs/**`, `src/add.rs`", "specs/**"),
        [],
        1,
        "Watch paths must be backticked patterns only",
    )
    # C-08: no claim-status function is an ERROR for an Active Claim.
    files = base_files()
    files["docs/decisions/README.md"] = "## Authority functions\n\n- Acceptance: A\n"
    expect("C-08 no function", files, [], 1, "function of DEC-2026-01-02-accept not")
    # R-M6: the wrong-function case starts from the passing files, so the
    # function line is present and the comparison itself is what fails.
    files = base_files()
    wrong = DECISION.format(ident="DEC-2026-01-02-accept", date="2026-01-02")
    files["docs/decisions/DEC-2026-01-02-accept.md"] = wrong.replace(
        "function: Acceptance",
        "function: Completely Wrong Function",
    )
    expect(
        "R-M6 wrong function",
        files,
        [],
        1,
        "exercises 'Completely Wrong Function', not the claim-status function"
        " 'Acceptance'",
    )


def review_cases() -> None:
    """Round-2 findings R-M3, R-M4, R-L1 (no git history needed)."""
    good = claim()
    spec = "- Governing specification: `specs/add.md`"
    # R-M3: a Governing specification is a path cell like any other.
    for label, value, needle in (
        (
            "R-M3 bare spec beside a backticked word",
            "see specs/nonexistent.md (`none`)",
            "Governing specification: write the path",
        ),
        (
            "R-M3 backticked word, not a path",
            "`none`",
            "path 'none' does not exist",
        ),
        (
            "R-M3 extra text",
            "`specs/add.md` and more",
            "Governing specification: must be exactly one `path`",
        ),
    ):
        replaced = f"- Governing specification: {value}"
        expect(label, changed(good, spec, replaced), [], 1, needle)
    expect(
        "R-M3 spec with anchor",
        changed(good, spec, "- Governing specification: `specs/add.md#adding`"),
        [],
        0,
        "0 error(s)",
    )
    # R-M4: with no records, an unknown id or a bad target is not a pass.
    empty = {k: v for k, v in base_files().items() if not k.startswith("docs/claims")}
    expect("R-M4 unknown id, no records", empty, ["CLM-999"], 2, "CLM-999")
    expect("R-M4 bad target, no records", empty, ["nonsense"], 2, "nonsense")
    # R-L1: an indented line that looks like a field, heading, or table row
    # is not a continuation of the field above.
    for label, line in (
        ("R-L1 indented field", "  - Status: Withdrawn"),
        ("R-L1 indented heading", "  ## Fake"),
        ("R-L1 indented table row", "  | a | b |"),
        ("R-L1 deeply indented field", "      - Status: Withdrawn"),
    ):
        expect(
            label,
            changed(good, "- Owner: Alice", f"- Owner: Alice\n{line}"),
            [],
            1,
            f"'{line.strip()}' is not read by the check",
        )
    expect(
        "R-L1 plain continuation",
        changed(good, "- Owner: Alice", "- Owner: Alice\n  and Bob"),
        [],
        0,
        "0 error(s)",
    )


def parser_cases() -> None:
    """C-09: fences are not read; repeated fields and sections are errors."""
    good = claim()
    fenced = (
        "- Exceptions: none\n\n  ````text\n## Scope\n"
        "- Subject: TODO\n```\n````\n\n~~~\n- Status: Draft\n~~~"
    )
    expect(
        "C-09 fenced content ignored",
        changed(good, "- Exceptions: none", fenced),
        [],
        0,
        "0 error(s)",
    )
    expect(
        "C-09 repeated field",
        changed(good, "- Owner: Alice", "- Owner: Alice\n- Owner: TODO"),
        [],
        1,
        "field 'Owner' appears more than once",
    )
    expect(
        "C-09 repeated section",
        changed(good, "## Exceptions", "## Scope\n\n- Subject: x\n\n## Exceptions"),
        [],
        1,
        "section '## Scope' appears twice",
    )
    expect(
        "C-09 field with another list marker",
        changed(good, "- Owner: Alice", "- Owner: Alice\n* Status: Draft"),
        [],
        1,
        "is not read by the check",
    )
    expect(
        "C-09 unclosed comment",
        changed(good, "## Exceptions", "<!-- open\n\n## Exceptions"),
        [],
        1,
        "an HTML comment is not closed",
    )
    expect(
        "C-09 second table",
        changed(good, HISTORY, HISTORY + "\n| Date | Status |\n| --- | --- |\n"),
        [],
        1,
        "a second table in one section is not read",
    )


def date_cases() -> None:
    """L-04: calendar dates, ordering, and the criticality decision record."""
    good = claim()
    bad = HISTORY.replace("2026-01-02 |", "2026-99-99 |", 1)
    expect("L-04 date", changed(good, HISTORY, bad), [], 1, "calendar date")
    rows = HISTORY + WITHDRAWN.replace("| 2026-01-03 |", "| 2026-01-01 |")
    files = changed(good, HISTORY, rows)
    files["docs/claims/CLM-001-add.md"] = files["docs/claims/CLM-001-add.md"].replace(
        "- Status: Active",
        "- Status: Withdrawn",
    )
    files["docs/decisions/DEC-2026-01-03-retire.md"] = DECISION.format(
        ident="DEC-2026-01-03-retire",
        date="2026-01-01",
    )
    expect("L-04 order", files, [], 1, "dated 2026-01-01 is before 2026-01-02")
    expect(
        "L-04 criticality decider",
        changed(good, "- Determined by: Alice", "- Determined by: Mallory"),
        [],
        1,
        "Criticality: Decided by 'Mallory' differs",
    )


def range_cases() -> None:
    """C-05, C-06, L-04: history is kept by CLM id across a range."""
    withdrawn = claim("Withdrawn", HISTORY + WITHDRAWN)
    # Enough new text that git sees a delete and an add, not a rename.
    padding = "\n".join(f"Unrelated sentence number {n}." for n in range(400))
    fresh = claim(history=HISTORY, title="Something else").replace(
        "returns the sum of two numbers.",
        f"returns the sum of two numbers.\n\n{padding}",
    )
    scenarios: list[tuple[str, dict[str, str | None], int, str]] = [
        # C-05: delete the Withdrawn record and add a new Active one, same id.
        (
            "C-05 delete and re-add",
            {"docs/claims/CLM-001-add.md": None, "docs/claims/CLM-001-new.md": fresh},
            1,
            "were changed or removed",
        ),
        # C-05: rename and rewrite the history in place.
        (
            "C-05 rename",
            {"docs/claims/CLM-001-add.md": None, "docs/claims/CLM-001-x.md": claim()},
            1,
            "were changed or removed",
        ),
        # C-06: delete the last record.
        (
            "C-06 delete all",
            {"docs/claims/CLM-001-add.md": None},
            1,
            "it was deleted or renamed in the range",
        ),
        # A rename that keeps the history is a NOTICE.
        (
            "rename kept",
            {"docs/claims/CLM-001-add.md": None, "docs/claims/CLM-001-y.md": withdrawn},
            0,
            "renamed from docs/claims/CLM-001-add.md",
        ),
    ]
    for name, change, want, needle in scenarios:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            git(root, "init", "-q")
            write(root, {**base_files(), "docs/claims/CLM-001-add.md": withdrawn})
            commit(root, "base")
            git(root, "branch", "base")
            write(root, change)
            commit(root, "head")
            expect(name, {}, ["base..HEAD"], want, needle, repo=root)
    # L-04: two new rows, the second dated before the first.
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        git(root, "init", "-q")
        write(root, {**base_files(), "docs/claims/CLM-001-add.md": claim("Draft", "")})
        commit(root, "base")
        git(root, "branch", "base")
        late = WITHDRAWN.replace("| 2026-01-03 |", "| 2026-01-01 |")
        write(root, {"docs/claims/CLM-001-add.md": claim("Withdrawn", HISTORY + late)})
        commit(root, "head")
        expect(
            "L-04 range order",
            {},
            ["base..HEAD"],
            1,
            "new status-history row dated",
            repo=root,
        )


DRAFT_ROW = "| 2026-01-01 | Draft | drafted | Alice | - |\n"
BROKEN_ROW = "| 2026-01-05 | Active | accepted | Alice | DEC-2026-01-05-missing |\n"


def broken_claim() -> str:
    """Return an Active record citing a missing decision and specification."""
    return claim("Active", DRAFT_ROW + BROKEN_ROW).replace(
        "`specs/add.md`\n- Spec",
        "`specs/missing.md`\n- Spec",
    )


def head_cases() -> None:
    """R-C3: with <base>..<head>, every check reads the <head> commit."""
    draft = claim("Draft", DRAFT_ROW)
    no_claims = {k: v for k, v in base_files().items() if not k.startswith("docs/c")}
    scenarios: list[tuple[str, dict[str, str | None], str]] = [
        # Repro 1: main has a valid Draft; feature makes it Active, citing a
        # missing DEC and a missing governing specification.
        ("R-C3 changed on another branch", {**base_files(), CLM: draft}, "0 error"),
        # Repro 2: main has no records; feature adds a broken one.
        ("R-C3 added on another branch", no_claims, "NOTICE no claim records"),
    ]
    for name, base, at_base in scenarios:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            git(root, "init", "-q", "-b", "main")
            write(root, base)
            commit(root, "base")
            expect(f"{name}: main passes", {}, [], 0, at_base, repo=root)
            git(root, "checkout", "-q", "-b", "feature")
            write(root, {CLM: broken_claim()})
            commit(root, "feature")
            git(root, "checkout", "-q", "main")
            for want in (
                "DEC-2026-01-05-missing has no file",
                "path 'specs/missing.md' does not exist",
            ):
                expect(name, {}, ["main..feature"], 1, want, repo=root)


def worktree_cases() -> None:
    """R-C3: with <base>..<head>, the working tree is not read."""
    draft = claim("Draft", DRAFT_ROW)
    # R-C3: the working tree is not read; a fix left uncommitted does not
    # hide a broken commit, and an uncommitted break does not fail a good one.
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        git(root, "init", "-q", "-b", "main")
        write(root, {**base_files(), CLM: draft})
        commit(root, "base")
        write(root, {CLM: broken_claim()})
        commit(root, "broken")
        expect(
            "R-C3 uncommitted fix",
            {CLM: draft},
            ["main~1..HEAD"],
            1,
            "DEC-2026-01-05-missing has no file",
            repo=root,
        )
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        git(root, "init", "-q", "-b", "main")
        write(root, {**base_files(), CLM: draft})
        commit(root, "base")
        write(root, {"src/other.rs": "x\n"})
        commit(root, "unrelated")
        expect(
            "R-C3 uncommitted break",
            {CLM: broken_claim(), "specs/add.md": "changed\n"},
            ["main~1..HEAD"],
            0,
            "1 record(s): 0 error(s)",
            repo=root,
        )


def pilot_cases() -> None:
    """Pilot findings F5, F13, F14."""
    good = claim()
    manifest = "docs/assurance/protected-inputs.sha256"
    empty = "# Protected inputs.\n#@protected-dir specs\n"
    other = f"{'0' * 64}  src/add.rs\n"
    draft = claim(status="Draft", history="")
    not_listed = f"specs/add.md: not listed in {manifest}; the record has {SPEC_SHA}"
    # F13: before the manifest has entries, a Draft record's protected
    # inputs are open; an Active record's are still an ERROR.
    expect(
        "F13 empty manifest, Draft",
        {**base_files(), CLM: draft, manifest: empty},
        [],
        0,
        f"OPEN {CLM}: {not_listed} (the manifest has no entries yet)",
    )
    expect(
        "F13 empty manifest notice",
        {**base_files(), CLM: draft, manifest: empty},
        [],
        0,
        f"NOTICE {manifest} lists no entries yet",
    )
    expect(
        "F13 empty manifest, Active",
        {**base_files(), manifest: empty},
        [],
        1,
        f"ERROR {CLM}: {not_listed}",
    )
    expect(
        "F13 manifest with entries, Draft not listed",
        {**base_files(), CLM: draft, manifest: other},
        [],
        1,
        f"ERROR {CLM}: {not_listed}",
    )
    expect(
        "F13 manifest digest differs",
        {**base_files(), manifest: f"{'1' * 64}  specs/add.md\n"},
        [],
        1,
        f"specs/add.md: {manifest} has {'1' * 64}; the record has {SPEC_SHA}",
    )
    expect(
        "F13 manifest lists the input",
        {**base_files(), manifest: f"{SPEC_SHA}  specs/add.md\n"},
        [],
        0,
        "1 record(s): 0 error(s)",
    )
    # F14: the verified configuration digest is a required field.
    expect(
        "F14 verified configuration digest required",
        changed(good, "- Verified configuration digest: n/a: no release binding\n", ""),
        [],
        1,
        "Verified identity: field 'Verified configuration digest' is missing",
    )
    # F5: an autolink is not a bare path.
    expect(
        "F5 autolink evidence",
        changed(
            good,
            "| tested | `tests/add.rs` | Alice |",
            "| tested | `tests/add.rs`; <https://example.invalid/run/1> | Alice |",
        ),
        [],
        0,
        "1 record(s): 0 error(s)",
    )
    # N16: a cell that holds only an autolink is filled in, in every column
    # the template asks for a URL; a cell that holds a <placeholder> is not.
    run = "<https://example.invalid/run/1>"
    for label, old, new in (
        ("route result", "| none | pass |", f"| none | {run} |"),
        ("chain evidence", "| tested | `tests/add.rs` |", f"| tested | {run} |"),
        ("control evidence", "| `tests/add.rs` | rejected |", f"| {run} | rejected |"),
    ):
        expect(
            f"N16 autolink-only {label}",
            changed(good, old, new),
            [],
            0,
            "1 record(s): 0 error(s)",
        )
    expect(
        "N16 placeholder result",
        changed(good, "| none | pass |", "| none | <result> |"),
        [],
        1,
        "Result is not filled in",
    )


def main() -> int:
    """Run every case and report failures."""
    if not TEMPLATE.is_file():
        sys.exit(f"FAIL: {TEMPLATE} is missing")
    python315()
    form_cases()
    review_cases()
    parser_cases()
    date_cases()
    range_cases()
    head_cases()
    worktree_cases()
    pilot_cases()
    for failure in FAILURES:
        sys.stderr.write(f"FAIL {failure}\n")
    if FAILURES:
        return 1
    sys.stdout.write("claim-record-check behavior tests passed\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

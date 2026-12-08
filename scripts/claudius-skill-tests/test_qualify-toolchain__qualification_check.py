#!/usr/bin/env python3
"""Behavior tests for the qualify-toolchain skill's qualification-check.py."""

import hashlib
import shutil
import subprocess  # noqa: S404 - runs the check and git with fixed arguments
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SKILL = ROOT / "config/claudius/skills/qualify-toolchain/assets"
TEMPLATE = SKILL / "qualification-check.py.template"
FAILURES: list[str] = []

SPEC = "the specification\n"
LOG = "logs/run.txt"
TRIAL = "docs/qualification/example/trial-001.md"
BOUNDARY = "| Correspondence evidence or assumption |"
EXITS = (
    "A required result is missing",
    "A relevant operation is unsupported by the route",
    "An exclusion was not planned",
    "A proof placeholder (such as `sorry`) is present",
    "An unapproved axiom or assumption is used",
    "A result is unknown or undetermined",
    "A step timed out",
    "A check did not complete",
)
CONTROLS = (
    ("Semantic mutant of the implementation", "rejected"),
    ("Required obligation removed", "rejected"),
    ("Known-valid control", "accepted"),
)


def field_table(rows: dict[str, str]) -> str:
    """Return a Field/Value table."""
    body = "".join(f"| {name} | {value} |\n" for name, value in rows.items())
    return f"| Field | Value |\n| --- | --- |\n{body}"


def trial() -> str:
    """Return a complete trial record (route example, trial 001)."""
    trial_fields = dict.fromkeys(
        (
            "Purpose",
            "Acceptance criteria",
            "Governing requirement",
            "Claims in scope",
            "Date run",
            "Run by",
            "Directed by",
            "Responsible developer",
        ),
        "x",
    )
    scope_fields = dict.fromkeys(
        (
            "Source revision",
            "Source content digest",
            "Reachable public API",
            "Host triple",
            "Target triple",
            "CPU features",
            "Cargo features",
            "cfg settings",
            "Overflow and panic settings",
            "Extraction compiler",
            "Production compiler",
            "Isolation environment",
            "Differences from production configuration",
            "Treatment of each difference",
            "Verified configuration digest",
            "Verifier bundle digests",
        ),
        "x",
    )
    person = dict.fromkeys(
        (
            "Reviewed by",
            "Review date",
            "Reviewer produced or directed this work",
            "What the review examined",
            "Limits of independence",
        ),
        "Bob",
    )
    exits = "".join(f"| {name} | no | `{LOG}` |\n" for name in EXITS)
    controls = "".join(
        f"| {name} | {want} | {want} (exit 1) | `{LOG}` |\n" for name, want in CONTROLS
    )
    sha = hashlib.sha256(SPEC.encode()).hexdigest()
    return f"""# Trial 001 of route `example`

<!-- comments are not read -->

## Trial

{
        field_table({
            "Trial": "example/trial-001",
            "Route": "example",
            "Gates addressed": "`proof-validation`",
            "Run by kind": "AI system",
            **trial_fields,
        })
    }
## Scope and configuration

{field_table(scope_fields)}
## Tool identities

| Tool | Role | Version | Immutable identity | Pin file |
| --- | --- | --- | --- | --- |
| rustc | compiler | 1.80.0 | sha | `rust-toolchain.toml` |
| z3 | solver | 4.13.0 | sha | - |

## Inputs

| Input | Path | SHA-256 |
| --- | --- | --- |
| spec | `specs/spec.md` | {sha} |

## Procedure

cargo test

## Trusted boundary

| Item | Kind | Purpose | Semantic contract | Owner {BOUNDARY}
| --- | --- | --- | --- | --- | --- |
| rustc | compiler | build | the language | Alice | assumed |

## Observed results

| Step | Command | Exit status | Result | Evidence |
| --- | --- | --- | --- | --- |
| 1 | cargo test | 0 | pass | `{LOG}` |

## Exit conditions

| Condition | Observed | Evidence |
| --- | --- | --- |
{exits}
## Negative controls

| Control | Expected outcome | Observed outcome | Evidence |
| --- | --- | --- | --- |
{controls}
## Gate evidence

| Gate | Evidence | What it shows | What it does not show |
| --- | --- | --- | --- |
| proof-validation | `{LOG}` | the run | soundness |

## Earlier failures carried as regression cases

| Barrier | From trial | State | Evidence |
| --- | --- | --- | --- |

## Deviations

None.

## Limits

Only the example.

## Review

{field_table(person)}
## Decision

{
        field_table({
            "Decision record": "-",
            "State recorded by that decision": "-",
            "Scope recorded by that decision": "-",
        })
    }"""


def python315() -> str:
    """Return a Python 3.15 interpreter, or fail the test run."""
    if sys.version_info >= (3, 15):
        return sys.executable
    found = shutil.which("python3.15")
    if not found:
        sys.exit("FAIL: Python 3.15 is required to run the check; none found")
    return found


def expect(
    name: str,
    files: dict[str, str],
    arguments: list[str],
    want: int,
    needles: tuple[str, ...],
) -> None:
    """Run the check on files and assert the exit status and output lines.

    A path ending in "/" is created as a directory; a value starting with
    "->" makes a symbolic link to the rest of the value.
    """
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        for relative, text in files.items():
            (root / relative).parent.mkdir(parents=True, exist_ok=True)
            if relative.endswith("/"):
                (root / relative).mkdir(exist_ok=True)
            elif text.startswith("->"):
                (root / relative).symlink_to(text[2:])
            else:
                (root / relative).write_text(text, encoding="utf-8")
        result = subprocess.run(
            [python315(), str(TEMPLATE), "--root", tmp, *arguments],
            capture_output=True,
            text=True,
            check=False,
        )
    output = result.stdout + result.stderr
    missing = [needle for needle in needles if needle not in output]
    if result.returncode != want or missing:
        FAILURES.append(
            f"{name}: exit {result.returncode} (want {want}), missing {missing}\n"
            f"{output}",
        )


def files(
    record: str | None = None,
    pin: str = '[toolchain]\nchannel = "1.80.0"\n',
) -> dict[str, str]:
    """Return a repository with one trial record and its evidence."""
    return {
        TRIAL: record or trial(),
        "rust-toolchain.toml": pin,
        "specs/spec.md": SPEC,
        LOG: "ok\n",
    }


def edited(old: str, new: str) -> dict[str, str]:
    """Return the passing files with one replacement in the trial record."""
    text = trial()
    if old not in text:
        sys.exit(f"FAIL: fixture text '{old}' not found")
    return files(text.replace(old, new, 1))


def review_cases() -> None:
    """Round-2 findings R-M5 and R-L2."""
    evidence = "| proof-validation | `logs/run.txt` |"
    # R-M5 (1): gate evidence must be a regular file, not "." or a directory
    # or a symbolic link.
    for label, value, extra in (
        ("R-M5 evidence dot", "`.`", {}),
        ("R-M5 evidence directory", "`logs`", {}),
        ("R-M5 evidence symlink", "`logs/link.txt`", {"logs/link.txt": "->run.txt"}),
    ):
        expect(
            label,
            {**edited(evidence, f"| proof-validation | {value} |"), **extra},
            [],
            1,
            ("missing\t", "| proof-validation | trial-001.md | missing |"),
        )
    # R-M5 (2): Run by kind is person, AI system, or tool.
    expect(
        "R-M5 run by kind",
        edited("| Run by kind | AI system |", "| Run by kind | wizard |"),
        [],
        1,
        (f"invalid\t{TRIAL}\tTrial: Run by kind",),
    )
    expect(
        "R-M5 run by kind case",
        edited("| Run by kind | AI system |", "| Run by kind | ai system |"),
        [],
        0,
        ("0 finding(s)",),
    )
    # R-M5 (3): a known-bad control matches ignoring case and spacing.
    for label, control in (
        ("R-M5 control case", "semantic mutant of the implementation"),
        ("R-M5 control spacing", "Semantic  mutant of the implementation."),
        ("R-M5 control detail", "Required obligation removed (lemma 3)"),
    ):
        name = CONTROLS[0][0] if "mutant" in control else CONTROLS[1][0]
        expect(
            label,
            edited(
                f"| {name} | rejected | rejected (exit 1) |",
                f"| {control} | accepted | accepted (exit 0) |",
            ),
            [],
            1,
            ("a known-bad control is expected rejected",),
        )
    # R-L2: an evidence directory named after a trial is not a stray file,
    # and the decisions README is not a decision record.
    expect(
        "R-L2 trial evidence directory",
        {**files(), "docs/qualification/example/trial-001/": ""},
        [],
        0,
        ("0 finding(s) in 1 record(s)",),
    )
    expect(
        "R-L2 trial-named directory ending in .md",
        {**files(), "docs/qualification/example/trial-002.md/": ""},
        [],
        1,
        ("invalid\tdocs/qualification/example/trial-002.md\tfile name",),
    )
    mention = "see docs/qualification/example/ for details\n"
    expect(
        "R-L2 README not a decision record",
        {**files(), "docs/decisions/README.md": mention},
        [],
        0,
        ("decision records referencing it: 0",),
    )
    expect(
        "R-L2 decision record counted",
        {
            **files(),
            "docs/decisions/README.md": mention,
            "docs/decisions/DEC-2026-01-02-route.md": mention,
        },
        [],
        0,
        ("decision records referencing it: 1",),
    )


def na_cases() -> None:
    """Pilot findings F5, F11, F14, F16: autolinks, n/a rows, person cells."""
    url = "https://example.invalid/runs/1"
    gate = "| proof-validation | `logs/run.txt` |"
    # F5: an autolink is external evidence, as a bare URL is (MD034).
    expect(
        "F5 autolink gate evidence",
        edited(gate, f"| proof-validation | <{url}> |"),
        [],
        0,
        (f"external\t{TRIAL}\tgate proof-validation\t{url}", "| external |"),
    )
    expect(
        "F5 autolink observed result",
        edited("| 0 | pass | `logs/run.txt` |", f"| 0 | pass | <{url}> |"),
        [],
        0,
        (f"external\t{TRIAL}\tObserved results row 1\t{url}",),
    )
    expect(
        "F5 autolink that is not a URL",
        edited(gate, "| proof-validation | <logs/run.txt> |"),
        [],
        1,
        (f"missing\t{TRIAL}\tgate proof-validation",),
    )
    # F11: a control or exit condition that does not apply, with a reason.
    stale = "| Stale generated output | rejected | n/a — {} | n/a — {} |\n"
    known_valid = "| Known-valid control |"
    reason = "the route generates no output"
    expect(
        "F11 control n/a with reason",
        edited(known_valid, stale.format(reason, "none") + known_valid),
        [],
        0,
        (f"n/a\t{TRIAL}\tnegative control Stale generated output\t{reason}",),
    )
    for label, row, needle in (
        (
            "F11 control n/a without reason",
            "| Stale generated output | rejected | n/a | - |\n",
            "n/a needs a reason",
        ),
        (
            "F11 control n/a with TODO reason",
            "| Stale generated output | rejected | n/a — TODO | - |\n",
            "n/a needs a reason",
        ),
    ):
        expect(label, edited(known_valid, row + known_valid), [], 1, (needle,))
    mutant = "| Semantic mutant of the implementation | rejected | rejected (exit 1) |"
    removed = "| Required obligation removed | rejected | rejected (exit 1) |"
    text = trial().replace(
        mutant,
        "| Semantic mutant of the implementation | rejected | n/a — none |",
    )
    text = text.replace(removed, "| Required obligation removed | rejected | n/a — x |")
    expect(
        "F11 every known-bad control n/a",
        files(text),
        [],
        1,
        (f"missing\t{TRIAL}\tsection Negative controls\tno known-bad control",),
    )
    placeholder = "| A proof placeholder (such as `sorry`) is present |"
    expect(
        "F11 exit condition n/a",
        edited(
            f"{placeholder} no | `logs/run.txt` |",
            f"{placeholder} n/a — the route has no placeholder | n/a — none |",
        ),
        [],
        0,
        (f"n/a\t{TRIAL}\texit condition A proof placeholder",),
    )
    expect(
        "F11 exit condition bare n/a",
        edited(f"{placeholder} no |", f"{placeholder} n/a |"),
        [],
        1,
        ("n/a needs a reason",),
    )
    # Required evidence on a row that applies cannot be n/a.
    expect(
        "F11 evidence n/a on a row that applies",
        edited("| 0 | pass | `logs/run.txt` |", "| 0 | pass | n/a — not kept |"),
        [],
        1,
        (f"missing\t{TRIAL}\tObserved results row 1\tevidence is required: the row",),
    )
    expect(
        "F11 gate evidence n/a",
        edited(gate, "| proof-validation | n/a — not kept |"),
        [],
        1,
        (f"missing\t{TRIAL}\tgate proof-validation",),
    )
    # F11: a person's cell left TODO(user) is open; a plain TODO is missing.
    owner = "| the language | Alice |"
    expect(
        "F11 owner TODO(user) is open",
        edited(owner, "| the language | TODO(user) |"),
        [],
        0,
        (f"open\t{TRIAL}\tTrusted boundary row 1: Owner",),
    )
    expect(
        "F11 owner TODO is missing",
        edited(owner, "| the language | TODO |"),
        [],
        1,
        (f"missing\t{TRIAL}\tTrusted boundary row 1: Owner",),
    )
    expect(
        "F11 semantic contract TODO(user) is missing",
        edited(owner, "| TODO(user) | Alice |"),
        [],
        1,
        (f"missing\t{TRIAL}\tTrusted boundary row 1: Semantic contract",),
    )
    expect(
        "F11 acceptance criteria TODO(user) is open",
        edited("| Acceptance criteria | x |", "| Acceptance criteria | TODO(user) |"),
        [],
        0,
        (f"open\t{TRIAL}\tTrial: Acceptance criteria",),
    )
    # F14, F16: the verified configuration digest and verifier bundle digests.
    for name in ("Verified configuration digest", "Verifier bundle digests"):
        expect(
            f"F14/F16 {name} required",
            edited(f"| {name} | x |\n", ""),
            [],
            1,
            (f"missing\t{TRIAL}\tScope and configuration: {name}\tempty or TODO",),
        )


def main() -> int:
    """Run every case and report failures."""
    if not TEMPLATE.is_file():
        sys.exit(f"FAIL: {TEMPLATE} is missing")
    python315()
    expect(
        "pass",
        files(),
        [],
        0,
        ("0 finding(s) in 1 record(s)", "| proof-validation | trial-001.md | ok |"),
    )
    expect("nothing checked: no route", files(), ["other"], 2, ("nothing was checked",))
    expect(
        "nothing checked: no records",
        {"docs/qualification/x/notes.md": ""},
        [],
        2,
        ("nothing was checked",),
    )
    # M-03: an exit condition observed yes blocks the gates the trial addresses.
    expect(
        "M-03 exit condition yes",
        edited("| A step timed out | no |", "| A step timed out | yes |"),
        [],
        1,
        (
            f"blocked\t{TRIAL}\texit condition A step timed out",
            "| proof-validation | trial-001.md | blocked |",
        ),
    )
    expect(
        "M-03 negative control accepted",
        edited("| rejected | rejected (exit 1) |", "| rejected | accepted (exit 0) |"),
        [],
        1,
        (
            "negative control Semantic mutant",
            "| proof-validation | trial-001.md | blocked |",
        ),
    )
    expect(
        "M-03 known-bad control expected accepted",
        edited("| rejected | rejected (exit 1) |", "| accepted | accepted (exit 0) |"),
        [],
        1,
        ("a known-bad control is expected rejected",),
    )
    expect(
        "M-03 exit condition removed",
        edited("| A step timed out | no | `logs/run.txt` |\n", ""),
        [],
        1,
        ("exit condition A step timed out\trow not found",),
    )
    expect(
        "M-03 whole version",
        files(pin='[toolchain]\nchannel = "1.80.0"\n'),
        [],
        0,
        ("ok\tdocs/qualification/example/trial-001.md\ttool rustc",),
    )
    expect(
        "M-03 partial version",
        edited("| 1.80.0 |", "| 1.8 |"),
        [],
        1,
        ("stale\tdocs/qualification/example/trial-001.md\ttool rustc\t1.8 no longer",),
    )
    expect(
        "M-03 unpinned",
        files(),
        [],
        0,
        ("unpinned\tdocs/qualification/example/trial-001.md\ttool z3",),
    )
    expect(
        "M-03 evidence dash",
        edited("| 0 | pass | `logs/run.txt` |", "| 0 | pass | - |"),
        [],
        1,
        (f"missing\t{TRIAL}\tObserved results row 1\tno evidence recorded",),
    )
    # C-09: fenced content is not read; repeated sections and fields are invalid.
    expect(
        "C-09 fenced section ignored",
        edited(
            "cargo test\n\n## Trusted",
            "cargo test\n\n```\n## Exit conditions\n| A | yes | x |\n```\n\n## Trusted",
        ),
        [],
        0,
        ("0 finding(s)",),
    )
    expect(
        "C-09 repeated section",
        edited(
            "## Deviations",
            "## Exit conditions\n\n| Condition | Observed | Evidence |\n"
            "| --- | --- | --- |\n\n## Deviations",
        ),
        [],
        1,
        (f"invalid\t{TRIAL}\trecord\tsection '## Exit conditions' appears twice",),
    )
    expect(
        "C-09 repeated field",
        edited(
            "| Reviewed by | Bob |",
            "| Reviewed by | Bob |\n| Reviewed by | TODO(user) |",
        ),
        [],
        1,
        ("Review: Reviewed by\tappears more than once",),
    )
    expect(
        "C-09 second table",
        edited(
            "| 1 | cargo test | 0 | pass | `logs/run.txt` |\n",
            "| 1 | cargo test | 0 | pass | `logs/run.txt` |\n\n"
            "| Step | Command |\n| --- | --- |\n",
        ),
        [],
        1,
        ("a second table in the section is not read",),
    )
    # A misnamed trial file is reported, not skipped.
    expect(
        "misnamed trial",
        {**files(), "docs/qualification/example/trial-2.md": trial()},
        [],
        1,
        ("invalid\tdocs/qualification/example/trial-2.md\tfile name",),
    )
    review_cases()
    na_cases()
    for failure in FAILURES:
        sys.stderr.write(f"FAIL {failure}\n")
    if FAILURES:
        return 1
    sys.stdout.write("qualification-check behavior tests passed\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

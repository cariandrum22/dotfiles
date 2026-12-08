#!/usr/bin/env python3
"""Record templates pass markdownlint's defaults without per-file disables.

Pilot finding F5: a project that lints Markdown with markdownlint's defaults
had to wrap the assurance record templates and add per-file disables. Every
``*.md.template`` under ``assets/`` of the record skills is linted here with
the defaults, after its placeholders are replaced by neutral values, with
these settings only:

- MD013 ``tables: false``: a table row cannot be wrapped, and the checkers
  read one row per line. Prose and code blocks keep the 80-column limit.
- MD033 off: ``<short title>`` and similar placeholders are replaced when a
  record is filled; an autolink ``<https://...>`` is not HTML either way.
- MD041 off for the fragments that are merged into an existing file.
- MD018 off for the decisions README only: its ``#@claim-status-function``
  directive must start a line, because claim-record-check reads it there.

A missing markdownlint is a failure, and so is a glob that finds nothing.
"""

from __future__ import annotations

import json
import tempfile
from pathlib import Path
from typing import TYPE_CHECKING

import _harness as h  # noqa: PLC2701 - the shared test helpers

if TYPE_CHECKING:
    import subprocess

SKILLS = (
    "claim",
    "decision-record",
    "qualify-toolchain",
    "setup-assurance-governance",
    "setup-release-provenance",
    "setup-repository-baseline",
)
BASE = {"default": True, "MD013": {"tables": False}, "MD033": False}
# Template -> rules disabled for that file only, each with its reason above.
EXTRA = {
    "setup-assurance-governance/assets/pull_request_assurance.md.template": {
        "MD041": False,
    },
    "setup-assurance-governance/assets/CONTRIBUTING-assurance.md.template": {
        "MD041": False,
    },
    "decision-record/assets/decisions-README.md.template": {"MD018": False},
}


def templates() -> list[Path]:
    found = [
        path
        for skill in SKILLS
        for path in sorted((h.SKILLS / skill / "assets").rglob("*.md.template"))
    ]
    missing = [
        skill
        for skill in SKILLS
        if not any(path.is_relative_to(h.SKILLS / skill) for path in found)
    ]
    if missing:
        h.fail(f"no Markdown templates found for {missing}")
    for key in EXTRA:
        if not (h.SKILLS / key).is_file():
            h.fail(f"exception names a template that does not exist: {key}")
    return found


def markdownlint(config: Path, target: Path) -> subprocess.CompletedProcess[str]:
    """Run markdownlint with only `config`.

    markdownlint-cli also merges a `.markdownlint.*` file of its working
    directory, so it runs in the target's directory, never the repository's.
    """
    tool = h.require_tool("markdownlint")
    return h.run([tool, "--config", config, target], cwd=target.parent)


def lint(path: Path, tmp: Path) -> str:
    """Return markdownlint's complaints about one template, or ''."""
    relative = path.relative_to(h.SKILLS).as_posix()
    config = tmp / f"{relative.replace('/', '__')}.json"
    config.write_text(json.dumps({**BASE, **EXTRA.get(relative, {})}), "utf-8")
    target = tmp / relative.replace("/", "__").removesuffix(".template")
    text = path.read_text(encoding="utf-8")
    target.write_text(h.PLACEHOLDER.sub("placeholder", text), encoding="utf-8")
    result = markdownlint(config, target)
    if result.returncode == 0:
        return ""
    return f"{relative}:\n{(result.stdout + result.stderr).rstrip()}"


def test_record_templates() -> None:
    paths = templates()
    with tempfile.TemporaryDirectory(prefix="template-markdownlint-") as temp_dir:
        problems = [p for p in (lint(path, Path(temp_dir)) for path in paths) if p]
    print(f"checked: {len(paths)} Markdown template(s)")
    if problems:
        count = len(problems)
        h.fail(f"{count} template(s) fail markdownlint:\n" + "\n".join(problems))


def test_linter_still_reports_f5() -> None:
    # The settings above still catch what F5 was about.
    prose = " ".join(["word"] * 20)
    bad = f"# Record\n\n{prose}\n\nSee https://example.invalid/run/1 for the run.\n"
    with tempfile.TemporaryDirectory(prefix="template-markdownlint-") as temp_dir:
        tmp = Path(temp_dir)
        (tmp / "config.json").write_text(json.dumps(BASE), encoding="utf-8")
        (tmp / "bad.md").write_text(bad, encoding="utf-8")
        result = markdownlint(tmp / "config.json", tmp / "bad.md")
    output = result.stdout + result.stderr
    for rule in ("MD013", "MD034"):
        if rule not in output:
            h.fail(f"markdownlint did not report {rule}:\n{output}")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("linter still reports F5", test_linter_still_reports_f5),
                ("record templates", test_record_templates),
            ],
        ),
    )

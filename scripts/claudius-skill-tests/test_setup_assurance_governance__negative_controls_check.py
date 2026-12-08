#!/usr/bin/env python3
"""Behavior test for negative-controls-check.sh.template (C-18)."""

from __future__ import annotations

import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = (
    "setup-assurance-governance/assets/negative-controls/"
    "negative-controls-check.sh.template"
)
LIST_TEMPLATE = (
    "setup-assurance-governance/assets/negative-controls/negative-controls.txt.template"
)
CONTROLS = "docs/assurance/negative-controls.txt"


def check(controls: str | None, env: dict[str, str] | None = None) -> object:
    """Run the materialised check in a fresh repository with ``controls``."""
    with tempfile.TemporaryDirectory(prefix="negative-controls-") as temp_dir:
        root = Path(temp_dir)
        script = h.materialise(TEMPLATE, root / "scripts/negative-controls-check.sh")
        if controls is not None:
            h.write(root, {CONTROLS: controls})
        return h.run([h.require_tool("bash"), script], cwd=root, env=env)


def test_pass() -> None:
    result = check("NC-1 | gate | bad input | echo 'error: bad input'; exit 1\n")
    h.expect(result, 0, "all 1 control(s) were rejected", "rejected as expected")


def test_command_with_separator() -> None:
    # The command field may itself contain " | ".
    result = check("NC-1 | gate | bad input | echo 'bad input' | cat; exit 3\n")
    h.expect(result, 0, "rejected the input as expected (exit 3)", "pipeline")
    result = check("NC-1 | gate | bad input | echo 'bad input' | cat\n")
    h.expect(result, 1, "gate ACCEPTED a known-bad input", "pipeline exit 0")


def test_accepted() -> None:
    result = check("NC-1 | gate | bad input | echo bad input\n")
    h.expect(result, 1, "gate ACCEPTED a known-bad input", "exit 0 fails")


def test_wrong_diagnostic() -> None:
    result = check("NC-1 | gate | bad input | echo other reason; exit 1\n")
    h.expect(result, 1, "without the expected diagnostic", "wrong reason")


def test_cannot_run() -> None:
    result = check("NC-1 | gate | x | ./no-such-command\n")
    h.expect(result, 1, "could not run (exit 127)", "exit 127")


def test_signal() -> None:
    result = check("NC-1 | gate | x | echo x; kill -TERM $$\n")
    h.expect(result, 1, "terminated by a signal (exit 143)", "signal")


def test_timeout() -> None:
    result = check(
        "NC-1 | gate | x | echo x; sleep 30; exit 1\n",
        {"NEGATIVE_CONTROLS_TIMEOUT": "1"},
    )
    h.expect(result, 1, "a timeout is not a rejection", "timeout")


def test_malformed_entries() -> None:
    result = check("NC-1 | gate | x\n")
    h.expect(result, 1, "malformed line", "missing field")
    result = check("NC 1 | gate | x | exit 1\n")
    h.expect(result, 1, "control id must be non-empty", "bad id")
    result = check(
        "NC-1 | gate | x | echo x; exit 1\nNC-1 | gate | x | echo x; exit 1\n",
    )
    h.expect(result, 1, "listed more than once", "duplicate id")
    result = check("NC-1 |  | x | exit 1\n")
    h.expect(result, 1, "needs a checker", "empty checker")


def test_one_failure_among_passes() -> None:
    result = check(
        "NC-1 | gate | x | echo x; exit 1\nNC-2 | gate | y | echo y\n",
    )
    h.expect(result, 1, "1 problem(s); 1 of 2 control(s)", "mixed")


def test_nothing_checked() -> None:
    result = check(None)
    h.expect(result, 1, "nothing was checked", "missing list")
    unfilled = h.template_path(LIST_TEMPLATE).read_text(encoding="utf-8")
    result = check(unfilled)
    h.expect(result, 1, "lists no controls", "unfilled template")
    h.expect(result, 1, "nothing was checked", "unfilled template")
    for value in ("0", "abc", "05"):
        result = check(
            "NC-1 | gate | x | exit 1\n",
            {"NEGATIVE_CONTROLS_TIMEOUT": value},
        )
        h.expect(result, 1, "must be a positive whole number", f"timeout {value}")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("command with separator", test_command_with_separator),
                ("accepted known-bad input", test_accepted),
                ("wrong diagnostic", test_wrong_diagnostic),
                ("command cannot run", test_cannot_run),
                ("killed by a signal", test_signal),
                ("timeout", test_timeout),
                ("malformed entries", test_malformed_entries),
                ("one failure among passes", test_one_failure_among_passes),
                ("nothing checked", test_nothing_checked),
            ],
        ),
    )

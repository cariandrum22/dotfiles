#!/usr/bin/env python3
"""Behavior test for lean-proof-gate.sh.template (C-18).

lake and timeout are stubs: lake's build exit codes and the audit output are
set per case; the timeout stub runs the command, or exits 124 when its
arguments contain $TIMEOUT_ON.
"""

from __future__ import annotations

import os
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-lean-lint/assets/lean-proof-gate.sh.template"
MANIFEST = "verification/lean-theorems.txt"
ALLOWLIST = "verification/lean-axiom-allowlist.txt"
AUDIT = "scripts/lean-axiom-audit.lean"
THEOREMS = "# module theorem\nProj.A Proj.A.t1\nProj.B Proj.B.t2  # second\n\n"
GOOD_AUDIT = (
    "lean-axiom-audit: pass: Proj.A.t1\n"
    "lean-axiom-audit: pass: Proj.B.t2\n"
    "lean-axiom-audit: OK 2\n"
)
LAKE = """case "$1" in
build)
  if [ "$#" -eq 2 ]; then exit "${LAKE_BUILD_ALL_EXIT:-0}"; fi
  exit "${LAKE_BUILD_MODULES_EXIT:-0}"
  ;;
env)
  cat "$AUDIT_OUTPUT"
  exit "${AUDIT_EXIT:-0}"
  ;;
esac
echo "unexpected lake call: $*" >&2
exit 99
"""
TIMEOUT = """shift
case " $* " in
*" ${TIMEOUT_ON:-no-such-command} "*) exit 124 ;;
esac
exec "$@"
"""
# Tools the gate uses besides lake and timeout.
BASE_TOOLS = (
    "bash",
    "sed",
    "awk",
    "wc",
    "tr",
    "sort",
    "grep",
    "mktemp",
    "rm",
    "cat",
    "tail",
)


class Fixture:
    def __init__(self, root: Path) -> None:
        self.root = root
        self.script = h.materialise(TEMPLATE, root / "repo/scripts/lean-proof-gate.sh")
        self.repo = root / "repo"
        self.log = root / "lake.log"
        self.audit_output = root / "audit.out"
        self.audit_output.write_text(GOOD_AUDIT, encoding="utf-8")
        h.write(
            self.repo,
            {MANIFEST: THEOREMS, ALLOWLIST: "propext\n", AUDIT: "-- audit\n"},
        )
        self.base = root / "base-bin"
        for tool in BASE_TOOLS:
            self.base.mkdir(exist_ok=True)
            (self.base / tool).symlink_to(h.require_tool(tool))
        self.stubs = root / "stubs"
        h.stub_tool(self.stubs, "lake", record=self.log, script=LAKE)
        h.stub_tool(self.stubs, "timeout", script=TIMEOUT)

    def gate(
        self,
        env: dict[str, str] | None = None,
        *,
        path: str | None = None,
    ) -> object:
        merged = {
            "PATH": path or os.pathsep.join([str(self.stubs), str(self.base)]),
            "AUDIT_OUTPUT": str(self.audit_output),
            **(env or {}),
        }
        return h.run([self.base / "bash", self.script], cwd=self.repo, env=merged)


def with_fixture(case: object) -> object:
    def wrapped() -> None:
        with tempfile.TemporaryDirectory(prefix="lean-proof-gate-") as temp_dir:
            case(Fixture(Path(temp_dir)))  # type: ignore[operator]

    return wrapped


@with_fixture
def test_pass(fixture: Fixture) -> None:
    h.expect(fixture.gate(), 0, "lean-proof-gate: passed for 2 theorem(s).", "pass")
    calls = fixture.log.read_text(encoding="utf-8").split("--\n")
    want = [
        "build\n--wfail\n",
        "build\n--wfail\n+Proj.A\n+Proj.B\n",
        f"env\nlean\n--run\n{AUDIT}\n{MANIFEST}\n{ALLOWLIST}\n",
    ]
    if calls[:3] != want:
        h.fail(f"pass: unexpected lake calls: {calls}")


@with_fixture
def test_build_failures(fixture: Fixture) -> None:
    result = fixture.gate({"LAKE_BUILD_ALL_EXIT": "1"})
    h.expect(result, 1, "lake build --wfail exited with status 1", "build fails")
    result = fixture.gate({"LAKE_BUILD_MODULES_EXIT": "2"})
    h.expect(result, 1, "of the listed modules exited with status 2", "modules fail")
    result = fixture.gate({"TIMEOUT_ON": "build"})
    h.expect(result, 1, "lake build --wfail timed out after 1800s", "build timeout")


@with_fixture
def test_audit_failures(fixture: Fixture) -> None:
    result = fixture.gate({"AUDIT_EXIT": "1"})
    h.expect(result, 1, "axiom audit exited with status 1", "audit fails")
    result = fixture.gate({"TIMEOUT_ON": "env"})
    h.expect(result, 1, "axiom audit timed out after 300s", "audit timeout")
    fixture.audit_output.write_text(
        GOOD_AUDIT.replace("OK 2", "OK 1"),
        encoding="utf-8",
    )
    result = fixture.gate()
    h.expect(result, 1, "did not report 'OK 2' as its final line", "wrong total")
    fixture.audit_output.write_text(GOOD_AUDIT + "trailing\n", encoding="utf-8")
    result = fixture.gate()
    h.expect(result, 1, "did not report 'OK 2'", "OK not last")
    one_pass = GOOD_AUDIT.replace("lean-axiom-audit: pass: Proj.B.t2\n", "")
    fixture.audit_output.write_text(one_pass, encoding="utf-8")
    result = fixture.gate()
    h.expect(result, 1, "reported 1 passing theorem(s), expected 2", "missing pass")
    fixture.audit_output.write_text("", encoding="utf-8")
    h.expect(fixture.gate(), 1, "did not report 'OK 2'", "empty audit output")


@with_fixture
def test_manifest_errors(fixture: Fixture) -> None:
    h.write(fixture.repo, {MANIFEST: "Proj.A\n"})
    h.expect(
        fixture.gate(),
        1,
        "every entry must be '<module> <theorem name>'",
        "1 field",
    )
    h.write(fixture.repo, {MANIFEST: "Proj.A t1 extra\n"})
    h.expect(fixture.gate(), 1, "every entry must be", "3 fields")


@with_fixture
def test_missing_tools(fixture: Fixture) -> None:
    lake_only = fixture.root / "lake-only"
    h.stub_tool(lake_only, "lake", script=LAKE)
    path = os.pathsep.join([str(lake_only), str(fixture.base)])
    result = fixture.gate(path=path)
    h.expect(result, 1, "no timeout command (timeout or gtimeout)", "no timeout")
    timeout_only = fixture.root / "timeout-only"
    h.stub_tool(timeout_only, "timeout", script=TIMEOUT)
    path = os.pathsep.join([str(timeout_only), str(fixture.base)])
    h.expect(fixture.gate(path=path), 1, "lake not found on PATH", "no lake")


@with_fixture
def test_nothing_checked(fixture: Fixture) -> None:
    h.write(fixture.repo, {MANIFEST: "# only comments\n\n"})
    h.expect(fixture.gate(), 1, "lists no theorems", "empty manifest")
    if fixture.log.exists():
        h.fail("empty manifest: lake ran although nothing was listed")
    for relative, needle in (
        (MANIFEST, "theorem manifest"),
        (ALLOWLIST, "axiom allow-list"),
        (AUDIT, "axiom audit script"),
    ):
        h.write(fixture.repo, {MANIFEST: THEOREMS})
        (fixture.repo / relative).unlink()
        h.expect(fixture.gate(), 1, f"{needle} {relative} not found", f"no {relative}")
        h.write(fixture.repo, {relative: "x\n"})


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("build failures", test_build_failures),
                ("audit failures", test_audit_failures),
                ("manifest errors", test_manifest_errors),
                ("missing tools", test_missing_tools),
                ("nothing checked", test_nothing_checked),
            ],
        ),
    )

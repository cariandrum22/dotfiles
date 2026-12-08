#!/usr/bin/env python3
"""Behavior test for setup-kani's kani-check.sh template.

A fixture git repository holds two proof harnesses, the manifest, the pinned
version, and filled-in assumptions records. A stub ``cargo`` answers
``cargo kani --version`` and replays recorded-shape ``cargo kani`` output
from ``$KANI_OUTPUT`` with exit ``$KANI_EXIT``; a stub ``timeout`` runs the
command or exits 124 when ``$TIMEOUT_EXPIRES`` is set. Each case runs under
every available bash (PATH bash and /bin/bash, which is 3.2 on macOS).
"""

from __future__ import annotations

import hashlib
import os
import tempfile
from pathlib import Path
from typing import TYPE_CHECKING

import _harness as h  # noqa: PLC2701 - the shared test helpers

if TYPE_CHECKING:
    import subprocess
    from collections.abc import Callable

SKILL = "setup-kani/assets"
VERSION = "0.68.0"
HARNESSES = ("proofs::check_parse", "proofs::check_len")
SOURCE = """\
pub fn parse(x: u8) -> u8 { x }

#[cfg(kani)]
mod proofs {
    // #[kani::proof]
    // fn commented_out() {}

    #[kani::proof]
    fn check_parse() {
        let x: u8 = kani::any();
        assert_eq!(super::parse(x), x);
    }

    #[kani::proof]
    #[kani::unwind(4)]
    pub fn check_len() {}
}
"""
CARGO = f"""\
if [ "$1 $2" = "kani --version" ]; then
  if [ -n "${{KANI_VERSION_FAILS:-}}" ]; then
    echo "error: no such command: \\`kani\\`" >&2
    exit 101
  fi
  echo "Kani Rust Verifier ${{KANI_REPORTED_VERSION:-{VERSION}}} (cargo plugin)"
  exit 0
fi
cat "$KANI_OUTPUT"
exit "${{KANI_EXIT:-0}}"
"""
TIMEOUT = """\
if [ -n "${TIMEOUT_EXPIRES:-}" ]; then exit 124; fi
shift
exec "$@"
"""


def harness_output(
    name: str,
    *,
    failed: int = 0,
    total: int = 3,
    verdict: str = "SUCCESSFUL",
    extra: str = "",
) -> str:
    status = "FAILURE" if failed else "SUCCESS"
    return f"""\
Checking harness {name}...
CBMC 6.7.1 (cbmc-6.7.1)
CBMC version 6.7.1 (cbmc-6.7.1) 64-bit arm64 macos
Runtime Symex: 0.01s
size of program expression: 120 steps
Generated 3 VCC(s), 0 remaining after simplification
Runtime Postprocess Equation: 1e-05s

RESULTS:
Check 1: {name}.assertion.1
\t - Status: {status}
\t - Description: "assertion failed: super::parse(x) == x"
\t - Location: src/lib.rs:11:9 in function {name}
{extra}

SUMMARY:
 ** {failed} of {total} failed

VERIFICATION:- {verdict}
Verification Time: 0.05s

"""


def summary(ok: int, failures: int, total: int) -> str:
    return (
        "Manual Harness Summary:\n"
        f"Complete - {ok} successfully verified harnesses, {failures} failures, "
        f"{total} total.\n"
    )


GOOD_RUN = (
    f"Kani Rust Verifier {VERSION} (cargo plugin)\n"
    + "".join(harness_output(name) for name in HARNESSES)
    + summary(2, 0, 2)
)


def shells() -> list[str]:
    found = [h.require_tool("bash")]
    if Path("/bin/bash").is_file() and "/bin/bash" not in found:
        found.append("/bin/bash")
    return found


class Fixture:
    def __init__(self, tmp: Path) -> None:
        self.root = h.git_repo(tmp / "repo")
        # The records are Markdown files; a global ignore rule of the machine
        # running the test (such as `*.md`) must not keep them uncommitted.
        h.git(self.root, "config", "core.excludesFile", "/dev/null")
        self.script = h.materialise(
            f"{SKILL}/kani-check.sh.template",
            self.root / "scripts/kani-check.sh",
        )
        files = {
            "src/lib.rs": SOURCE,
            "verification/kani-harnesses.txt": (
                "# required harnesses\n" + "\n".join(HARNESSES) + "\n"
            ),
            "verification/kani-version.txt": f"# pinned\n{VERSION}\n",
        }
        h.write(self.root, files)
        for name in HARNESSES:
            h.materialise(
                f"{SKILL}/harness-assumptions.md.template",
                self.root
                / f"verification/kani-assumptions/{name.replace('::', '__')}.md",
                {
                    "__HARNESS__": name,
                    "__SOURCE_FILE__": "src/lib.rs",
                    "TODO(user)": "none: test fixture",
                },
            )
        h.commit(self.root, "chore: fixture")
        self.stubs = tmp / "stubs"
        self.calls = tmp / "cargo-calls.txt"
        h.stub_tool(self.stubs, "cargo", record=self.calls, script=CARGO)
        h.stub_tool(self.stubs, "timeout", script=TIMEOUT)
        self.output = tmp / "kani-output.txt"
        self.output.write_text(GOOD_RUN, encoding="utf-8")
        self.kani_home = tmp / "kani-home"
        self.bundle = self.kani_home / f"kani-{VERSION}"
        h.write(
            self.bundle,
            {
                "bin/cbmc": "cbmc binary\n",
                "bin/goto-cc": "goto-cc binary\n",
                "lib/libstd.rlib": "library\n",
            },
        )
        (self.bundle / "toolchain").symlink_to(tmp)
        self.env = {
            "PATH": f"{self.stubs}:{clean_path()}",
            "KANI_OUTPUT": str(self.output),
            "KANI_HOME": str(self.kani_home),
        }

    def run(
        self,
        shell: str,
        mode: str = "verify",
        env: dict[str, str] | None = None,
    ) -> subprocess.CompletedProcess[str]:
        self.calls.unlink(missing_ok=True)
        return h.run(
            [shell, "scripts/kani-check.sh", mode],
            cwd=self.root,
            env=self.env | (env or {}),
        )

    def kani_runs(self) -> list[list[str]]:
        if not self.calls.exists():
            return []
        calls = self.calls.read_text().removesuffix("--\n").split("\n--\n")
        return [c.splitlines() for c in calls if c and c.split()[1:2] != ["--version"]]


def bundle_digest(bundle: Path) -> str:
    """The digest kani-check.sh prints: over sorted sha256sum lines."""
    files = sorted(
        "./" + path.relative_to(bundle).as_posix()
        for path in bundle.rglob("*")
        if path.is_file() and not path.is_symlink()
    )
    lines = "".join(
        f"{hashlib.sha256((bundle / name).read_bytes()).hexdigest()}  {name}\n"
        for name in files
    )
    return hashlib.sha256(lines.encode()).hexdigest()


def clean_path() -> str:
    """PATH without any real cargo, so only the stub can answer."""
    parts = os.environ.get("PATH", "").split(os.pathsep)
    return os.pathsep.join(p for p in parts if not (Path(p) / "cargo").exists())


def each_shell(check: Callable[[Fixture, str], None]) -> None:
    with tempfile.TemporaryDirectory(prefix="kani-check-") as temp_dir:
        fixture = Fixture(Path(temp_dir))
        for shell in shells():
            check(fixture, shell)


def expect_verify(
    output: str,
    code: int,
    needle: str,
    *,
    exit_code: int = 0,
    env: dict[str, str] | None = None,
) -> None:
    def check(fixture: Fixture, shell: str) -> None:
        fixture.output.write_text(output, encoding="utf-8")
        result = fixture.run(shell, env={"KANI_EXIT": str(exit_code)} | (env or {}))
        h.expect(result, code, needle, f"{needle} ({shell})")

    each_shell(check)


# --- manifest mode -------------------------------------------------------


def test_manifest_pass() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, "manifest")
        for name in HARNESSES:
            h.expect(result, 0, f"kani-check: ok {name} (declared in source)", shell)
        if fixture.kani_runs():
            h.fail(f"manifest ({shell}): ran Kani {fixture.kani_runs()}")

    each_shell(check)


def test_manifest_harness_not_in_source() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        manifest = fixture.root / "verification/kani-harnesses.txt"
        original = manifest.read_text()
        for name in ("proofs::check_missing", "proofs::commented_out"):
            manifest.write_text(original + name + "\n")
            result = fixture.run(shell, "manifest")
            short = name.split("::")[-1]
            h.expect(
                result,
                1,
                f"FAIL {name}: no kani::proof function named {short} in source",
                f"{name} ({shell})",
            )
            h.expect(result, 1, "lists harnesses that are not in the source", shell)
        manifest.write_text(original)

    each_shell(check)


def test_manifest_template_lists_nothing() -> None:
    # Nothing was checked: the unedited manifest template lists no harness.
    def check(fixture: Fixture, shell: str) -> None:
        h.materialise(
            f"{SKILL}/kani-harnesses.txt.template",
            fixture.root / "verification/kani-harnesses.txt",
        )
        result = fixture.run(shell, "manifest")
        h.expect(result, 1, "lists no harnesses; nothing would be checked", shell)

    each_shell(check)


def test_manifest_malformed() -> None:
    cases = (
        ("proofs::a proofs::b\n", "expected one harness per line"),
        ("proofs::check-parse\n", "not a harness path: proofs::check-parse"),
        ("proofs::check_parse\nproofs::check_parse\n", "harness listed twice"),
    )

    def check(fixture: Fixture, shell: str) -> None:
        manifest = fixture.root / "verification/kani-harnesses.txt"
        for text, needle in cases:
            manifest.write_text(text)
            h.expect(fixture.run(shell, "manifest"), 1, needle, f"{needle} ({shell})")
        manifest.unlink()
        h.expect(
            fixture.run(shell, "manifest"),
            1,
            "verification/kani-harnesses.txt not found; no required harnesses",
            f"missing manifest ({shell})",
        )

    each_shell(check)


def test_manifest_no_rust_files() -> None:
    # Nothing was checked: no .rs file is tracked or untracked.
    def check(fixture: Fixture, shell: str) -> None:
        source = fixture.root / "src/lib.rs"
        h.git(fixture.root, "rm", "-q", "--cached", "src/lib.rs")
        source.rename(fixture.root / "lib.rs.txt")
        result = fixture.run(shell, "manifest")
        h.expect(result, 1, "no .rs files found; nothing was checked", shell)
        (fixture.root / "lib.rs.txt").rename(source)
        h.git(fixture.root, "add", "src/lib.rs")

    each_shell(check)


def test_manifest_records() -> None:
    # A missing record, or one that git ignores, fails before CI.
    def check(fixture: Fixture, shell: str) -> None:
        name = "verification/kani-assumptions/proofs__check_len.md"
        record = fixture.root / name
        filled = record.read_text()
        record.unlink()
        result = fixture.run(shell, "manifest")
        h.expect(
            result,
            1,
            f"FAIL proofs::check_len: missing assumptions record {name}",
            shell,
        )
        h.expect(
            result,
            1,
            "assumptions records are missing; nothing was verified",
            shell,
        )
        record.write_text(filled)
        h.git(fixture.root, "rm", "-q", "--cached", name)
        exclude = fixture.root / ".git/info/exclude"
        exclude.write_text("*.md\n")
        result = fixture.run(shell, "manifest")
        h.expect(
            result,
            1,
            f"{name} is ignored by git and would not be committed",
            shell,
        )
        exclude.write_text("")
        h.git(fixture.root, "add", name)
        h.expect(fixture.run(shell, "manifest"), 0, "ok proofs::check_len", shell)
        if fixture.kani_runs():
            h.fail(f"manifest records ({shell}): ran Kani {fixture.kani_runs()}")

    each_shell(check)


def test_unknown_mode() -> None:
    each_shell(
        lambda fixture, shell: h.expect(
            fixture.run(shell, "prove"),
            1,
            "unknown mode 'prove'; use 'manifest' or 'verify'",
            shell,
        ),
    )


# --- verify mode ---------------------------------------------------------


def test_verify_pass() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, env={"KANI_CARGO_ARGS": "--workspace -p core"})
        h.expect(
            result,
            0,
            "kani-check: 2 required harness(es) passed within the recorded bounds",
            shell,
        )
        h.expect(result, 0, f"kani-check: Kani {VERSION} matches", shell)
        h.expect(
            result,
            0,
            "kani-check: ok proofs::check_len: 0 of 3 checks failed; SUCCESSFUL",
            shell,
        )
        want = [["kani", "--workspace", "-p", "core"]]
        if fixture.kani_runs() != want:
            h.fail(f"pass ({shell}): cargo calls {fixture.kani_runs()}, want {want}")

    each_shell(check)


def test_verify_bundle_digest() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell)
        digest = bundle_digest(fixture.bundle)
        h.expect(
            result,
            0,
            f"kani-check: Kani bundle {fixture.bundle} sha256 {digest}",
            shell,
        )
        empty = fixture.kani_home.parent / "empty-kani-home"
        empty.mkdir(exist_ok=True)
        result = fixture.run(shell, env={"KANI_HOME": str(empty)})
        h.expect(
            result,
            0,
            f"note no Kani bundle at {empty}/kani-{VERSION}; no Kani bundle digest",
            shell,
        )

    each_shell(check)


def test_verify_harness_failed() -> None:
    output = (
        harness_output(HARNESSES[0])
        + harness_output(HARNESSES[1], failed=1, verdict="FAILED")
        + summary(1, 1, 2)
    )
    expect_verify(
        output,
        1,
        "FAIL proofs::check_len: VERIFICATION:- FAILED",
        exit_code=1,
    )
    expect_verify(output, 1, "FAIL cargo kani exited with status 1", exit_code=1)


def test_verify_failed_checks_despite_success() -> None:
    output = (
        harness_output(HARNESSES[0], failed=2)
        + harness_output(HARNESSES[1])
        + summary(2, 0, 2)
    )
    expect_verify(output, 1, "FAIL proofs::check_parse: 2 of 3 checks failed")


def test_verify_required_harness_did_not_run() -> None:
    output = harness_output(HARNESSES[0]) + summary(1, 0, 1)
    expect_verify(output, 1, "FAIL proofs::check_len: required harness did not run")


def test_verify_harness_ran_twice() -> None:
    output = (
        harness_output(HARNESSES[0])
        + harness_output(HARNESSES[0])
        + harness_output(HARNESSES[1])
        + summary(3, 0, 3)
    )
    expect_verify(output, 1, "2 harnesses ran under this name; ambiguous")


def test_verify_incomplete_output() -> None:
    body = "".join(harness_output(name) for name in HARNESSES)
    expect_verify(body, 1, "the output has no harness summary; the run is incomplete")
    expect_verify(
        body + summary(3, 0, 3),
        1,
        "the summary total differs from the 2 harness result(s) parsed",
    )


def test_verify_no_checks_and_notes() -> None:
    zero = harness_output(HARNESSES[0], total=0) + harness_output(HARNESSES[1])
    expect_verify(
        zero + summary(2, 0, 2),
        1,
        "check_parse: the harness contains no checks",
    )
    unwinding = harness_output(
        HARNESSES[0],
        extra="Verification output shows one or more unwinding failures.",
    ) + harness_output(HARNESSES[1])
    expect_verify(unwinding + summary(2, 0, 2), 1, "unwinding assertion failed")
    undetermined = harness_output(
        HARNESSES[1],
        extra="Check 2: x\n\t - Status: UNDETERMINED",
    )
    expect_verify(
        harness_output(HARNESSES[0]) + undetermined + summary(2, 0, 2),
        1,
        "check_len: undetermined check",
    )


def test_verify_timeout() -> None:
    expect_verify(
        GOOD_RUN,
        1,
        "FAIL Kani timed out after 600s; result unknown",
        env={"TIMEOUT_EXPIRES": "1"},
    )


def test_verify_version() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, env={"KANI_REPORTED_VERSION": "0.67.0"})
        h.expect(result, 1, "Kani 0.67.0 is installed but", shell)
        h.expect(result, 1, "nothing was verified", shell)
        result = fixture.run(shell, env={"KANI_VERSION_FAILS": "1"})
        h.expect(result, 1, "'cargo kani --version' failed", shell)
        if fixture.kani_runs():
            h.fail(f"version ({shell}): ran Kani {fixture.kani_runs()}")
        version = fixture.root / "verification/kani-version.txt"
        h.materialise(f"{SKILL}/kani-version.txt.template", version)
        result = fixture.run(shell)
        h.expect(result, 1, "still contains TODO(user)", shell)
        version.write_text(f"{VERSION}\n")

    each_shell(check)


def test_verify_records() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        record = fixture.root / "verification/kani-assumptions/proofs__check_len.md"
        filled = record.read_text()
        record.write_text(filled + "- Bounds: TODO(user)\n")
        result = fixture.run(shell)
        h.expect(result, 1, "still contains TODO(user)", shell)
        h.expect(result, 1, "assumptions records are incomplete", shell)
        record.unlink()
        result = fixture.run(shell)
        h.expect(result, 1, "FAIL proofs::check_len: missing assumptions record", shell)
        if fixture.kani_runs():
            h.fail(f"records ({shell}): ran Kani {fixture.kani_runs()}")
        record.write_text(filled)

    each_shell(check)


def test_verify_refuses_filtering_args() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        for args, needle in (
            ("--harness check_parse", "--harness is not allowed"),
            ("--workspace --features", "ends with a flag that needs a value"),
        ):
            result = fixture.run(shell, env={"KANI_CARGO_ARGS": args})
            h.expect(result, 1, needle, f"{args} ({shell})")

    each_shell(check)


def test_verify_tools_missing() -> None:
    # Nothing was verified: without cargo or timeout the gate fails.
    def check(fixture: Fixture, shell: str) -> None:
        farm = fixture.stubs.parent / "farm"
        farm.mkdir(exist_ok=True)
        for tool in ("mktemp", "rm", "cat"):
            if not (farm / tool).exists():
                (farm / tool).symlink_to(h.require_tool(tool))
        only_cargo = fixture.stubs.parent / "only-cargo"
        only_cargo.mkdir(exist_ok=True)
        if not (only_cargo / "cargo").exists():
            (only_cargo / "cargo").symlink_to(fixture.stubs / "cargo")
        result = fixture.run(shell, env={"PATH": str(farm)})
        h.expect(result, 1, "cargo not found; nothing was verified", shell)
        result = fixture.run(shell, env={"PATH": f"{only_cargo}:{farm}"})
        h.expect(result, 1, "refusing to run Kani without a time limit", shell)

    each_shell(check)


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("manifest: pass", test_manifest_pass),
                (
                    "manifest: harness not in source",
                    test_manifest_harness_not_in_source,
                ),
                (
                    "manifest: template lists nothing",
                    test_manifest_template_lists_nothing,
                ),
                ("manifest: malformed", test_manifest_malformed),
                ("manifest: no .rs files", test_manifest_no_rust_files),
                ("manifest: records", test_manifest_records),
                ("unknown mode", test_unknown_mode),
                ("verify: pass", test_verify_pass),
                ("verify: bundle digest", test_verify_bundle_digest),
                ("verify: harness failed", test_verify_harness_failed),
                (
                    "verify: failed checks despite success",
                    test_verify_failed_checks_despite_success,
                ),
                (
                    "verify: harness did not run",
                    test_verify_required_harness_did_not_run,
                ),
                ("verify: harness ran twice", test_verify_harness_ran_twice),
                ("verify: incomplete output", test_verify_incomplete_output),
                ("verify: no checks and notes", test_verify_no_checks_and_notes),
                ("verify: timeout", test_verify_timeout),
                ("verify: version", test_verify_version),
                ("verify: records", test_verify_records),
                ("verify: refuses filtering args", test_verify_refuses_filtering_args),
                ("verify: tools missing", test_verify_tools_missing),
            ],
        ),
    )

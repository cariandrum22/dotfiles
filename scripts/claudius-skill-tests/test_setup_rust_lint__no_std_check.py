#!/usr/bin/env python3
"""Behavior test for setup-rust-lint's no-std-check.sh template.

Stub ``rustc`` reports a fixture sysroot for ``--print target-libdir``; stub
``cargo`` records each build and fails for the crates named in
``FAIL_CRATES``. Each case runs under every available bash (PATH bash and
/bin/bash, which is 3.2 on macOS).
"""

from __future__ import annotations

import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-rust-lint/assets/no-std/no-std-check.sh.template"
CRATES_TEMPLATE = "setup-rust-lint/assets/no-std/no-std-crates.txt.template"
TARGET = "thumbv7em-none-eabi"
TOOLS = ["cat", "grep"]
RUSTC = """\
if [ "$1 $2 $3" = "--print target-libdir --target" ]; then
  case "$4" in
  thumbv7em-none-eabi) printf '%s\\n' "$SYSROOT/no-std"; exit 0 ;;
  x86_64-unknown-linux-gnu) printf '%s\\n' "$SYSROOT/with-std"; exit 0 ;;
  missing-target) printf '%s\\n' "$SYSROOT/missing"; exit 0 ;;
  esac
  printf 'error: Error loading target specification: %s "%s"\\n' \\
    "Could not find specification for target" "$4" >&2
  exit 1
fi
exit 2
"""
CARGO = """\
case " $* " in
*" --package $FAIL_CRATES "*)
  echo "error[E0463]: can't find crate for \\`std\\`" >&2
  exit 101
  ;;
esac
echo "    Finished \\`dev\\` profile [unoptimized + debuginfo] target(s) in 0.10s"
"""


def shells() -> list[str]:
    found = [h.require_tool("bash")]
    if Path("/bin/bash").is_file() and "/bin/bash" not in found:
        found.append("/bin/bash")
    return found


class Fixture:
    def __init__(self, tmp: Path) -> None:
        self.tmp = tmp
        self.script = h.materialise(TEMPLATE, tmp / "scripts/no-std-check.sh")
        self.calls = tmp / "cargo-calls.txt"
        self.stubs = tmp / "stubs"
        h.stub_tool(self.stubs, "rustc", script=RUSTC)
        h.stub_tool(self.stubs, "cargo", record=self.calls, script=CARGO)
        sysroot = tmp / "sysroot"
        for name, libs in (
            ("no-std", ["core", "alloc"]),
            ("with-std", ["core", "alloc", "std"]),
            ("missing", []),
        ):
            (sysroot / name).mkdir(parents=True)
            for lib in libs:
                (sysroot / name / f"lib{lib}-0123abcd.rlib").write_text("")
        self.farm = tmp / "farm"
        self.farm.mkdir()
        for tool in TOOLS:
            (self.farm / tool).symlink_to(h.require_tool(tool))
        self.env = {
            "PATH": f"{self.stubs}:{self.farm}",
            "SYSROOT": str(sysroot),
            "FAIL_CRATES": "none",
        }

    def run(self, shell: str, env: dict[str, str] | None = None) -> object:
        self.calls.unlink(missing_ok=True)
        return h.run([shell, self.script], cwd=self.tmp, env=self.env | (env or {}))

    def builds(self) -> list[list[str]]:
        if not self.calls.exists():
            return []
        text = self.calls.read_text(encoding="utf-8")
        calls = text.removesuffix("--\n").split("\n--\n")
        return [call.splitlines() for call in calls if call]


def with_fixture(crates: str | None, check: object) -> None:
    with tempfile.TemporaryDirectory(prefix="no-std-check-") as temp_dir:
        fixture = Fixture(Path(temp_dir))
        if crates is not None:
            (fixture.tmp / "no-std-crates.txt").write_text(crates, encoding="utf-8")
        for shell in shells():
            check(fixture, shell)  # type: ignore[operator]


def test_pass() -> None:
    crates = "# core crates\nmy-core\n\nmy-codec --no-default-features  # alloc\n"

    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell)
        h.expect(result, 0, f"no-std-check: 2 crate(s) build for {TARGET}.", shell)
        h.expect(result, 0, f"no-std-check: my-codec builds for {TARGET}", shell)
        want = [
            ["build", "--locked", "--package", "my-core", "--target", TARGET],
            [
                "build",
                "--locked",
                "--package",
                "my-codec",
                "--target",
                TARGET,
                "--no-default-features",
            ],
        ]
        if fixture.builds() != want:
            h.fail(f"pass ({shell}): cargo calls {fixture.builds()}, want {want}")

    with_fixture(crates, check)


def test_crate_needs_std() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, {"FAIL_CRATES": "my-app"})
        h.expect(result, 1, f"FAIL: my-app does not build for {TARGET}", shell)
        h.expect(result, 1, "no-std-check: 1 of 2 crate(s) failed.", shell)

    with_fixture("my-core\nmy-app\n", check)


def test_template_lists_no_crates() -> None:
    # Nothing was checked: the unedited template has only comments.
    with tempfile.TemporaryDirectory(prefix="no-std-check-") as temp_dir:
        fixture = Fixture(Path(temp_dir))
        h.materialise(CRATES_TEMPLATE, fixture.tmp / "no-std-crates.txt")
        for shell in shells():
            result = fixture.run(shell)
            h.expect(result, 1, "no-std-crates.txt lists no crates.", shell)
            if fixture.builds():
                h.fail(f"template ({shell}): cargo ran {fixture.builds()}")


def test_crates_file_missing() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell)
        h.expect(result, 1, "FAIL: no-std-crates.txt not found.", shell)

    with_fixture(None, check)


def test_custom_crates_file() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        (fixture.tmp / "other.txt").write_text("my-core\n", encoding="utf-8")
        result = fixture.run(shell, {"NO_STD_CRATES_FILE": "other.txt"})
        h.expect(result, 0, "1 crate(s) build", shell)

    with_fixture(None, check)


def test_target_ships_std() -> None:
    # Building for a std target cannot detect a std dependency: refuse.
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, {"NO_STD_TARGET": "x86_64-unknown-linux-gnu"})
        h.expect(result, 1, "ships std, so building for it cannot detect", shell)
        if fixture.builds():
            h.fail(f"std target ({shell}): cargo ran {fixture.builds()}")

    with_fixture("my-core\n", check)


def test_target_not_installed() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, {"NO_STD_TARGET": "missing-target"})
        h.expect(result, 1, "target missing-target is not installed", shell)

    with_fixture("my-core\n", check)


def test_target_unknown() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        result = fixture.run(shell, {"NO_STD_TARGET": "bogus-target"})
        h.expect(result, 1, "rustc does not know target bogus-target.", shell)

    with_fixture("my-core\n", check)


def test_tools_missing() -> None:
    def check(fixture: Fixture, shell: str) -> None:
        (fixture.stubs / "cargo").unlink()
        result = fixture.run(shell)
        h.expect(result, 1, "FAIL: cargo not found on PATH.", shell)
        h.stub_tool(fixture.stubs, "cargo", record=fixture.calls, script=CARGO)
        (fixture.stubs / "rustc").unlink()
        result = fixture.run(shell)
        h.expect(result, 1, "FAIL: rustc not found on PATH.", shell)
        h.stub_tool(fixture.stubs, "rustc", script=RUSTC)

    with_fixture("my-core\n", check)


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("crate needs std", test_crate_needs_std),
                ("template lists no crates", test_template_lists_no_crates),
                ("crates file missing", test_crates_file_missing),
                ("custom crates file", test_custom_crates_file),
                ("target ships std", test_target_ships_std),
                ("target not installed", test_target_not_installed),
                ("target unknown", test_target_unknown),
                ("cargo or rustc missing", test_tools_missing),
            ],
        ),
    )

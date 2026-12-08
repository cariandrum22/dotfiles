#!/usr/bin/env python3
"""Behavior test for setup-rust-lint's cargo-fmt-check.sh template.

A stub ``cargo`` replays recorded ``cargo fmt --all -- --check`` output. Each
case runs under every available bash (PATH bash and /bin/bash, which is 3.2
on macOS).
"""

from __future__ import annotations

import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-rust-lint/assets/base/cargo-fmt-check.sh.template"
DIFF = """\
Diff in /work/src/lib.rs:1:
-fn main(){}
+fn main() {}
"""
UNKNOWN_OPTION = "Warning: Unknown configuration option `fn_args_density`\n"
UNSTABLE_OPTION = (
    "Warning: can't set `imports_granularity = Crate`, unstable features are "
    "only available in nightly channel.\n"
)
NO_MANIFEST = "error: could not find `Cargo.toml` in `/work` or any parent directory\n"


def shells() -> list[str]:
    found = [h.require_tool("bash")]
    if Path("/bin/bash").is_file() and "/bin/bash" not in found:
        found.append("/bin/bash")
    return found


def tool_farm(directory: Path, names: list[str]) -> Path:
    """A PATH directory that holds only the named tools."""
    directory.mkdir(parents=True, exist_ok=True)
    for name in names:
        (directory / name).symlink_to(h.require_tool(name))
    return directory


def run_case(
    stdout: str,
    exit_code: int,
    want: int,
    needle: str,
    label: str,
) -> None:
    with tempfile.TemporaryDirectory(prefix="cargo-fmt-check-") as temp_dir:
        tmp = Path(temp_dir)
        script = h.materialise(TEMPLATE, tmp / "scripts/cargo-fmt-check.sh")
        calls = tmp / "calls.txt"
        stubs = tmp / "stubs"
        # cargo fmt writes its diff to stdout and warnings to stderr; the
        # script merges both, so the stream does not matter here.
        h.stub_tool(stubs, "cargo", stdout, exit_code, record=calls)
        farm = tool_farm(tmp / "farm", ["grep", "cat"])
        for shell in shells():
            calls.unlink(missing_ok=True)
            result = h.run(
                [shell, script],
                cwd=tmp,
                env={"PATH": f"{stubs}:{farm}"},
            )
            h.expect(result, want, needle, f"{label} ({shell})")
            # One call: its arguments, then the stub's "--" terminator line.
            recorded = calls.read_text(encoding="utf-8").splitlines()
            if recorded != ["fmt", "--all", "--", "--check", "--"]:
                h.fail(f"{label} ({shell}): cargo called with {recorded}")


def test_formatted() -> None:
    run_case("", 0, 0, "cargo-fmt-check: formatting matches.", "formatted")


def test_diff() -> None:
    run_case(
        DIFF,
        1,
        1,
        "cargo fmt --all -- --check exited with status 1",
        "unformatted code",
    )


def test_unknown_option_warning() -> None:
    # rustfmt exits 0 when it ignores an option; the gate must not.
    run_case(
        UNKNOWN_OPTION,
        0,
        1,
        "rustfmt printed a configuration warning",
        "unknown rustfmt option",
    )


def test_unstable_option_warning() -> None:
    run_case(
        UNSTABLE_OPTION,
        0,
        1,
        "rustfmt printed a configuration warning",
        "unstable rustfmt option on stable",
    )


def test_no_manifest_is_failure() -> None:
    # Nothing was checked: cargo found no package.
    run_case(NO_MANIFEST, 1, 1, "exited with status 1", "no Cargo.toml")


def test_cargo_missing() -> None:
    # Nothing was checked: without cargo the gate fails instead of passing.
    with tempfile.TemporaryDirectory(prefix="cargo-fmt-check-") as temp_dir:
        tmp = Path(temp_dir)
        script = h.materialise(TEMPLATE, tmp / "scripts/cargo-fmt-check.sh")
        farm = tool_farm(tmp / "farm", ["grep", "cat"])
        for shell in shells():
            result = h.run([shell, script], cwd=tmp, env={"PATH": str(farm)})
            h.expect(result, 1, "cargo not found on PATH.", f"no cargo ({shell})")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("formatted", test_formatted),
                ("diff", test_diff),
                ("unknown option warning", test_unknown_option_warning),
                ("unstable option warning", test_unstable_option_warning),
                ("no Cargo.toml", test_no_manifest_is_failure),
                ("cargo missing", test_cargo_missing),
            ],
        ),
    )

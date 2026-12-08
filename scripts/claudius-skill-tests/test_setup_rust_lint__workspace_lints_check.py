#!/usr/bin/env python3
"""Behavior test for setup-rust-lint's workspace-lints-check.py template.

A stub ``cargo`` (selected through ``CARGO``) prints recorded-shape
``cargo metadata --format-version 1 --no-deps`` JSON for a fixture
workspace whose manifests are real files.
"""

from __future__ import annotations

import json
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-rust-lint/assets/base/workspace-lints-check.py.template"
LINTS_TEMPLATE = "setup-rust-lint/assets/base/workspace-lints.toml.template"
PREFIX = "workspace-lints-check"
ROOT_MARKER = "@ROOT@"
INHERIT = "\n[lints]\nworkspace = true\n"


def package(root: Path, name: str) -> dict[str, object]:
    return {
        "name": name,
        "version": "0.1.0",
        "id": f"path+file://{root}/crates/{name}#0.1.0",
        "source": None,
        "dependencies": [],
        "manifest_path": str(root / "crates" / name / "Cargo.toml"),
    }


def metadata(root: Path, members: list[str], others: tuple[str, ...] = ()) -> str:
    packages = [package(root, name) for name in [*members, *others]]
    return json.dumps(
        {
            "packages": packages,
            "workspace_members": [p["id"] for p in packages[: len(members)]],
            "workspace_default_members": [],
            "resolve": None,
            "target_directory": str(root / "target"),
            "version": 1,
            "workspace_root": str(root),
            "metadata": None,
        },
    )


def workspace(root: Path, crates: dict[str, str], *, lints: bool = True) -> None:
    root_manifest = '[workspace]\nmembers = ["crates/*"]\nresolver = "2"\n'
    if lints:
        root_manifest += "\n" + h.template_path(LINTS_TEMPLATE).read_text()
    files = {"Cargo.toml": root_manifest}
    for name, extra in crates.items():
        files[f"crates/{name}/Cargo.toml"] = (
            f'[package]\nname = "{name}"\nversion = "0.1.0"\nedition = "2024"\n' + extra
        )
    h.write(root, files)


def check(  # noqa: PLR0913 - one case is described by its arguments
    meta: str | None,
    want: int,
    needle: str,
    label: str,
    *,
    crates: dict[str, str] | None = None,
    lints: bool = True,
    cargo_exit: int = 0,
    cargo_stderr: str = "",
    args: tuple[str, ...] = (),
    cargo: str | None = None,
) -> None:
    with tempfile.TemporaryDirectory(prefix="workspace-lints-") as temp_dir:
        root = Path(temp_dir)
        script = h.materialise(TEMPLATE, root / "scripts/workspace-lints-check.py")
        if crates is not None:
            workspace(root, crates, lints=lints)
        stub = h.stub_tool(
            root / "stubs",
            "cargo",
            (meta or "").replace(ROOT_MARKER, str(root)),
            cargo_stderr,
            cargo_exit,
            record=root / "cargo-calls.txt",
        )
        result = h.run(
            [h.python315(), script, *args],
            cwd=root,
            env={"CARGO": cargo or str(stub)},
        )
        h.expect(result, want, needle, label)
        calls = root / "cargo-calls.txt"
        if cargo is None and calls.exists():
            recorded = calls.read_text().splitlines()
            want_args = ["metadata", "--format-version", "1", "--no-deps", "--"]
            if recorded != want_args:
                h.fail(f"{label}: cargo called with {recorded}")


def meta_for(members: list[str], others: tuple[str, ...] = ()) -> str:
    # Rendered with the real root inside check(); ROOT_MARKER is a marker.
    return metadata(Path(ROOT_MARKER), members, others)


def test_pass() -> None:
    check(
        meta_for(["core", "app"], others=("serde",)),
        0,
        f"{PREFIX}: 2 workspace crate(s) inherit `[workspace.lints]`.",
        "every member inherits",
        crates={"core": INHERIT, "app": INHERIT},
    )


def test_member_without_lints_table() -> None:
    check(
        meta_for(["core", "app"]),
        1,
        "app: ",
        "member without [lints]",
        crates={"core": INHERIT, "app": ""},
    )
    check(
        meta_for(["core", "app"]),
        1,
        "has no `[lints]` table",
        "member without [lints] (reason)",
        crates={"core": INHERIT, "app": ""},
    )


def test_member_lints_not_inherited() -> None:
    check(
        meta_for(["core"]),
        1,
        "has a `[lints]` table without `workspace = true`",
        "member with workspace = false",
        crates={"core": "\n[lints]\nworkspace = false\n"},
    )
    check(
        meta_for(["core"]),
        1,
        "has a `[lints]` table without `workspace = true`",
        "member with its own lint levels",
        crates={"core": '\n[lints.clippy]\nunwrap_used = "deny"\n'},
    )


def test_root_without_clippy_table() -> None:
    check(
        meta_for(["core"]),
        1,
        "`[workspace.lints.clippy]` is missing or empty",
        "root without [workspace.lints.clippy]",
        crates={"core": INHERIT},
        lints=False,
    )


def test_no_members() -> None:
    # Nothing was checked: metadata lists no workspace members.
    check(
        meta_for([], others=("serde",)),
        1,
        f"{PREFIX}: FAIL: cargo metadata lists no workspace members",
        "no workspace members",
        crates={},
    )


def test_cargo_metadata_fails() -> None:
    check(
        None,
        1,
        "cargo metadata failed:\nerror: could not find `Cargo.toml`",
        "cargo metadata fails",
        cargo_exit=101,
        cargo_stderr="error: could not find `Cargo.toml` in `/w` or any parent\n",
    )


def test_cargo_metadata_not_json() -> None:
    check(
        "warning: something\n",
        1,
        "cargo metadata output is not JSON",
        "metadata not JSON",
    )


def test_cargo_metadata_wrong_shape() -> None:
    check('{"packages": []}', 1, "unexpected cargo metadata shape", "shape")


def test_manifest_unreadable() -> None:
    check(
        meta_for(["core", "ghost"]),
        1,
        "is not readable TOML",
        "member manifest missing",
        crates={"core": INHERIT},
    )


def test_cargo_missing() -> None:
    check(
        None,
        1,
        f"{PREFIX}: FAIL: cannot run /nonexistent/cargo",
        "cargo missing",
        cargo="/nonexistent/cargo",
    )


def test_usage() -> None:
    check(None, 2, "Usage: ", "extra argument", args=("extra",))


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("member without [lints]", test_member_without_lints_table),
                ("member lints not inherited", test_member_lints_not_inherited),
                ("root without clippy table", test_root_without_clippy_table),
                ("no members", test_no_members),
                ("cargo metadata fails", test_cargo_metadata_fails),
                ("cargo metadata not JSON", test_cargo_metadata_not_json),
                ("cargo metadata wrong shape", test_cargo_metadata_wrong_shape),
                ("manifest unreadable", test_manifest_unreadable),
                ("cargo missing", test_cargo_missing),
                ("usage", test_usage),
            ],
        ),
    )

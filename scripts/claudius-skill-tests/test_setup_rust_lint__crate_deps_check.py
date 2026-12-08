#!/usr/bin/env python3
"""Behavior test for setup-rust-lint's crate-deps-check.py template.

A stub ``cargo`` (selected through ``CARGO``) prints recorded-shape
``cargo metadata --format-version 1 --no-deps`` JSON for a three-crate
workspace: core <- ports <- app, plus external and dev dependencies.
"""

from __future__ import annotations

import itertools
import json
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-rust-lint/assets/crate-deps/crate-deps-check.py.template"
MANIFEST_TEMPLATE = "setup-rust-lint/assets/crate-deps/crate-deps.toml.template"
PREFIX = "crate-deps-check"
REGISTRY = "registry+https://github.com/rust-lang/crates.io-index"
GOOD = """\
version = 1
unlisted_crates = "deny"

[crates.my-core]
workspace = []
external = []
dev_workspace = []
dev_external = ["proptest"]

[crates.my-ports]
workspace = ["my-core"]
external = []

[crates.my-app]
workspace = ["my-core", "my-ports"]
external = ["*"]
"""


def dep(name: str, kind: str | None = None, *, local: bool = False) -> dict:
    return {
        "name": name,
        "source": None if local else REGISTRY,
        "req": "^1",
        "kind": kind,
        "optional": False,
        "path": "/w/crates/" + name if local else None,
    }


def package(name: str, dependencies: list[dict]) -> dict:
    return {
        "name": name,
        "version": "0.1.0",
        "id": f"path+file:///w/crates/{name}#0.1.0",
        "source": None,
        "dependencies": dependencies,
        "manifest_path": f"/w/crates/{name}/Cargo.toml",
    }


def metadata(packages: list[dict], members: int | None = None) -> str:
    count = len(packages) if members is None else members
    return json.dumps(
        {
            "packages": packages,
            "workspace_members": [p["id"] for p in packages[:count]],
            "resolve": None,
            "version": 1,
            "workspace_root": "/w",
        },
    )


def workspace(**overrides: list[dict]) -> list[dict]:
    deps = {
        "my-core": [dep("proptest", "dev")],
        "my-ports": [dep("my-core", local=True)],
        "my-app": [
            dep("my-core", local=True),
            dep("my-ports", local=True),
            dep("serde"),
            dep("cc", "build"),
        ],
    }
    deps.update({name.replace("_", "-"): value for name, value in overrides.items()})
    return list(itertools.starmap(package, deps.items()))


def check(  # noqa: PLR0913 - one case is described by its arguments
    manifest: str | None,
    meta: str,
    want: int,
    needle: str,
    label: str,
    *,
    args: tuple[str, ...] = (),
    cargo_exit: int = 0,
    cargo_stderr: str = "",
    forbid: str | None = None,
) -> None:
    with tempfile.TemporaryDirectory(prefix="crate-deps-") as temp_dir:
        root = Path(temp_dir)
        script = h.materialise(TEMPLATE, root / "scripts/crate-deps-check.py")
        if manifest is not None:
            (root / "crate-deps.toml").write_text(manifest, encoding="utf-8")
        stub = h.stub_tool(root / "stubs", "cargo", meta, cargo_stderr, cargo_exit)
        result = h.run(
            [h.python315(), script, *args],
            cwd=root,
            env={"CARGO": str(stub)},
        )
        h.expect(result, want, needle, label)
        if forbid is not None and forbid in result.stdout + result.stderr:
            h.fail(f"{label}: output must not contain {forbid!r}")


def test_pass() -> None:
    check(GOOD, metadata(workspace()), 0, "dependency direction check passed", "ok")


def test_forbidden_workspace_dependency() -> None:
    # The core must not depend on an outer layer.
    check(
        GOOD,
        metadata(workspace(my_core=[dep("my-ports", local=True)])),
        1,
        "my-core: normal dependency on workspace crate `my-ports` is not in",
        "core depends on ports",
    )


def test_forbidden_external_and_build_dependency() -> None:
    check(
        GOOD,
        metadata(workspace(my_ports=[dep("my-core", local=True), dep("tokio")])),
        1,
        "my-ports: normal dependency on external crate `tokio`",
        "ports depends on tokio",
    )
    check(
        GOOD,
        metadata(workspace(my_ports=[dep("my-core", local=True), dep("cc", "build")])),
        1,
        "my-ports: build dependency on external crate `cc`",
        "ports build-depends on cc",
    )


def test_registry_crate_sharing_a_member_name_is_external() -> None:
    check(
        GOOD,
        metadata(workspace(my_ports=[dep("my-core")])),
        1,
        "my-ports: normal dependency on external crate `my-core`",
        "registry crate named like a member",
    )


def test_dev_dependencies() -> None:
    # Checked when the entry has dev keys: proptest is allowed, quickcheck not.
    check(
        GOOD,
        metadata(workspace(my_core=[dep("quickcheck", "dev")])),
        1,
        "my-core: dev dependency on external crate `quickcheck`",
        "core dev-depends on quickcheck",
    )
    # Not checked without dev keys.
    check(
        GOOD,
        metadata(
            workspace(my_ports=[dep("my-core", local=True), dep("quickcheck", "dev")]),
        ),
        0,
        "dependency direction check passed",
        "ports dev-dependency unchecked",
    )


def test_listed_crate_not_a_member() -> None:
    check(
        GOOD + "\n[crates.my-ghost]\nworkspace = []\nexternal = []\n",
        metadata(workspace()),
        1,
        "my-ghost: listed in crate-deps.toml but not a workspace crate",
        "listed crate not a member",
    )
    check(
        GOOD.replace('workspace = ["my-core"]', 'workspace = ["my-kore"]'),
        metadata(workspace()),
        1,
        "my-ports: `workspace` names 'my-kore', which is not a workspace crate",
        "allow-list names a non-member",
    )


def test_unlisted_crate() -> None:
    extra = [*workspace(), package("my-cli", [dep("clap")])]
    check(
        GOOD,
        metadata(extra),
        1,
        "my-cli: workspace crate has no entry in crate-deps.toml",
        "unlisted crate denied",
    )
    check(
        GOOD.replace('unlisted_crates = "deny"', 'unlisted_crates = "allow"'),
        metadata(extra),
        0,
        "dependency direction check passed",
        "unlisted crate allowed",
    )


def test_template_manifest_checks_nothing() -> None:
    # Nothing was checked: the unedited template has no [crates.<name>] table.
    with tempfile.TemporaryDirectory(prefix="crate-deps-") as temp_dir:
        text = h.materialise(MANIFEST_TEMPLATE, Path(temp_dir)).read_text()
    check(
        text,
        metadata(workspace()),
        1,
        "`[crates.<name>]` tables are missing; the manifest is empty",
        "template manifest",
        forbid="check passed",
    )


def test_manifest_problems() -> None:
    meta = metadata(workspace())
    check(None, meta, 1, f"{PREFIX}: FAIL: manifest crate-deps.toml not found", "x")
    check("version = [", meta, 1, "is not readable TOML", "malformed TOML")
    check(GOOD.replace("version = 1", "version = 2"), meta, 1, "`version = 1`", "v2")
    check("extra = 1\n" + GOOD, meta, 1, "unknown top-level keys: ['extra']", "key")
    check(
        GOOD.replace('unlisted_crates = "deny"', 'unlisted_crates = "warn"'),
        meta,
        1,
        "`unlisted_crates` must be one of",
        "unlisted mode",
    )
    check(
        GOOD.replace('workspace = ["my-core"]\nexternal = []\n', "external = []\n"),
        meta,
        1,
        "crates.my-ports: `workspace` is required (use [] to allow nothing)",
        "missing workspace key",
    )
    check(
        GOOD.replace('external = ["*"]', 'external = "*"'),
        meta,
        1,
        "crates.my-app: `external` must be a list of non-empty strings",
        "external not a list",
    )
    check(
        GOOD.replace("dev_workspace = []", "dev_wrkspace = []"),
        meta,
        1,
        "crates.my-core: unknown keys: ['dev_wrkspace']",
        "misspelt dev key",
    )


def test_cargo_problems() -> None:
    check(
        GOOD,
        "",
        1,
        "cargo metadata failed:\nerror: failed to parse manifest",
        "cargo metadata fails",
        cargo_exit=101,
        cargo_stderr="error: failed to parse manifest at `/w/Cargo.toml`\n",
    )
    check(GOOD, "not json", 1, "cargo metadata output is not JSON", "not JSON")
    check(
        GOOD,
        metadata(workspace(), members=0),
        1,
        "cargo metadata lists no workspace members",
        "no members",
    )


def test_custom_manifest_path_and_usage() -> None:
    check(
        None,
        metadata(workspace()),
        1,
        "manifest other.toml not found",
        "x",
        args=("other.toml",),
    )
    check(GOOD, metadata(workspace()), 2, "Usage: ", "usage", args=("a", "b"))


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("forbidden workspace dep", test_forbidden_workspace_dependency),
                (
                    "forbidden external and build dep",
                    test_forbidden_external_and_build_dependency,
                ),
                (
                    "registry crate sharing a member name",
                    test_registry_crate_sharing_a_member_name_is_external,
                ),
                ("dev dependencies", test_dev_dependencies),
                ("listed crate not a member", test_listed_crate_not_a_member),
                ("unlisted crate", test_unlisted_crate),
                ("template manifest", test_template_manifest_checks_nothing),
                ("manifest problems", test_manifest_problems),
                ("cargo problems", test_cargo_problems),
                ("manifest path and usage", test_custom_manifest_path_and_usage),
            ],
        ),
    )

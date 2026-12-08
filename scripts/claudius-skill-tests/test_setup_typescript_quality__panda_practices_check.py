#!/usr/bin/env python3
"""Behavior test for panda-practices-check.mjs.template (C-18)."""

from __future__ import annotations

import json
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-typescript-quality/assets/pandacss/panda-practices-check.mjs.template"
CONFIG = """import { defineConfig } from '@pandacss/dev';
export default defineConfig({
  strictTokens: true,
  jsxFramework: 'react',
  include: ['./src/**/*.{ts,tsx}'],
});
"""
PACKAGE = {
    "scripts": {"panda:codegen": "panda codegen"},
    "devDependencies": {"@pandacss/dev": "1.0.0"},
}
GOOD_SOURCE = (
    "import { css } from '../styled-system/css';\n"
    "export const Box = () => <div className={css({ color: 'fg.default' })} />;\n"
)


def project(files: dict[str, str] | None = None, *, drop: tuple[str, ...] = ()) -> dict:
    base = {
        "panda.config.ts": CONFIG,
        "package.json": json.dumps(PACKAGE),
        "src/Box.tsx": GOOD_SOURCE,
    }
    base.update(files or {})
    return {path: text for path, text in base.items() if path not in drop}


def check(
    files: dict[str, str],
    env: dict[str, str] | None = None,
    *,
    checkout: str = "",
) -> object:
    node = h.require_tool("node")
    with tempfile.TemporaryDirectory(prefix="panda-practices-") as temp_dir:
        root = Path(temp_dir) / checkout if checkout else Path(temp_dir)
        root.mkdir(parents=True, exist_ok=True)
        script = h.materialise(TEMPLATE, root / "scripts/check-pandacss-practices.mjs")
        h.write(root, files)
        return h.run([node, script], cwd=root, env=env)


def test_pass() -> None:
    result = check(project({"src/styles/tokens.ts": "export const red = '#ff0000';\n"}))
    h.expect(result, 0, "PandaCSS practice check passed (2 files).", "clean project")


def test_source_violations() -> None:
    cases = {
        "raw color": (
            "src/A.tsx",
            "const c = '#abcdef';\n",
            "src/A.tsx:1: raw color found",
        ),
        "rgb color": ("src/a.css", ".a { color: rgb(0, 0, 0); }\n", "raw color found"),
        "inline style": (
            "src/B.tsx",
            "export const B = () => <p style={{ margin: 0 }} />;\n",
            "src/B.tsx:1: avoid inline style=",
        ),
        "css variable": (
            "src/c.css",
            ".c {\n  color: var(--brand);\n}\n",
            "src/c.css:2: direct CSS variable reference",
        ),
    }
    for label, (path, text, needle) in cases.items():
        result = check(project({path: text}))
        h.expect(result, 1, needle, label)
        h.expect(result, 1, "PandaCSS practice check failed:", label)


def test_allowlists() -> None:
    allowed = project(
        {
            "src/theme/colors.ts": "export const c = 'var(--x) #fff';\n",
            "src/d.css": ".d { width: var(--w); } /* pandacss-allow-runtime-var */\n",
            "src/runtime/e.css": ".e { width: var(--w); }\n",
        },
    )
    result = check(allowed, {"PANDACSS_CHECK_RUNTIME_VAR_PATHS": "/runtime/"})
    h.expect(result, 0, "passed (4 files)", "allowlisted files")
    result = check(allowed)
    h.expect(result, 1, "src/runtime/e.css:1: direct CSS variable", "no runtime list")


def test_ignored_paths() -> None:
    ignored = {
        "src/node_modules/x/a.tsx": "const c = '#123';\n",
        "src/styled-system/b.ts": "const c = '#123';\n",
    }
    result = check(project(ignored))
    h.expect(result, 0, "passed (1 files)", "ignored directories")


def test_checkout_directory() -> None:
    # Review finding: fragments were matched against absolute paths, so a
    # checkout under a theme/ or tokens/ directory allowed raw colors anywhere.
    files = project({"src/A.tsx": "const c = '#abcdef';\n"})
    for parent in ("theme/repo", "tokens/repo", "node_modules/repo"):
        result = check(files, checkout=parent)
        h.expect(result, 1, "src/A.tsx:1: raw color found", f"checkout under {parent}")


def test_config_and_package() -> None:
    cases = {
        "missing config": (project(drop=("panda.config.ts",)), "missing panda.config"),
        "strictTokens": (
            project({"panda.config.ts": CONFIG.replace("true", "false")}),
            "expected strictTokens: true",
        ),
        "jsxFramework": (
            project({"panda.config.ts": CONFIG.replace("'react'", "'vue'")}),
            "expected jsxFramework: 'react'",
        ),
        "include": (
            project({"panda.config.ts": CONFIG.replace("include:", "exclude:")}),
            "expected explicit include globs",
        ),
        "missing package.json": (
            project(drop=("package.json",)),
            "missing package.json",
        ),
        "codegen script": (
            project({"package.json": json.dumps({**PACKAGE, "scripts": {}})}),
            "missing scripts.panda:codegen",
        ),
        "dependency": (
            project({"package.json": json.dumps({"scripts": PACKAGE["scripts"]})}),
            "missing @pandacss/dev dependency",
        ),
    }
    for label, (files, needle) in cases.items():
        h.expect(check(files), 1, needle, label)


def test_nothing_checked() -> None:
    result = check(project(drop=("src/Box.tsx",)))
    h.expect(result, 1, "no source files found under", "no sources")
    only_ignored = project(
        {"src/node_modules/a.tsx": GOOD_SOURCE, "src/notes.txt": "x\n"},
        drop=("src/Box.tsx",),
    )
    h.expect(check(only_ignored), 1, "no source files found under", "only ignored")
    result = check(project(), {"PANDACSS_CHECK_ROOTS": "src,web"})
    h.expect(result, 1, "PANDACSS_CHECK_ROOTS: web does not exist", "missing root")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("source violations", test_source_violations),
                ("allowlists", test_allowlists),
                ("ignored paths", test_ignored_paths),
                ("checkout directory", test_checkout_directory),
                ("config and package", test_config_and_package),
                ("nothing checked", test_nothing_checked),
            ],
        ),
    )

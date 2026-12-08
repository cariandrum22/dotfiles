#!/usr/bin/env python3
"""Static checks over every executable and data template of the skills.

Finding C-18: pre-commit's file-type detection skips ``*.template`` files, so
no linter ever looked at them. Every template under ``skills/*/assets`` (any
depth) is checked here after its placeholders are replaced by neutral values:

- ``.sh.template``: ``bash -n`` and shellcheck
- ``.py.template``: ``ast.parse`` and ruff with the repository's config
- ``.mjs.template`` / ``.cjs.template``: ``node --check``
- ``.json`` / ``.json.template``: ``json.loads``
- ``.yml.template`` / ``.yaml.template``: parsed by yq
- ``.toml.template``: ``tomllib.loads``
- every asset file: each ``uses:`` names a local action (``./``) or is
  pinned by a full commit SHA (a ``docker://`` image by its sha256 digest)

A missing checker tool is a failure, and so is a glob that finds nothing.
"""

from __future__ import annotations

import ast
import json
import re
import tempfile
import tomllib
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

ASSET_GLOB = "*/assets/**/*"
# Placeholders whose neutral value must keep the surrounding syntax valid.
NEUTRAL = {
    "__LINT_STEPS__": "",
    "__SCAN_STEPS__": "",
    "__TEST_STEPS__": "",
    "__TEST_SERVICES__": "{}",
    "__OPTIONAL_PLUGINS__": "",
    "__LOCALES__": "[en]",
    "{{LLVM_MAJOR}}": "18",
}
# Every executable kind must be present, or the glob is wrong.
REQUIRED_KINDS = (
    ".sh.template",
    ".py.template",
    ".mjs.template",
    ".cjs.template",
    ".toml.template",
)
USES = re.compile(r"""^\s*(?:-\s+)?uses:\s*["']?([^\s#"']*)""", re.MULTILINE)


def neutral(text: str) -> str:
    for key, value in NEUTRAL.items():
        text = text.replace(key, value)
    return h.PLACEHOLDER.sub("placeholder", text)


def templates() -> dict[str, list[Path]]:
    kinds: dict[str, list[Path]] = {}
    suffixes = (
        ".sh.template",
        ".py.template",
        ".mjs.template",
        ".cjs.template",
        ".toml.template",
        ".json.template",
        ".json",
        ".yml.template",
        ".yaml.template",
    )
    for path in sorted(h.SKILLS.glob(ASSET_GLOB)):
        if not path.is_file():
            continue
        for suffix in suffixes:
            if path.name.endswith(suffix):
                kinds.setdefault(suffix, []).append(path)
                break
    missing = [kind for kind in REQUIRED_KINDS if not kinds.get(kind)]
    if missing:
        h.fail(f"no templates found for {missing} under {h.SKILLS}/{ASSET_GLOB}")
    return kinds


def materialise_neutral(path: Path, tmp: Path, suffix: str) -> Path:
    relative = path.relative_to(h.SKILLS)
    name = "__".join(relative.parts).removesuffix(".template")
    if not name.endswith(suffix):
        name += suffix
    target = tmp / name
    target.write_text(neutral(path.read_text(encoding="utf-8")), encoding="utf-8")
    return target


def collect(errors: list[str], label: str, result: object) -> None:
    code = result.returncode  # type: ignore[attr-defined]
    if code != 0:
        output = result.stdout + result.stderr  # type: ignore[attr-defined]
        errors.append(f"{label}:\n{output.rstrip()}")


def check_shell(paths: list[Path], tmp: Path, errors: list[str]) -> int:
    bash = h.require_tool("bash")
    shellcheck = h.require_tool("shellcheck")
    for path in paths:
        target = materialise_neutral(path, tmp, ".sh")
        label = str(path.relative_to(h.ROOT))
        collect(errors, f"{label}: bash -n", h.run([bash, "-n", target]))
        collect(
            errors,
            f"{label}: shellcheck",
            h.run([shellcheck, "--shell=bash", "--format=gcc", target]),
        )
    return len(paths)


def check_python(paths: list[Path], tmp: Path, errors: list[str]) -> int:
    ruff = h.require_tool("ruff")
    config = h.ROOT / ".ruff.toml"
    for path in paths:
        target = materialise_neutral(path, tmp, ".py")
        label = str(path.relative_to(h.ROOT))
        try:
            ast.parse(target.read_text(encoding="utf-8"), filename=label)
        except SyntaxError as error:
            errors.append(f"{label}: does not parse: {error}")
            continue
        collect(
            errors,
            f"{label}: ruff check",
            h.run(
                [
                    ruff,
                    "check",
                    "--no-cache",
                    "--output-format=concise",
                    "--config",
                    config,
                    target,
                ],
                cwd=tmp,
            ),
        )
    return len(paths)


def check_node(paths: list[Path], tmp: Path, errors: list[str]) -> int:
    node = h.require_tool("node")
    for path in paths:
        # `.mjs` or `.cjs`: node reads the module kind from the extension.
        extension = "." + path.name.removesuffix(".template").rsplit(".", 1)[-1]
        target = materialise_neutral(path, tmp, extension)
        label = str(path.relative_to(h.ROOT))
        collect(errors, f"{label}: node --check", h.run([node, "--check", target]))
    return len(paths)


def check_json(paths: list[Path], errors: list[str]) -> int:
    for path in paths:
        try:
            json.loads(neutral(path.read_text(encoding="utf-8")))
        except json.JSONDecodeError as error:
            errors.append(f"{path.relative_to(h.ROOT)}: invalid JSON: {error}")
    return len(paths)


def check_toml(paths: list[Path], errors: list[str]) -> int:
    for path in paths:
        try:
            tomllib.loads(neutral(path.read_text(encoding="utf-8")))
        except tomllib.TOMLDecodeError as error:
            errors.append(f"{path.relative_to(h.ROOT)}: invalid TOML: {error}")
    return len(paths)


def uses_problem(uses: str) -> str | None:
    """Return why a `uses:` value is not pinned, or None when it is."""
    if uses.startswith("./"):
        return None
    if uses.startswith("docker://"):
        if re.search(r"@sha256:[0-9a-f]{64}$", uses):
            return None
        return f"image is not pinned by digest: {uses!r}"
    action, _, ref = uses.rpartition("@")
    if action and re.fullmatch(r"[0-9a-f]{40}", ref):
        return None
    return f"action is not pinned by full SHA: {uses!r}"


def check_uses_pinned(errors: list[str]) -> int:
    """Check every `uses:` in every asset file, whatever its kind."""
    count = 0
    for path in sorted(h.SKILLS.glob(ASSET_GLOB)):
        if not path.is_file() or "__pycache__" in path.parts:
            continue
        text = path.read_text(encoding="utf-8", errors="replace")
        for uses in USES.findall(text):
            count += 1
            problem = uses_problem(uses)
            if problem:
                errors.append(f"{path.relative_to(h.ROOT)}: {problem}")
    if count == 0:
        h.fail(f"no `uses:` found under {h.SKILLS}/{ASSET_GLOB}; nothing was checked")
    return count


def check_yaml(paths: list[Path], tmp: Path, errors: list[str]) -> int:
    yq = h.require_tool("yq")
    version = h.run([yq, "--version"])
    if not re.search(r"mikefarah|version v4", version.stdout + version.stderr):
        h.fail(f"yq is not mikefarah/yq v4: {version.stdout.strip()}")
    for path in paths:
        target = materialise_neutral(path, tmp, ".yml")
        label = str(path.relative_to(h.ROOT))
        collect(errors, f"{label}: YAML parse", h.run([yq, "eval", ".", target]))
    return len(paths)


def test_all_templates() -> None:
    kinds = templates()
    errors: list[str] = []
    with tempfile.TemporaryDirectory(prefix="template-static-") as temp_dir:
        tmp = Path(temp_dir)
        counts = {
            "shell": check_shell(kinds[".sh.template"], tmp, errors),
            "python": check_python(kinds[".py.template"], tmp, errors),
            "node": check_node(
                kinds[".mjs.template"] + kinds[".cjs.template"],
                tmp,
                errors,
            ),
            "toml": check_toml(kinds[".toml.template"], errors),
            "json": check_json(
                kinds.get(".json.template", []) + kinds.get(".json", []),
                errors,
            ),
            "yaml": check_yaml(
                kinds.get(".yml.template", []) + kinds.get(".yaml.template", []),
                tmp,
                errors,
            ),
            "uses": check_uses_pinned(errors),
        }
    print("checked: " + ", ".join(f"{n} {kind}" for kind, n in counts.items()))
    if errors:
        h.fail(f"{len(errors)} template problem(s):\n" + "\n".join(errors))


def test_neutral_values_leave_no_placeholder() -> None:
    # A neutral value that itself looks like a placeholder would hide one.
    for value in NEUTRAL.values():
        if h.PLACEHOLDER.search(value):
            h.fail(f"neutral value is a placeholder: {value!r}")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("neutral values", test_neutral_values_leave_no_placeholder),
                ("all templates", test_all_templates),
            ],
        ),
    )

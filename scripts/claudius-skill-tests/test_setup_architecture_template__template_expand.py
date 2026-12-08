#!/usr/bin/env python3
"""Behavior test for template-expand.sh.template (C-18)."""

from __future__ import annotations

import hashlib
import os
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

TEMPLATE = "setup-architecture-template/assets/template-expand.sh.template"
FILES = {
    "README.md": "# Template\n",
    "src/app/main.rs": "fn main() {}\n",
    "scripts/run.sh": "#!/bin/sh\necho run\n",
}


def digest(text: str) -> str:
    return hashlib.sha256(text.encode()).hexdigest()


def manifest_for(files: dict[str, str], prefix: str = "") -> str:
    return "".join(f"{digest(text)}  {prefix}{path}\n" for path, text in files.items())


class Fixture:
    """A source tree, its manifest, an empty destination, and the script."""

    def __init__(self, root: Path) -> None:
        self.root = root
        self.script = h.materialise(TEMPLATE, root / "template-expand.sh")
        self.source = root / "source"
        self.dest = root / "dest"
        self.manifest = root / "manifest.sha256"
        h.write(self.source, FILES)
        (self.source / "scripts/run.sh").chmod(0o755)
        self.dest.mkdir()
        self.manifest.write_text(manifest_for(FILES), encoding="utf-8")

    def expand(self, *extra: str, dest: bool = True) -> object:
        args = ["--source", str(self.source), "--manifest", str(self.manifest)]
        if dest:
            args += ["--dest", str(self.dest)]
        return h.run([h.require_tool("bash"), self.script, *args, *extra])

    def copied(self) -> list[str]:
        return sorted(
            str(p.relative_to(self.dest)) for p in self.dest.rglob("*") if p.is_file()
        )


def with_fixture(case: object) -> object:
    def wrapped() -> None:
        with tempfile.TemporaryDirectory(prefix="template-expand-") as temp_dir:
            case(Fixture(Path(temp_dir)))  # type: ignore[operator]

    return wrapped


def refused(fixture: Fixture, needle: str, label: str, *extra: str) -> None:
    result = fixture.expand(*extra)
    h.expect(result, 1, needle, label)
    h.expect(result, 1, "nothing was copied", label)
    if fixture.copied():
        h.fail(f"{label}: files were copied: {fixture.copied()}")


@with_fixture
def test_pass(fixture: Fixture) -> None:
    result = fixture.expand()
    h.expect(result, 0, "copied and verified 3 file(s)", "expand")
    for path, text in FILES.items():
        h.expect(result, 0, f"{digest(text)}  {path}", "candidate lines")
        if (fixture.dest / path).read_text(encoding="utf-8") != text:
            h.fail(f"expand: {path} differs from the source")
    if not os.access(fixture.dest / "scripts/run.sh", os.X_OK):
        h.fail("expand: the executable bit was not kept")
    # A second run never overwrites what the first created.
    refused_again = fixture.expand()
    h.expect(refused_again, 1, "it is never overwritten", "second run")


@with_fixture
def test_verify_only(fixture: Fixture) -> None:
    result = fixture.expand("--verify-only", dest=False)
    h.expect(result, 0, "verified 3 source file(s)", "verify only")
    if fixture.copied():
        h.fail("verify only: files were copied")


@with_fixture
def test_prefix(fixture: Fixture) -> None:
    fixture.manifest.write_text(
        manifest_for(FILES, "templates/api/") + f"{digest('x')}  other/file\n",
        encoding="utf-8",
    )
    result = fixture.expand("--prefix", "templates/api/")
    h.expect(result, 0, "(1 entries outside the prefix ignored)", "prefix")
    h.expect(result, 0, "copied and verified 3 file(s)", "prefix")


@with_fixture
def test_source_mismatch(fixture: Fixture) -> None:
    (fixture.source / "README.md").write_text("# Changed\n", encoding="utf-8")
    refused(fixture, "README.md does not match the manifest", "digest mismatch")


@with_fixture
def test_unlisted_source_file(fixture: Fixture) -> None:
    h.write(fixture.source, {"extra.txt": "x\n"})
    refused(fixture, "extra.txt is in the source but not in the manifest", "unlisted")


@with_fixture
def test_missing_source_file(fixture: Fixture) -> None:
    (fixture.source / "README.md").unlink()
    refused(fixture, "README.md is listed in the manifest and is missing", "missing")


@with_fixture
def test_symlink_in_source(fixture: Fixture) -> None:
    (fixture.source / "link").symlink_to("README.md")
    refused(fixture, "link is not a regular file", "symlink in source")


@with_fixture
def test_manifest_errors(fixture: Fixture) -> None:
    good = manifest_for(FILES)
    cases = {
        "traversal": (good + f"{digest('x')}  ../escape\n", "is not canonical"),
        "absolute": (good + f"{digest('x')}  /etc/passwd\n", "is not canonical"),
        "duplicate": (good + good.splitlines()[0] + "\n", "is listed more than once"),
        "malformed": (good + "not a manifest line\n", "malformed line"),
        "uppercase hex": (good.upper(), "malformed line"),
        "carriage return": (good.replace("\n", "\r\n"), "carriage return"),
    }
    for label, (text, needle) in cases.items():
        fixture.manifest.write_text(text, encoding="utf-8")
        refused(fixture, needle, label)
        h.expect(fixture.expand(), 1, "no file was verified", label)


@with_fixture
def test_destination_conflicts(fixture: Fixture) -> None:
    h.write(fixture.dest, {"README.md": "mine\n"})
    result = fixture.expand()
    h.expect(result, 1, "README.md already exists; it is never overwritten", "exists")
    if (fixture.dest / "README.md").read_text(encoding="utf-8") != "mine\n":
        h.fail("exists: an existing file was overwritten")
    if fixture.copied() != ["README.md"]:
        h.fail(f"exists: files were copied: {fixture.copied()}")
    (fixture.dest / "README.md").unlink()
    elsewhere = fixture.root / "elsewhere"
    elsewhere.mkdir()
    (fixture.dest / "src").symlink_to(elsewhere)
    result = fixture.expand()
    h.expect(result, 1, "is a symbolic link or not a directory", "symlinked parent")
    if any(elsewhere.iterdir()):
        h.fail("symlinked parent: a file was written through the link")
    (fixture.dest / "src").unlink()
    fixture.dest.rmdir()
    refused(fixture, "is not an existing directory", "missing destination")


@with_fixture
def test_arguments(fixture: Fixture) -> None:
    bash = h.require_tool("bash")
    result = h.run([bash, fixture.script, "--source", str(fixture.source)])
    h.expect(result, 1, "--source and --manifest are required", "no manifest")
    result = fixture.expand(dest=False)
    h.expect(result, 1, "--dest is required", "no dest")
    result = fixture.expand("--bogus")
    h.expect(result, 1, "unknown argument: --bogus", "unknown argument")
    result = h.run([bash, fixture.script, "--source"])
    h.expect(result, 1, "--source needs a value", "missing value")
    fixture.manifest.unlink()
    result = fixture.expand()
    h.expect(result, 1, "not found", "missing manifest")


@with_fixture
def test_nothing_checked(fixture: Fixture) -> None:
    fixture.manifest.write_text("# no entries\n", encoding="utf-8")
    refused(fixture, "the manifest selects no entries", "empty manifest")
    fixture.manifest.write_text(manifest_for(FILES), encoding="utf-8")
    refused(
        fixture,
        "selects no entries (ignored 3",
        "prefix selects none",
        "--prefix",
        "x",
    )


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("pass", test_pass),
                ("verify only", test_verify_only),
                ("prefix", test_prefix),
                ("source mismatch", test_source_mismatch),
                ("unlisted source file", test_unlisted_source_file),
                ("missing source file", test_missing_source_file),
                ("symlink in source", test_symlink_in_source),
                ("manifest errors", test_manifest_errors),
                ("destination conflicts", test_destination_conflicts),
                ("arguments", test_arguments),
                ("nothing checked", test_nothing_checked),
            ],
        ),
    )

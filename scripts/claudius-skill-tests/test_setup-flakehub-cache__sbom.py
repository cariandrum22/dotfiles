#!/usr/bin/env python3
"""Exercise the INV-FH-11 resolver, complete documents and read-only inventory."""

import json
from pathlib import Path
from tempfile import TemporaryDirectory

import _harness as h  # noqa: PLC2701 - shared fixtures

ASSETS = h.SKILLS / "setup-flakehub-cache/assets"
TOOL = Path("scripts/flakehub-sbom.py")
OUTPUT = "/nix/store/" + "a" * 32 + "-fixture-1.0"
SOURCE = "/nix/store/" + "b" * 32 + "-source"
DRV = "/nix/store/" + "c" * 32 + "-fixture-1.0.drv"
PACKAGE = {
    "producer": "demo",
    "version": "1.0",
    "purl": "pkg:generic/fixture@1.0",
    "cpe": "cpe:2.3:a:demo:fixture:1.0:*:*:*:*:*:*:*",
    "patches": ["fix.patch"],
}


def closure(deriver: str | None) -> str:
    return json.dumps({
        SOURCE: {"narHash": "source-hash"},
        OUTPUT: {"narHash": "package-hash", "deriver": deriver},
    })


def setup(root: Path) -> None:
    h.materialise(ASSETS / "flakehub-sbom.py.template", root / TOOL)
    h.stub_tool(
        root / "bin",
        "nix-store",
        script=r"""
case "$1 $2 $3" in
  "--check-validity $SOURCE ") exit 0 ;;
  "--check-validity $OUTPUT ") [[ $MODE != invalid ]] ;;
  "--query --valid-derivers $SOURCE") exit 0 ;;
  "--query --valid-derivers $OUTPUT")
    case "$MODE" in
      error) exit 1 ;;
      zero|invalid) exit 0 ;;
      ambiguous) printf '%s\n' "$DRV" "${DRV%.drv}-other.drv" ;;
      malformed) echo ../wrong.drv ;;
      *) echo "$DRV" ;;
    esac ;;
  "--query --outputs $DRV")
    if [[ $MODE == unavailable ]]; then exit 1; fi
    if [[ $MODE == bad_output ]]; then echo malformed; fi
    if [[ $MODE == mismatch ]]; then echo "$SOURCE"; else echo "$OUTPUT"; fi ;;
  *) exit 2 ;;
esac
""",
    )


def resolve(root: Path, raw: str, mode: str, code: int, message: str = "") -> str:
    result = h.run(
        [h.python315(), "-I", TOOL, "resolve"],
        root,
        {"MODE": mode, "SOURCE": SOURCE, "OUTPUT": OUTPUT, "DRV": DRV},
        stdin=raw,
        path=[root / "bin"],
    )
    h.expect(result, code, message, mode)
    if code and result.stdout:
        h.fail(f"{mode} emitted partial metadata")
    return result.stdout


def generate(root: Path, leg: str, raw: str, mode: str) -> None:
    folder = root / leg
    folder.mkdir(exist_ok=True)
    resolved = resolve(root, raw, mode, 0)
    data = json.loads(resolved)
    if data[SOURCE]["deriver"] is not None:
        h.fail("the source must stay a store-object")
    component = PACKAGE if data[OUTPUT]["deriver"] == DRV else {"type": "store-object"}
    documents = {
        "path-info.json": raw,
        "resolved.json": resolved,
        "sbom.json": json.dumps({"components": [component]}),
        "vex.json": json.dumps({"statements": [{"product": component}]}),
    }
    for name, content in documents.items():
        (folder / name).write_text(content, encoding="utf-8")


def compare(root: Path, code: int, message: str) -> None:
    h.expect(
        h.run([h.python315(), "-I", TOOL, "compare", "cold", "cached"], root),
        code,
        message,
    )


def regression(root: Path) -> None:
    generate(root, "cold", closure(DRV), "error")
    generate(root, "cached", closure(None), "one")
    compare(root, 0, "1 recovered")
    no_key = json.loads(closure(None))
    del no_key[OUTPUT]["deriver"]
    generate(root, "cached", json.dumps(no_key), "one")
    compare(root, 0, "1 recovered")
    for name in ("sbom.json", "vex.json"):
        file = root / "cached" / name
        original = file.read_text(encoding="utf-8")
        for field in PACKAGE:
            file.write_text(
                original.replace(f'"{field}":', '"lost":'),
                encoding="utf-8",
            )
            compare(root, 1, f"{name} differs")
        file.write_text(original + "\n", encoding="utf-8")
        compare(root, 1, f"{name} differs")
        file.unlink()
        compare(root, 2, "INPUT")
        file.write_text(original, encoding="utf-8")
    generate(root, "cached", closure(DRV), "error")
    compare(root, 1, "no missing Deriver")
    generate(root, "cached", closure(None), "zero")
    compare(root, 1, "resolved deriver differs")
    generate(root, "cached", closure(None).replace("package-hash", "other"), "one")
    compare(root, 1, "narHash")


def invalid_queries(root: Path) -> None:
    for mode, code, message in (
        ("ambiguous", 1, "ambiguous derivers"),
        ("malformed", 2, "invalid deriver"),
        ("error", 2, "INPUT"),
        ("invalid", 2, "INPUT"),
        ("bad_output", 2, "invalid output list"),
        ("mismatch", 1, "does not produce"),
    ):
        resolve(root, closure(None), mode, code, message)
    resolve(root, closure(DRV), "unavailable", 2, "cannot verify outputs")
    resolve(root, closure("unknown-deriver"), "one", 2, "invalid deriver")
    resolve(root, "{}", "one", 2, "nonempty")
    resolve(root, '{"x":{},"x":{}}', "one", 2, "duplicate JSON key")


def inventory(root: Path) -> None:
    checker = h.materialise(
        ASSETS / "flakehub-cache-check.py.template",
        root / "scripts/flakehub-cache-check.py",
    )
    workflows = root / ".github/workflows"
    workflows.mkdir(parents=True)
    (workflows / "ci.yml").write_text(
        "on: push\njobs: {ci: {runs-on: ubuntu-latest, steps: [{run: 'true'}]}}\n",
        encoding="utf-8",
    )
    (root / "flake.nix").write_text("{}", encoding="utf-8")
    (root / "generator.py").write_text(
        'open("executed", "w")\n'
        'producer = info.get("deriver") or "store-object"  # private-marker\n',
        encoding="utf-8",
    )
    (root / "generator.sh").write_text("nix path-info --json | make-sbom\n")
    h.stub_tool(root / "bin", "nix-store", script="touch executed")
    result = h.run(
        [h.python315(), "-I", checker, "--preflight"],
        root,
        path=[root / "bin"],
    )
    h.expect(result, 0, "generator.py:2 REVIEW INV-FH-11")
    h.expect(result, 0, "possible silent deriver: null -> store-object downgrade")
    h.expect(result, 0, "verify local lookup, ambiguity handling")
    h.expect(result, 0, "generator.sh:1 REVIEW INV-FH-11")
    if (root / "executed").exists() or "private-marker" in result.stdout:
        h.fail("inventory executed a generator or disclosed code")


def main() -> None:
    with TemporaryDirectory() as tmp:
        root = Path(tmp)
        setup(root)
        regression(root)
        invalid_queries(root)
        inventory(root)


if __name__ == "__main__":
    main()

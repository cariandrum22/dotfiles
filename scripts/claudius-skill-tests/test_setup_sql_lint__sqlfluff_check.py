#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-sql-lint/assets/sqlfluff-check.py.template.

sqlfluff is a stub that writes the JSON result shape recorded from sqlfluff
4.6.0 (`lint --format json --write-output`), with no violation, for every
file it is given. sqlfluff 4.6.0 was observed to honor each suppression this
test expects the gate to reject: `/* noqa */`, `/* noqa: disable=all */`,
`-- noqa:<TAB>disable=all`, `-- noqa: capitalisation` (a rule group), and a
`/* sqlfluff:rules:... */` directive. The template needs Python 3.15.

`sqlfluff render` prints the file, or `<file>.rendered` when it exists (the
recorded output of sqlfluff 4.6.0 for that template), followed by an empty
line, as sqlfluff does; it fails when `<file>.render-fails` exists.

sqlfluff 4.6.0 (`--dialect ansi`) was also observed to honor, with LT01 in
the same line hidden: `/* -- noqa: LT01 */ -- noqa: disable=all`,
`-- noqa: CP01 */ -- noqa: disable=all`, `# noqa: disable=all` (ANSI lexes
`#` as a comment), `'a\\'' -- noqa: disable=all` (the backslash escapes the
quote), a `-- sqlfluff:exclude_rules:all` line inside a string literal, and
a Jinja expression that renders to `-- noqa: disable=all`.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-sql-lint/assets/sqlfluff-check.py.template"
)

STUB = r"""#!/bin/sh
if [ "$1" = render ]; then
  [ "$2" = --nocolor ] && [ "$3" = -- ] && [ "$#" -eq 4 ] || { echo "stub: bad render argv: $*" >&2; exit 2; }
  [ -e "$4.render-fails" ] && { echo "Undefined jinja template variable" >&2; exit 1; }
  if [ -e "$4.rendered" ]; then cat "$4.rendered"; else cat "$4"; fi
  echo
  exit 0
fi
out=""
files=""
seen=0
while [ "$#" -gt 0 ]; do
  if [ "$seen" -eq 1 ]; then files="$files $1"
  elif [ "$1" = --write-output ]; then out="$2"; shift
  elif [ "$1" = -- ]; then seen=1
  fi
  shift
done
sep=""
printf '[' >"$out"
for f in $files; do
  printf '%s{"filepath": "%s", "violations": [], "statistics": {"source_chars": 16, "templated_chars": 16, "segments": 24, "raw_segments": 13}, "timings": {"templating": 0.0002, "lexing": 0.0003, "parsing": 0.0028, "linting": 0.0021}}' "$sep" "$f" >>"$out"
  sep=", "
done
printf ']' >>"$out"
"""

FAILURES: list[str] = []


def run(sql: dict[str, str]) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        repo.mkdir()
        bin_dir.mkdir()
        (bin_dir / "sqlfluff").write_text(STUB, encoding="utf-8")
        (bin_dir / "sqlfluff").chmod(stat.S_IRWXU)
        script = repo / "sqlfluff-check.py"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for name, text in sql.items():
            (repo / name).write_text(text, encoding="utf-8")
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env["GIT_CEILING_DIRECTORIES"] = str(root)
        subprocess.run(["git", "init", "-q"], cwd=repo, check=True, env=env)
        subprocess.run(["git", "add", "-A"], cwd=repo, check=True, env=env)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        return subprocess.run(
            [sys.executable, str(script)],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )


def expect(
    name: str,
    result: subprocess.CompletedProcess[str],
    code: int,
    text: str,
) -> None:
    output = result.stdout + result.stderr
    if result.returncode != code or text not in output:
        FAILURES.append(
            f"{name}: expected exit {code} with {text!r}, got {result.returncode}:\n{output}",
        )
    else:
        print(f"ok - {name}")


def main() -> int:
    if sys.version_info < (3, 15):
        sys.stderr.write(
            "precondition failed: run this test with Python 3.15 or newer\n",
        )
        return 1
    clean = "select a from t\n"
    expect(
        "pass with named rules",
        run({
            "a.sql": clean,
            "b.sql": "select a from t -- noqa: LT01, CP01\n",
            "c.sql": "select a from t /* noqa: layout.spacing */\n",
            "d.sql": "-- noqa: disable=LT05\nselect a from t\n-- noqa: enable=all\n",
            "e.sql": "-- sqlfluff:dialect:postgres\nselect a from t\n",
            "f.sql": "select a #> '{b}' from t /* -- noqa: LT01 */\n",
            "g.sql": "select a -- noqa: LT01\n/* doc: the noqa\n  above names LT01 */\n",
            "h.sql": "-- sqlfluff:templater:jinja\nselect {{ col }} from t\n",
        }),
        0,
        "sqlfluff-check: 8 file(s) linted, no findings.",
    )

    # M-06: whitespace, a bare colon, block comments, directives in blocks.
    cases = {
        "M-06 tab inside noqa: disable=all": (
            "-- noqa:\tdisable=all\n" + clean,
            "'noqa: disable=all'",
        ),
        "M-06 newline-free bare 'noqa:'": (
            "select a from t -- noqa:\n",
            "'noqa' with ''",
        ),
        "M-06 bare noqa": ("select a from t --noqa\n", "'noqa' without a rule code"),
        "M-06 block comment noqa": (
            "select a from t /* noqa */\n",
            "'noqa' without a rule code",
        ),
        "M-06 block comment disable=all": (
            "/* noqa: disable=all */\n" + clean,
            "'noqa: disable=all'",
        ),
        "M-06 multi-line block noqa": (
            "/*\n  NOQA :  DISABLE = ALL\n*/\n" + clean,
            "'noqa: disable=all'",
        ),
        "M-06 rule group": (
            "select a from t -- noqa: capitalisation\n",
            "which is not one rule code or name",
        ),
        "M-06 glob": (
            "select a from t -- noqa: LT*\n",
            "which is not one rule code or name",
        ),
        "M-06 parse category": (
            "select a from t -- noqa: PRS\n",
            "PRS category, which hides errors",
        ),
        "M-06 block directive": (
            "/* sqlfluff:rules:capitalisation.keywords:capitalisation_policy:lower */\n"
            + clean,
            "in-file directive 'sqlfluff:rules'",
        ),
        "M-06 spaced line directive": (
            "--  sqlfluff : rules:x\n" + clean,
            "in-file directive 'sqlfluff:rules'",
        ),
        # R-C4: a second comment on the same line, after the first `*/`.
        "R-C4 line noqa after a block comment": (
            "SELECT 1 /* -- noqa: LT01 */ -- noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
        "R-C4 line noqa after a stray '*/'": (
            "SELECT 1 -- noqa: LT01 */ -- noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
        # R-C4: `--` inside a multi-line block comment; the rule list goes on.
        "R-C4 line noqa continued in a block comment": (
            "SELECT 1 /* -- noqa: LT01\n, PRS */\n",
            "a.sql:1: 'noqa' for the PRS category",
        ),
        "R-C4 noqa on a later line of a block comment": (
            "SELECT 1 /* doc\nnoqa: disable=all */\n",
            "a.sql:2: 'noqa: disable=all'",
        ),
        "R-C4 rule list goes on after a block close": (
            "SELECT '/*' -- noqa: LT01 */, PRS\n",
            "which is not one rule code or name",
        ),
        # R-M2: `#` starts a comment in ANSI and MySQL.
        "R-M2 hash noqa": (
            "SELECT 1 # noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
        "R-M2 hash noqa with a mysql dialect": (
            "-- sqlfluff:dialect:mysql\nSELECT 1 #noqa\n",
            "a.sql:2: 'noqa' without a rule code",
        ),
        "R-M2 hash directive": (
            "# sqlfluff:exclude_rules:all\n" + clean,
            "in-file directive 'sqlfluff:exclude_rules'",
        ),
        # Same kind: string syntax differs between dialects.
        "backslash-escaped quote before a comment": (
            "SELECT 'a\\'' -- noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
        "doubled quote before a comment": (
            "SELECT 'a''' -- noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
        "directive line inside a string literal": (
            "SELECT\n'\n-- sqlfluff:exclude_rules:all\n' AS x\n",
            "a.sql:3: in-file directive 'sqlfluff:exclude_rules'",
        ),
        "noqa after a dollar-quoted string": (
            "SELECT $q$ ' $q$ -- noqa\n",
            "a.sql:1: 'noqa' without a rule code",
        ),
        "noqa after a nested block comment": (
            "SELECT 1 /* /* x */ */ -- noqa: disable=all\n",
            "a.sql:1: 'noqa: disable=all'",
        ),
    }
    for name, (text, message) in cases.items():
        expect(name, run({"a.sql": text}), 1, message)

    # Same kind: a template writes the comment (recorded from sqlfluff 4.6.0).
    jinja = "{% set c = '-' ~ '-' %}SELECT    1 {{ c }} noqa: disable=all\n"
    expect(
        "comment written by a template",
        run({"a.sql": jinja, "a.sql.rendered": "SELECT    1 -- noqa: disable=all\n"}),
        1,
        "a.sql (rendered):1: 'noqa: disable=all'",
    )
    expect(
        "template that does not render",
        run({"a.sql": "SELECT {{ undefined_macro() }}\n", "a.sql.render-fails": ""}),
        1,
        "a template that does not render cannot be checked",
    )

    expect("nothing to lint", run({"README": "x\n"}), 1, "no tracked SQL file to lint")

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all sqlfluff-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

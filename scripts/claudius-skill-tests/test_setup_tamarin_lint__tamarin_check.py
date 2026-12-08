#!/usr/bin/env python3
# ruff: noqa: C901, E501, S404
"""Behavior test of setup-tamarin-lint/assets/tamarin-check.sh.template.

tamarin-prover is a stub that prints output recorded from tamarin-prover
1.12.0 (Maude 3.5.1) for the two theories below. `timeout` is a stub that
runs its command. Set CLAUDIUS_TEST_BASH to run the script with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-tamarin-lint/assets/tamarin-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

# t.spthy: the all-traces lemma names MisspelledAction, which no rule produces.
# clean.spthy: the same theory with the lemma about RealAction.
# Recorded with tamarin-prover 1.12.0 and Maude 3.5.1 (see the theories above).
LOGS = {
    "clean.parse": """\
[Theory clean] Theory loaded
theory clean

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
by sorry

lemma safety:
  all-traces
  "∀ x #i. (RealAction( x ) @ #i) ⇒ (∃ #j. RealAction( x ) @ #j)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (RealAction( x ) @ #i) ∧ ∀ #j. (RealAction( x ) @ #j) ⇒ ⊥"
*/
by sorry

end
""",
    "clean.wf": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory clean] Theory loaded
[Theory clean] Theory translated
[Theory clean] Derivation checks started
[Theory clean] Derivation checks ended
[Theory clean] Theory closed
theory clean

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
by sorry

lemma safety:
  all-traces
  "∀ x #i. (RealAction( x ) @ #i) ⇒ (∃ #j. RealAction( x ) @ #j)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (RealAction( x ) @ #i) ∧ ∀ #j. (RealAction( x ) @ #j) ⇒ ⊥"
*/
by sorry

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: clean.spthy

  processing time: 0.16s

  exec (exists-trace): analysis incomplete (1 steps)
  safety (all-traces): analysis incomplete (1 steps)

==============================================================================
""",
    "clean.exec": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory clean] Theory loaded
[Theory clean] Theory translated
[Theory clean] Derivation checks started
[Theory clean] Derivation checks ended
[Theory clean] Theory closed
theory clean

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
simplify
SOLVED // trace found

lemma safety:
  all-traces
  "∀ x #i. (RealAction( x ) @ #i) ⇒ (∃ #j. RealAction( x ) @ #j)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (RealAction( x ) @ #i) ∧ ∀ #j. (RealAction( x ) @ #j) ⇒ ⊥"
*/
by sorry

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: clean.spthy

  processing time: 0.17s

  exec (exists-trace): verified (2 steps)
  safety (all-traces): analysis incomplete (1 steps)

==============================================================================
""",
    "clean.prove": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory clean] Theory loaded
[Theory clean] Theory translated
[Theory clean] Derivation checks started
[Theory clean] Derivation checks ended
[Theory clean] Theory closed
theory clean

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
simplify
SOLVED // trace found

lemma safety:
  all-traces
  "∀ x #i. (RealAction( x ) @ #i) ⇒ (∃ #j. RealAction( x ) @ #j)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (RealAction( x ) @ #i) ∧ ∀ #j. (RealAction( x ) @ #j) ⇒ ⊥"
*/
simplify
by contradiction /* from formulas */

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: clean.spthy

  processing time: 0.13s

  exec (exists-trace): verified (2 steps)
  safety (all-traces): verified (2 steps)

==============================================================================
""",
    "t.parse": """\
[Theory t] Theory loaded
theory t

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
by sorry

lemma safety:
  all-traces "∀ x #i. (MisspelledAction( x ) @ #i) ⇒ (⊥)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (MisspelledAction( x ) @ #i)"
*/
by sorry

end
""",
    "t.wf": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory t] Theory loaded
[Theory t] Theory translated
[Theory t] Derivation checks started
[Theory t] Derivation checks ended
[Theory t] Theory closed
theory t

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
by sorry

lemma safety:
  all-traces "∀ x #i. (MisspelledAction( x ) @ #i) ⇒ (⊥)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (MisspelledAction( x ) @ #i)"
*/
by sorry

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: t.spthy

  processing time: 0.11s

  exec (exists-trace): analysis incomplete (1 steps)
  safety (all-traces): analysis incomplete (1 steps)

==============================================================================
""",
    "t.exec": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory t] Theory loaded
[Theory t] Theory translated
[Theory t] Derivation checks started
[Theory t] Derivation checks ended
[Theory t] Theory closed
theory t

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
simplify
SOLVED // trace found

lemma safety:
  all-traces "∀ x #i. (MisspelledAction( x ) @ #i) ⇒ (⊥)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (MisspelledAction( x ) @ #i)"
*/
by sorry

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: t.spthy

  processing time: 0.11s

  exec (exists-trace): verified (2 steps)
  safety (all-traces): analysis incomplete (1 steps)

==============================================================================
""",
    "t.prove": """\
maude tool: 'maude'
 checking version: 3.5.1. OK.
 checking installation: OK.
[Theory t] Theory loaded
[Theory t] Theory translated
[Theory t] Derivation checks started
[Theory t] Derivation checks ended
[Theory t] Theory closed
[Saturating Sources] Step 1 (Max 5)
[Saturating Sources] Done
theory t

begin

// Function signature and definition of the equational theory E

functions: fst/1, pair/2, snd/1
equations: fst(<x.1, x.2>) = x.1, snd(<x.1, x.2>) = x.2

rule (modulo E) Start:
   [ Fr( ~x ) ] --[ RealAction( ~x ) ]-> [ Out( ~x ) ]

  /* has exactly the trivial AC variant */

lemma exec:
  exists-trace "∃ x #i. RealAction( x ) @ #i"
/*
guarded formula characterizing all satisfying traces:
"∃ x #i. (RealAction( x ) @ #i)"
*/
simplify
SOLVED // trace found

lemma safety:
  all-traces "∀ x #i. (MisspelledAction( x ) @ #i) ⇒ (⊥)"
/*
guarded formula characterizing all counter-examples:
"∃ x #i. (MisspelledAction( x ) @ #i)"
*/
simplify
by solve( MisspelledAction( x ) @ #i )

/* All wellformedness checks were successful. */

/*
Generated from:
Tamarin version 1.12.0
Maude version 3.5.1
Git revision: UNKNOWN, branch: UNKNOWN
Compiled at: 2026-03-08 09:49:47.765662 UTC
*/

end

==============================================================================
summary of summaries:

analyzed: t.spthy

  processing time: 0.16s

  exec (exists-trace): verified (2 steps)
  safety (all-traces): verified (2 steps)

==============================================================================
""",
}


STUB = """#!/bin/sh
theory=""
kind=wf
for arg in "$@"; do
  case "$arg" in
  --parse-only) kind=parse ;;
  --prove=*) kind=exec ;;
  --prove) kind=prove ;;
  *.spthy) theory="$arg" ;;
  esac
done
base="$(basename "$theory" .spthy)"
cat "$TAMARIN_LOG_DIR/$base.$kind.log"
"""

FAILURES: list[str] = []


def run(
    mode: str,
    theories: list[str],
    executability: str | None,
    *,
    git: bool = False,
) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        work = root / "work"
        bin_dir = root / "bin"
        logs = root / "logs"
        for path in (work, bin_dir, logs):
            path.mkdir()
        for name, text in LOGS.items():
            (logs / f"{name}.log").write_text(text, encoding="utf-8")
        for path, text in (
            ("tamarin-prover", STUB),
            ("timeout", '#!/bin/sh\nshift\nexec "$@"\n'),
        ):
            (bin_dir / path).write_text(text, encoding="utf-8")
            (bin_dir / path).chmod(stat.S_IRWXU)
        script = work / "tamarin-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for theory in ("t.spthy", "clean.spthy"):
            (work / theory).write_text(
                f"theory {theory[:-6]}\nbegin\nend\n",
                encoding="utf-8",
            )
        if executability is not None:
            (work / "tamarin-executability-lemmas.txt").write_text(
                executability,
                encoding="utf-8",
            )
        if git:
            subprocess.run(["git", "init", "-q"], cwd=work, check=True)
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["TAMARIN_LOG_DIR"] = str(logs)
        for key in list(env):
            if key.startswith("TAMARIN_") and key != "TAMARIN_LOG_DIR":
                del env[key]
        return subprocess.run(
            [BASH, str(script), mode, *theories],
            cwd=work,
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
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    misspelled = "mentions action MisspelledAction, which no rule produces"

    for mode in ("parse", "wellformed"):
        expect(
            f"pass: {mode}",
            run(mode, ["clean.spthy"], None),
            0,
            f"tamarin-check: {mode} mode passed for 1 theory file(s).",
        )
    expect(
        "pass: prove with an executability lemma",
        run("prove", ["clean.spthy"], "clean.spthy exec\n"),
        0,
        "tamarin-check: prove mode passed for 1 theory file(s).",
    )
    expect(
        "pass: prove with a recorded opt-out",
        run("prove", ["clean.spthy"], "clean.spthy -\n"),
        0,
        "no executability lemma by recorded decision",
    )

    # C-11: the opt-out ('-') skipped the action check in prove mode.
    expect(
        "C-11 prove with opt-out still checks actions",
        run("prove", ["t.spthy"], "t.spthy -\n"),
        1,
        misspelled,
    )
    expect(
        "prove with an executability lemma checks actions",
        run("prove", ["t.spthy"], "t.spthy exec\n"),
        1,
        misspelled,
    )
    expect(
        "wellformed checks actions",
        run("wellformed", ["t.spthy"], None),
        1,
        misspelled,
    )
    expect("parse checks actions", run("parse", ["t.spthy"], None), 1, misspelled)

    expect(
        "prove without an executability entry",
        run("prove", ["clean.spthy"], "t.spthy -\n"),
        1,
        "no executability lemma listed",
    )

    # R-L5: duplicate or conflicting entries for one theory.
    conflict = "'-' (no executability lemma) conflicts with the other entries"
    expect(
        "R-L5 opt-out before a lemma",
        run("prove", ["clean.spthy"], "clean.spthy -\nclean.spthy exec\n"),
        1,
        conflict,
    )
    expect(
        "R-L5 opt-out after a lemma",
        run("prove", ["clean.spthy"], "clean.spthy exec\nclean.spthy -\n"),
        1,
        conflict,
    )
    expect(
        "R-L5 lemma listed twice",
        run("prove", ["clean.spthy"], "clean.spthy exec\nclean.spthy exec\n"),
        1,
        "clean.spthy: exec is listed more than once",
    )
    expect(
        "R-L5 entry with a third field",
        run("prove", ["clean.spthy"], "clean.spthy exec other\n"),
        1,
        "is not '<theory> <lemma name>'",
    )
    expect(
        "R-L5 entry without a lemma name",
        run("prove", ["clean.spthy"], "clean.spthy\nclean.spthy -\n"),
        1,
        "is not '<theory> <lemma name>'",
    )

    # Nothing checked.
    expect(
        "no theory in the repository",
        run("wellformed", [], None, git=True),
        1,
        "no .spthy theories found; nothing was checked.",
    )
    expect(
        "not a git work tree",
        run("wellformed", [], None),
        1,
        "git ls-files failed; nothing was checked.",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all tamarin-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

## Linter and Formatter Configuration Policy - TLA+

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-tlaplus-lint` skill; this file states what is required and why.

TLA+ has no linter or formatter in the usual sense. The quality gates for a specification
are the parser and semantic analyser (SANY) and the model checker (TLC).

### Required Tools

1. **SANY** (REQUIRED - Parser and Semantic Analyser)
   - Part of the TLA+ tools (`tla2tools.jar`)
   - Run: `tlasany Spec.tla`, or `java -cp tla2tools.jar tla2sany.SANY Spec.tla`
   - SANY can exit with status 0 after reporting semantic errors. A gate MUST read its
     output, not only its exit status.

2. **TLC** (REQUIRED - Model Checker)
   - Part of the same jar; explores the reachable states of one finite model
   - Run: `tlc -config Model.cfg Spec.tla`, or
     `java -cp tla2tools.jar tlc2.TLC -config Model.cfg Spec.tla`
   - Exits non-zero when an invariant or property is violated. A run that exits 0 is
     complete only when the output contains
     `Model checking completed. No error has been found.`; simulation mode (`-simulate`)
     exits 0 without it.

3. **PlusCal translator** (`pcal`, developer only)
   - Rewrites the `.tla` file that contains the algorithm. It MUST NOT run in a hook or in
     CI. Commit the translation together with the algorithm.

4. **Apalache** (OPTIONAL - Second Checker) - see "When Apalache Is Appropriate".

5. **TLAPS** (OPTIONAL - Proof System) - outside this policy.

No formatter is required. Do NOT hook a tool that rewrites `.tla` files.

### Version Pinning

- Take the TLA+ tools from the dev shell (in nixpkgs the `tlaplus` package provides
  `tlasany`, `tlc` and `pcal`), or from one `tla2tools.jar` release whose location and
  checksum are committed. Never fetch an unpinned "latest" jar in CI.
- Upgrade the tools as a deliberate change and re-run every gate afterwards. The gates
  read tool output, and the output is version-specific.

### Required Gates

| Gate | Command | Where |
| --- | --- | --- |
| Parse and semantic check of every `.tla` file | `./scripts/tlaplus-check.sh parse` | pre-commit hook, CI |
| Model checking of every registered model | `./scripts/tlaplus-check.sh model` | CI or manual; never a hook |

Both gates fail closed:

1. **Nothing to check is a failure.** No `.tla` file, a missing or empty model manifest,
   and a missing tool all fail.
2. **A zero exit status is not a pass by itself.** The parse gate fails when SANY reports
   errors or does not report semantic processing of the module. The model gate fails when
   TLC does not print its completion line.
3. **A timeout is a failure with an unknown result.** TLC runs under a time limit
   (`TLAPLUS_TLC_TIMEOUT_SECONDS`). Do NOT raise the limit silently to get a run green.
4. **Model checking is not a hook.** It can take minutes or hours. The hook runs the parse
   gate only.

### Model Manifest and Assumptions Records

- `tla-models.txt` in the repository root lists every gated model, one
  `<spec.tla> <model.cfg>` pair per line. A model that is not listed is not checked.
- Each listed `<model.cfg>` has a record `<model.cfg>.assumptions.md` next to it. The
  record states, in the user's words:
  - the finite bounds: values assigned to `CONSTANTS`, queue and counter sizes, and every
    exploration restriction (`CONSTRAINT`, `ACTION_CONSTRAINT`, `SYMMETRY`, `VIEW`,
    overridden `INIT` or `NEXT`, disabled deadlock checking)
  - the fairness assumptions in the checked specification and why they hold for the
    modelled system
  - which safety properties (`INVARIANTS`) and liveness properties (`PROPERTIES`) the model
    covers, and which it intentionally does not
- The model gate fails while a record is missing or still contains `TODO(user)`. An agent
  MUST NOT fill a record in from the `.cfg` or the specification; the bounds and their
  justification are the author's statement.

### What a Pass Does and Does Not Show

- A passing parse gate shows that the modules are syntactically and semantically well
  formed. It shows nothing about behaviour.
- A completed TLC run shows that no listed invariant or property is violated in the
  reachable states of that one finite model. It is a bounded check, not a proof: it says
  nothing about larger constants, about states that a `CONSTRAINT` cut off, or about
  behaviours that `SYMMETRY` or `VIEW` merged incorrectly.
- Safety and liveness are separate obligations. A model with only `INVARIANTS` says nothing
  about progress, and a liveness result holds only under the fairness conditions written in
  the specification.
- A result about the specification is not a result about an implementation. Whether the
  code refines the specification is a separate argument.
- A property that passes may be weaker than intended. Whether the invariants and
  properties state the right requirements is decided by review, not by TLC.
- Report results as "checked for the recorded bounds", never as "verified" or "proven".

### Changes That Are Not Fixes

When a gate fails, fix the specification or report the failure. Do NOT make it pass by:

- removing an invariant or property from a `.cfg`, or weakening its definition
- shrinking `CONSTANTS`, or adding a `CONSTRAINT`, `SYMMETRY` or `VIEW`
- adding or strengthening a fairness condition
- disabling deadlock checking
- removing a model from `tla-models.txt`, editing an assumptions record to match, or
  weakening the gate script

Each of these changes what was checked. It is a decision for the specification's author
and MUST be reflected in the assumptions record.

### Specification Conventions

1. One module per file, with the file named after the module. SANY rejects a mismatch.
2. Define a type invariant (conventionally `TypeOK`) and list it under `INVARIANTS` in
   every model.
3. Keep safety properties (state predicates checked as `INVARIANTS`) and liveness
   properties (temporal formulas checked as `PROPERTIES`) in separately named definitions.
4. Write fairness explicitly in the specification formula (`WF_vars(...)`, `SF_vars(...)`).
   A liveness property checked without fairness usually fails by stuttering; one checked
   with unjustified fairness passes for the wrong reason.
5. State assumptions about constants with `ASSUME`. TLC checks them for each model.
6. Use a separate model-checking module (`<Name>MC.tla`) for definitions that exist only to
   make a model finite, so that the specification itself stays unbounded.
7. Comment every operator that carries a design decision. Explain why, not what.

Minimal specification and model that pass both gates:

```tla
---- MODULE Counter ----
EXTENDS Naturals
VARIABLE x
Init == x = 0
Next == x' = (x + 1) % 3
Spec == Init /\ [][Next]_x /\ WF_x(Next)
TypeOK == x \in 0..2
Live == []<>(x = 2)
====
```

```cfg
SPECIFICATION Spec
INVARIANTS TypeOK
PROPERTIES Live
```

### When Apalache Is Appropriate

Apalache is a symbolic, bounded model checker for TLA+. It does not replace TLC in this
policy. Consider it as a second checker when:

- TLC cannot enumerate the state space of the smallest meaningful model, typically
  because of large integer ranges or large sets, and
- the specification is, or can be, annotated with Apalache's type annotations
  (`apalache-mc typecheck` fails on an unannotated specification), and
- a result bounded by execution length is useful: `apalache-mc check --length=<n>` reports
  no error only for executions of up to `<n>` steps.

If a project adopts it, the `--length` bound and the checked invariants belong in the
model's assumptions record, the tool version is pinned like the TLA+ tools, its output
directory (`_apalache-out/`) is ignored by git, and its results are reported with the
same wording as TLC's. Liveness checking stays with TLC unless the project has confirmed
what its Apalache version supports. `/setup-tlaplus-lint` does not set Apalache up.

### CI/CD Integration

- CI runs `./scripts/tlaplus-check.sh parse` and `./scripts/tlaplus-check.sh model` as
  separate steps, using the same tools version as the dev shell.
- The model step's own timeout MUST be longer than `TLAPLUS_TLC_TIMEOUT_SECONDS`, so that
  the script, not the runner, reports the timeout.
- Without CI, the model gate runs only when someone invokes it. Do NOT move it into a
  commit hook to compensate.

### Editor Integration

The TLA+ Toolbox and the TLA+ extension for VS Code are editor conveniences. No gate
depends on either, and a result obtained only in an editor does not count as a gate run.

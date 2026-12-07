## Linter and Formatter Configuration Policy - Lean

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-lean-lint` skill; this file states what is required and why.

This policy covers Lean 4 projects built with Lake. In Lean the compiler is the main
gate: a build elaborates every definition and sends every proof to the kernel, and Lean's
linters report through the same build as warnings.

### Required Tools

1. **Lean toolchain with Lake** (REQUIRED)
   - `lean-toolchain` in the repository root names the toolchain. `elan` reads it and runs
     that version.
   - Build: `lake build`
   - Lint: `lake lint`
   - Queries used by the gates: `lake check-build` (are there default targets),
     `lake check-lint` (is a lint driver or `builtinLint` configured), `lake check-test`
     (is a test driver configured)

2. **A lint surface for `lake lint`** (REQUIRED unless the project records otherwise)
   - `builtinLint = true` in the package configuration runs Lean's built-in linters, or
   - a lint driver: `lintDriver` in the package configuration, or a script or executable
     tagged `@[lint_driver]`. A driver from a dependency is named `<package>/<name>`.
   - Do NOT add a dependency only to obtain a lint driver.

3. **GNU `timeout`** (REQUIRED by the proof acceptance gate)

No formatter is required. Do NOT hook a tool that rewrites `.lean` files, and do NOT run
`lake lint --record-exceptions` (it edits sources to silence warnings) in a hook or CI.

### Toolchain and Dependency Pinning

- Commit `lean-toolchain`. Pin a release (`leanprover/lean4:vX.Y.Z`); a nightly pin is a
  deliberate, recorded exception.
- The Lean that the gates run MUST be the pinned one. `elan` guarantees this; a Lean
  provided directly by a dev shell does not, so the base gate compares the versions.
- Commit `lake-manifest.json`. It pins every dependency to a revision.
- No gate runs `lake update`. Updating dependencies or the toolchain is a deliberate change,
  made by a developer and reviewed like any other.
- Do NOT commit `.lake/`.

### Required Gates

| Gate | Command | Where |
| --- | --- | --- |
| Build with warnings as failures, then lint | `./scripts/lean-lint-check.sh` | pre-commit hook, CI |
| Proof acceptance (opt-in) | `./scripts/lean-proof-gate.sh` | CI or manual; never a hook |
| Independent validation (opt-in) | `lake check`, `lake comparator` | Linux CI or manual |

The base gate fails closed:

1. **Warnings are failures.** The gate runs `lake build --wfail`. Plain `lake build` exits
   0 for a declaration that uses `sorry` and for every linter warning. `--wfail` also fails
   on a warning that Lake replays from its build cache, so a second run on an unchanged
   tree gives the same result.
2. **Nothing to build is a failure.** Without default targets `lake build` builds nothing
   and can exit 0. The gate asks `lake check-build` first.
3. **Missing pins are failures.** No `lean-toolchain`, no `lake-manifest.json`, or a Lean
   version other than the pinned release fails before anything is built.
4. **Lint is run, or its absence is stated.** When `lake check-lint` exits 0 the gate runs
   `lake lint` and fails if it fails. When no lint is configured the gate fails, unless the
   hook entry sets `LEAN_LINT_ALLOW_NO_DRIVER=1`; the gate then says on every run that only
   the build was gated. A gate that silently skips lint is not acceptable.
5. **Suppressions are narrow and explained.** `set_option linter.<name> false in` on one
   declaration, with a comment, is acceptable for a reviewed exception. File-wide or
   package-wide suppression, and `set_option warn.sorry false`, are not a way to make a
   failing build pass.

### Project Configuration

- Declare default targets that cover every library the project ships. A module that no
  default target reaches is never compiled.
- Put shared options in the package or library configuration (`leanOptions`), not in
  individual files. Prefer `autoImplicit = false`.

Minimal `lakefile.toml`:

```toml
name = "example"
defaultTargets = ["Example"]
builtinLint = true

[[lean_lib]]
name = "Example"
```

`builtinLint` needs a recent Lake (present in Lean 4.33.0, absent in 4.27.0). Check
`lake help lint` of the pinned toolchain.

### Proof Acceptance

A green build does not say which theorems exist or what they assume. When a project relies
on specific theorems, the proof acceptance gate makes that explicit:

- `verification/lean-theorems.txt` lists the required theorems as
  `<module> <fully qualified name>`. Each one must exist, be a theorem, and be defined in
  the listed module.
- `verification/lean-axiom-allowlist.txt` lists the axioms a required theorem may depend
  on. The default is Lean's three standard axioms: `propext`, `Classical.choice` and
  `Quot.sound`. Every other entry is the user's explicit decision.
- `sorryAx` is never allowed. A proof that uses `sorry` is not a proof.
- Native evaluation (`native_decide`, `decide +native`, `bv_decide`) is not allowed by
  default. It trusts the Lean compiler and the generated native code in addition to the
  kernel, and it shows up as an axiom of its own.
- The gate reads axioms through `Lean.collectAxioms`, not from `#print axioms` text.
- An empty theorem list, a missing file, a timeout and an audit that does not report every
  listed theorem are failures.

Independent validation re-checks the build output outside the process that produced it.
`lake check` and `lake comparator` (Lean 4.35.0 and later) need Linux and `bubblewrap`;
where they cannot start, that is a failed check, not a pass. `lake comparator` is the only
one of these that compares a theorem's statement with a separately kept challenge file.

### What a Pass Does and Does Not Show

- A passing build shows that the kernel accepted every proof in the default targets, under
  whatever axioms those proofs use. Without the proof acceptance gate, that can include
  custom axioms.
- A passing proof acceptance gate shows that each listed theorem exists and depends only on
  the allowed axioms. A theorem that is not listed gets no such check.
- A checked proof establishes the stated proposition under its stated hypotheses. It says
  nothing about whether the statement is the right one: a theorem can be true and still be
  weaker than the requirement, be about a definition that does not capture the intended
  concept, or hold only because its hypotheses cannot be satisfied.
- A result about a Lean model is not a result about an implementation in another language.
  Whether the model corresponds to the code is a separate argument.
- Passing a gate does not qualify the Lean toolchain, Lake or a checker for any purpose.
- Report results as "accepted by the kernel with axioms ...", and name the theorems.

### Changes That Are Not Fixes

When a build, a proof or a gate fails, fix the proof or report the failure. Do NOT make it
pass by changing:

- the statement of a required theorem, or a definition that the statement refers to
- `verification/lean-theorems.txt` or `verification/lean-axiom-allowlist.txt`
- a comparator challenge file or `comparator.json`
- the gate scripts, their time limits or the `--wfail` flag
- `lean-toolchain` or `lake-manifest.json`

and do NOT add `sorry`, a new `axiom`, or native evaluation to get a proof through. Each
of these changes the specification or the trusted base. Stop, report the failing theorem
with the gate output, and leave the decision to a person who reviews the change.

### CI/CD Integration

- CI runs `./scripts/lean-lint-check.sh` with the toolchain that `lean-toolchain` names,
  from a checkout that includes `lake-manifest.json`.
- A restored build cache is acceptable: `--wfail` fails on replayed warnings.
- `lake test` belongs in CI when `lake check-test` exits 0. It is not part of the hook.
- The opt-in gates run as their own steps with their own time limits. Do NOT move them
  into a commit hook.

### Editor Integration

The Lean language server (`lake serve`, started by the editor extension) shows the same
diagnostics while editing. No gate depends on it, and "no errors in the editor" does not
count as a gate run.

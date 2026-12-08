# Proof Acceptance Gate

Opt-in component of `/setup-lean-lint`. Apply it only when the user asked for
it, for example with `proof_gate=true`. The existing configuration policy and
the protected files rule in the main instructions apply here.

The gate answers one question: are the theorems the project relies on present,
checked by Lean, and free of unreviewed assumptions? The base hook does not
answer it. `lake build --wfail` rejects a visible `sorry` warning, but a source
file can switch that warning off, a theorem can depend on a custom `axiom`
without any diagnostic, and nothing in a build says which theorems must exist.

The gate is NOT a hook. It builds every listed module and runs an audit, and it
can be slow. Run it in CI or by hand.

It needs a `timeout` command (`timeout` or `gtimeout`, for example from GNU
coreutils) and refuses to run without a time limit. Tell the user to install it
if it is missing.

## 1. Create the gate files

Create each missing file from its template. If a file already exists, inspect it
and ask the user before changing it.

| File | Template |
| --- | --- |
| `scripts/lean-proof-gate.sh` (executable) | [lean-proof-gate.sh.template](../assets/lean-proof-gate.sh.template) |
| `scripts/lean-axiom-audit.lean` | [lean-axiom-audit.lean.template](../assets/lean-axiom-audit.lean.template) |
| `verification/lean-theorems.txt` | [lean-theorems.txt.template](../assets/lean-theorems.txt.template) |
| `verification/lean-axiom-allowlist.txt` | [lean-axiom-allowlist.txt.template](../assets/lean-axiom-allowlist.txt.template) |

Check that no Lake library glob picks up `scripts/lean-axiom-audit.lean` as a
project module. If one does, tell the user and place the file elsewhere, then
set `LEAN_PROOF_AUDIT_SCRIPT`.

The audit script matches Lean's `.thmInfo` constructor, and the `typos`
spelling hook reports its first word as a misspelling. Lean 4.27.0 has no
other way to test for a theorem, so the token stays. If the project runs
`typos` (for example the hook of `/setup-local-quality-loop`), propose this
entry for the project's typos configuration (`_typos.toml`, `.typos.toml`, or
`typos.toml`), following the existing configuration policy:

```toml
[default.extend-identifiers]
thmInfo = "thmInfo"
```

It accepts that one identifier and nothing else. Do NOT exclude the file or
the `scripts/` directory from `typos` instead.

## 2. Record the required theorems

Ask the user which theorems the gate must require. Do NOT choose them yourself
and do NOT write new theorems to fill the list.

Add one `<module> <fully qualified theorem name>` line per theorem to
`verification/lean-theorems.txt`. The module is the one that defines the
theorem, written as in an `import` line. Until the user names at least one
theorem, leave the `TODO(user)` line in place; the gate fails on an empty list.

A `private` theorem cannot be listed, because its name is not reachable from
outside its module.

## 3. Review the axiom allow-list with the user

The template allows `propext`, `Classical.choice`, and `Quot.sound`. These are
the axioms of Lean's standard library. Whether each one is acceptable is the
user's decision, so show the list and ask. A constructive development may need
to remove `Classical.choice`.

Native evaluation is not allowed by default. Proofs by `native_decide`,
`decide +native`, or `bv_decide` trust the Lean compiler and the native code it
produces, not only the kernel. How they appear depends on the Lean version:

- Lean 4.29 and later: one axiom per computation, with a `_native` name
  component, such as `Foo.bar._native.native_decide.ax_1_1`.
- Earlier versions: `Lean.ofReduceBool` and `Lean.trustCompiler`. Lean 4.35.0
  removed these two constants.

If required theorems depend on native evaluation, report them to the user. Do
NOT add those axioms to the allow-list on your own. The gate matches allow-list
entries by exact name and prints a notice for every native evaluation axiom the
list accepts.

`sorryAx` is always rejected, and listing it in the allow-list fails the gate.

## 4. What the gate checks

`./scripts/lean-proof-gate.sh` runs these checks in order and stops at the first
failure:

1. `lake build --wfail` for the default targets, then for the modules listed in
   the manifest. `--wfail` makes Lake fail the build when any warning is logged,
   including the warning for a declaration that uses `sorry` and warnings
   replayed from an earlier cached build.
2. `lake env lean --run scripts/lean-axiom-audit.lean`. The audit imports the
   listed modules from the build output and, for each listed name, calls
   `Lean.collectAxioms`. It does not parse `#print axioms` text, whose wording
   and ordering differ between Lean versions.

The gate fails when any of the following holds. A zero exit code alone is never
treated as a pass.

- A build or the audit exits non-zero or exceeds its time limit
  (`LEAN_PROOF_BUILD_TIMEOUT`, default 1800 seconds per build;
  `LEAN_PROOF_AUDIT_TIMEOUT`, default 300 seconds).
- The build logs any warning.
- The manifest or the allow-list is missing, the manifest is empty, or a line
  is malformed.
- A listed name is not found, is not a theorem (for example a definition or an
  axiom), or is defined in a module other than the listed one.
- A listed theorem depends on `sorryAx` or on an axiom outside the allow-list.
- The audit output does not end with the expected result line, or reports a
  different number of accepted theorems than the manifest lists.
- `lake` or a `timeout` command is not available.

Optional environment variables:

- `LEAN_PROOF_MANIFEST` - path of the theorem manifest
- `LEAN_PROOF_AXIOM_ALLOWLIST` - path of the axiom allow-list
- `LEAN_PROOF_AUDIT_SCRIPT` - path of the audit script

Limits to tell the user:

- `--wfail` applies to the whole build. A warning logged while building or
  replaying a dependency also fails the gate. If that happens, report the
  dependency and the warning. Do NOT drop `--wfail`.
- `--wfail` also fails on warnings unrelated to proofs, such as unused
  variables or deprecations.
- A source file can silence the `sorry` warning with an option
  (`set_option warn.sorry false`). The axiom audit still rejects `sorryAx` for
  every listed theorem, but a theorem that is not listed gets no such check.
- The audit loads the project's `.olean` files and trusts them. It detects
  honest mistakes and omissions. It is not a defense against code that
  deliberately manipulates the environment;
  [independent-validation.md](independent-validation.md) covers that case.
- The gate and the audit script were run against Lean 4.27.0, 4.33.0, and
  4.36.0 on macOS, and against Lean 4.36.0 on Linux. If the audit script fails
  to compile after a toolchain change, the gate fails. Report that instead of
  bypassing the audit.

## 5. Wire the gate into CI

The gate command is `./scripts/lean-proof-gate.sh`. It runs as the
`Lean Proof Gate` job of the `CI - Lean` workflow that the `ci` component
creates or merges; see "CI workflow" in the main instructions.

- Without the `ci` component, if the project already has a CI workflow,
  propose a separate job or step for this command and ask the user before
  changing the workflow.
- Without the `ci` component and without CI, tell the user the command, that
  it must run outside hooks, and that `components=ci` creates the workflow.
  Do NOT create a workflow file outside the `ci` component.
- Ask the user for realistic time limits. Do NOT raise them silently to get a
  run green; a timeout is a failed check. The job timeout must be longer than
  two builds of `LEAN_PROOF_BUILD_TIMEOUT` plus `LEAN_PROOF_AUDIT_TIMEOUT`.

## 6. Validate

Run `./scripts/lean-proof-gate.sh`, or tell the user to run it. If it fails,
follow the protected files rule in the main instructions.

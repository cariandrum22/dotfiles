# Setup Lean Lint

Add Lean quality checks for a Lake project. This skill standardizes on
`lake build` plus `lake lint` when the project exposes a Lake lint driver. Keep
the formatting surface project-specific and check-only.

The skill also offers an opt-in proof acceptance gate for CI or manual runs
(step 4). The gate is separate from the `lean-lint` hook. Set it up only when
the user asks for it, for example with `proof_gate=true`.

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

## Prerequisites

- The project must have `lean-toolchain`.
- The project must have `lakefile.lean` or `lakefile.toml`.
- `lake` must be available in the environment.
- For Nix Flake projects: ensure the Lean toolchain is available from the dev
  shell or via an existing `elan`-managed workflow.
- For non-Nix projects: tell the user to install the Lean toolchain with their
  existing workflow. Do NOT run installation commands automatically.
- The proof acceptance gate also needs a `timeout` command (`timeout` or
  `gtimeout`, for example from GNU coreutils). The gate refuses to run without a
  time limit. Tell the user to install it if it is missing.

## Steps

### 1. Determine hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: follow Path A (Nix `git-hooks.nix`).
- If no: follow Path B (pre-commit local hooks).

Do NOT apply both paths.

---

### Path A: Nix git-hooks.nix

#### A-1. Add hooks to `flake.nix`

Add the hook from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
if it already exists.

Hook added:

- `lean-lint` - runs the shared Lean quality script

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hook from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate if it already exists.

Hook added:

- `lean-lint` - runs the shared Lean quality script

### 2. Create `scripts/lean-lint-check.sh`

If `scripts/lean-lint-check.sh` does not exist, create it from
[lean-lint-check.sh.template](assets/lean-lint-check.sh.template) and make it
executable.

If the script already exists, inspect it and ask the user before changing it.
Merge missing Lean quality checks without replacing project-specific Lake or
lint-driver logic unless approved.

The script:

- runs `lake build`
- runs `lake lint` when a project lint driver is configured
- skips lint with a clear message when no Lake lint driver is configured
- supports `LEAN_LINT_REQUIRE_DRIVER=1` to fail if lint is unavailable

### 3. Inspect the project's strictness surface

Inspect `lakefile.lean` or `lakefile.toml`.

- If the project centralizes shared `leanOptions`, prefer `autoImplicit = false`
  or the equivalent project-wide option there instead of scattering
  file-local exceptions.
- Preserve any existing `lintDriver`, `builtinLint?`, or custom `lean_exe`
  linters. Do NOT replace a stronger repository-specific lint surface.
- If the project already exposes a checked formatter command, keep it under a
  separate stable hook name such as `lean-format`.

### 4. Optional: proof acceptance gate

Skip this step unless the user asked for the proof acceptance gate.

The gate answers one question: are the theorems the project relies on present,
checked by Lean, and free of unreviewed assumptions? A zero exit code from
`lake build` does not answer it. A proof that uses `sorry` only logs a warning,
and a theorem can depend on a custom `axiom` without any diagnostic.

The gate is NOT a hook. It rebuilds with warnings as failures and can be slow.
Run it in CI or by hand.

#### 4-1. Create the gate files

Create each missing file from its template. If a file already exists, inspect it
and ask the user before changing it.

| File | Template |
| --- | --- |
| `scripts/lean-proof-gate.sh` (executable) | [lean-proof-gate.sh.template](assets/lean-proof-gate.sh.template) |
| `scripts/lean-axiom-audit.lean` | [lean-axiom-audit.lean.template](assets/lean-axiom-audit.lean.template) |
| `verification/lean-theorems.txt` | [lean-theorems.txt.template](assets/lean-theorems.txt.template) |
| `verification/lean-axiom-allowlist.txt` | [lean-axiom-allowlist.txt.template](assets/lean-axiom-allowlist.txt.template) |

Check that no Lake library glob picks up `scripts/lean-axiom-audit.lean` as a
project module. If one does, tell the user and place the file elsewhere, then
set `LEAN_PROOF_AUDIT_SCRIPT`.

#### 4-2. Record the required theorems

Ask the user which theorems the gate must require. Do NOT choose them yourself
and do NOT write new theorems to fill the list.

Add one `<module> <fully qualified theorem name>` line per theorem to
`verification/lean-theorems.txt`. The module is the one that defines the
theorem, written as in an `import` line. Until the user names at least one
theorem, leave the `TODO(user)` line in place; the gate fails on an empty list.

A `private` theorem cannot be listed, because its name is not reachable from
outside its module.

#### 4-3. Review the axiom allow-list with the user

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

#### 4-4. What the gate checks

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
- A source file can silence the `sorry` warning with an option. The axiom audit
  still rejects `sorryAx` for every listed theorem, but a theorem that is not
  listed gets no such check.
- The audit loads the project's `.olean` files and trusts them. It detects
  honest mistakes and omissions. It is not a defense against code that
  deliberately manipulates the environment; step 5 covers that case.
- The audit script was checked against Lean 4.27.0, 4.33.0, and 4.36.0. If it
  fails to compile after a toolchain change, the gate fails. Report that
  instead of bypassing the audit.

#### 4-5. Wire the gate into CI

The gate command is `./scripts/lean-proof-gate.sh`.

- If the project already has a CI workflow, propose a separate job or step for
  this command and ask the user before changing the workflow.
- If the project has no CI, tell the user the command and that it must run
  outside hooks. Do NOT invent a workflow file.
- Ask the user for realistic time limits. Do NOT raise them silently to get a
  run green; a timeout is a failed check.

### 5. Optional: independent proof validation

Skip this step unless the user asked for it. It is separate from the gate
script. The user chooses the recipe; do NOT choose one for them and do NOT add
one to CI without approval. Read `lake help check` and `lake help comparator`
from the project's own toolchain before proposing commands, because these
commands are recent and their options may change.

The recipes below are ordered from weakest to strongest.

**Kernel replay of the build output.** Recent Lean toolchains ship
`leanchecker` (present in 4.33.0 and 4.36.0; the earlier external tool is named
`lean4checker`). After `lake build`, run:

```sh
lake env leanchecker TODO(user)  # module names to replay
```

It replays the stored declarations of those modules through the kernel. It
trusts that the `.olean` files are structurally well formed, and it accepts
axioms, including `sorryAx`, so it does not replace the axiom audit.

**`lake check` (Lean 4.35.0 and later).** It builds the default targets inside
a sandbox, exports them, replays the export through the kernel, and fails on
any axiom other than the standard ones. `lake check --paranoid` also runs the
other checkers bundled with the toolchain (`leanchecker-paranoid`, `lean4lean`,
`nanoda`, `con-leche`, `con-ron`).

- It needs Linux with `bubblewrap` (`bwrap`) and a committed
  `lake-manifest.json`. On other systems it exits with status 2 without
  checking anything. That is a failed check, not a pass.
- It exits 0 only when every selected checker accepts the project and only
  permitted axioms are used; 1 on rejection; 2 when it could not start.
- It takes no theorem list and no statement to compare against. It shows that
  what was built is accepted by the kernel. It does NOT show that a theorem
  states what a trusted party intended, so it does not replace the comparator
  recipe below.
- Do NOT pass `--inadvisably-no-sandbox` to make it run.

**`lake comparator` (Lean 4.35.0 and later).** It judges a solution module
against a trusted challenge module: every named theorem must have exactly the
challenge's statement, use only the permitted axioms, and be accepted by the
kernel. The challenge is a Lean file with the theorem statements whose proofs
are `sorry`. It has the same Linux and `bubblewrap` requirements and the same
exit codes as `lake check`. The reference manual recommends `--paranoid`
whenever a proof may be adversarial.

The configuration is `comparator.json` in the project root:

```json
{
  "challenge_module": "TODO(user)",
  "solution_module": "TODO(user)",
  "theorem_names": ["TODO(user)"],
  "permitted_axioms": ["TODO(user)"]
}
```

All four keys are required and `permitted_axioms` has no default. The user
supplies every value and decides who owns the challenge file and where it is
kept. Do NOT derive the challenge file from the solution; a challenge copied
from the code under test compares the code with itself.

Tell the user which of these commands you could not run in the current
environment. Do NOT report a recipe as passing unless it ran and exited 0.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `lake build`
2. `./scripts/lean-lint-check.sh`
3. `./scripts/lean-proof-gate.sh` (only when step 4 was applied)

If lint fails, fix the code or project lint configuration. Do NOT weaken the
built-in linter scope globally just to get the hook green.

If the proof gate fails, follow the protected files rule below.

## Protected Files

When the proof gate or a proof fails, fix the proof or report the failure. Do
NOT make the gate pass by changing any of the following:

- the statement of a listed theorem
- a definition that a listed theorem's statement refers to
- `verification/lean-theorems.txt`
- `verification/lean-axiom-allowlist.txt`
- a comparator challenge file or `comparator.json`
- the gate scripts, their time limits, or the `--wfail` flag

A change to any of these is a change to the specification, not a fix. Stop,
report the failing theorem with the gate output, and leave the decision to a
person who reviews the change. The same applies to adding `sorry`, a new
`axiom`, or native evaluation to get a proof through.

## Important Notes

- Do NOT invent an auto-format hook that rewrites files during commit.
- Keep formatting editor- or project-command driven unless the repository
  already has a checked formatter surface.
- Lake does not provide a universal `--clippy` or `--lint-all` flag. Preserve
  any project-specific lint driver and run `lake lint` through that driver.
- Set `LEAN_LINT_REQUIRE_DRIVER=1` only when the repository requires a configured
  lint driver before commits or CI may pass.
- A proof that passes the gate establishes the stated proposition under its
  stated assumptions and the accepted axioms. It says nothing about whether the
  statement is the right one to prove, and nothing about whether the Lean model
  corresponds to any implementation.
- Passing the gate does not qualify the Lean toolchain, Lake, or the checkers
  for any purpose. Tool qualification is a separate activity.

# Setup Lean Lint

Add Lean 4 quality gates to a Lake project. This skill implements the Lean
linter policy rule (`linter-policy-lean.md`).

| Component | Gate | Runs in | Details |
| --- | --- | --- | --- |
| Base (always) | `lake build --wfail`, then `lake lint` | hook and CI | this file |
| Proof acceptance gate (opt-in) | required theorems, axiom audit | CI or manual | [proof-gate.md](references/proof-gate.md) |
| Independent validation (opt-in) | `leanchecker`, `lake check`, `lake comparator` | Linux CI or manual | [independent-validation.md](references/independent-validation.md) |
| `ci` (opt-in) | `.github/workflows/ci-lean.yml` (`CI - Lean`) with the jobs `Lean Lint`, `Lean Proof Gate`, `Lean Independent Validation`, and `Rust Extraction`, each only when its gate is set up | GitHub Actions | step 6 below |

Apply an opt-in component only when the user asks for it, for example with
`proof_gate=true` or `components=ci`. `components=` accepts only `ci`; report
any other name and ask. Every check is check-only: no gate edits sources,
runs `lake update`, or changes `lean-toolchain`.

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

- The project must have `lean-toolchain`, and `lakefile.lean` or
  `lakefile.toml` with at least one default target (`lake check-build` exits
  0).
- `lake-manifest.json` must exist and be committed. If it is missing, tell the
  user to run `lake update` once and commit the file. Do NOT run it for them
  when dependencies are involved: it can move every dependency to a new
  revision.
- `lake` must be available in the environment.
- For Nix Flake projects: ensure the Lean toolchain is available from the dev
  shell or via an existing `elan`-managed workflow, and that it is the version
  `lean-toolchain` names. `elan` selects that version by itself; a Lean
  provided directly by the dev shell does not.
- For non-Nix projects: tell the user to install the Lean toolchain with their
  existing workflow. Do NOT run installation commands automatically.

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

- `lean-lint` - runs the base check script

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hook from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate if it already exists.

Hook added:

- `lean-lint` - runs the base check script

### 2. Create `scripts/lean-lint-check.sh`

If `scripts/lean-lint-check.sh` does not exist, create it from
[lean-lint-check.sh.template](assets/lean-lint-check.sh.template) and make it
executable.

If the script already exists, inspect it and ask the user before changing it.
Merge missing Lean quality checks without replacing project-specific Lake or
lint-driver logic unless approved.

The script fails closed. It fails when:

- `lake`, `lean-toolchain`, or `lake-manifest.json` is missing, or
  `lean-toolchain` is empty
- `lake --version` fails or prints no Lean version
- `lean-toolchain` pins a release (`X.Y.Z` or `X.Y.Z-rcN`, with or without a
  leading `v`) and `lake` runs a different Lean version; other pins, such as
  nightlies, are printed but not compared
- `lake check-build` reports no default targets; `lake build` would then build
  nothing and can still exit 0
- `lake build --wfail` fails; `--wfail` turns every logged warning into a
  failure, including `declaration uses sorry`, linter warnings, and warnings
  that Lake replays from an earlier cached build
- `lake check-lint` reports that lint is configured and `lake lint` fails
- lint is not configured and the decision in step 3 was not recorded

### 3. Decide the lint surface

Run `lake check-lint`. It exits 0 when the root package declares a lint driver
or sets `builtinLint`, and 1 otherwise. Do NOT search the output of `lake lint`
for a message instead; the wording changes between Lake versions.

If it exits 0, keep what the project has. Preserve any existing `lintDriver`,
`@[lint_driver]` script or executable, `lintDriverArgs`, and `builtinLint`
setting. Do NOT replace a stronger repository-specific lint surface.

If it exits 1, the hook fails until the user chooses the lint driver. This is
the user's decision, not a default: ask it as an explicit question, even when
one option looks obvious, and do NOT set `builtinLint` or a `lintDriver`
before the user answers. Ask:

> `lake check-lint` reports no lint driver. Which lint surface should
> `lake lint` run: (a) Lean's built-in linters (`builtinLint = true`),
> (b) the `runLinter` driver of a dependency the project already requires
> (Batteries, or Mathlib, which brings Batteries), or (c) no lint, recorded
> with `LEAN_LINT_ALLOW_NO_DRIVER=1`?

Name the options that apply to this project: (b) only when Batteries or
Mathlib is already in `lake-manifest.json`, and (a) only when the toolchain
supports it. Until the user answers, leave the gate failing and list the
question as an open item. Each answer changes the Lake configuration or the
hook entry and follows the existing configuration policy.

- **Built-in linters.** Set `builtinLint = true` in the package configuration.
  `lake lint` then runs Lean's built-in linters over the default targets.
  Check that `lake help lint` of the project's toolchain mentions
  `builtinLint`; Lean 4.27.0 does not have it, 4.33.0 and 4.36.0 do.
  There are two kinds, and the output names only one of them:
  - Text linters (such as unused variables) run while Lake builds the
    targets with the linter options in effect. A warning of one is printed
    and makes `lake lint` exit nonzero. A clean run prints nothing for them.
  - Environment linters inspect the elaborated declarations after the
    build. None is enabled by default; a `linter.*` option (in
    `leanOptions`, a `set_option`, or `lake lint --linters`) enables one.
    `-- No environment linters were run for <module>.` means that none was
    enabled, not that lint was skipped: the text linters still ran.

  Tell the user which linters this choice runs, and that environment
  linters need a recorded choice of `linter.*` options, which is theirs.
- **A lint driver the project already depends on.** A package can name a
  driver from a dependency as `lintDriver = "<package>/<name>"`. A project
  that already requires Batteries (directly or through Mathlib) can use its
  `runLinter` executable this way, for example
  `lintDriver = "batteries/runLinter"`; confirm the name in that
  dependency's Lake configuration. It runs the environment linters of
  Batteries (and of Mathlib, when imported), which are stricter than the
  built-in ones. Do NOT add a dependency only to obtain a lint driver.
- **No lint, by recorded decision.** Prefix the hook entry with
  `env LEAN_LINT_ALLOW_NO_DRIVER=1`. The script then states on every run that
  lint was not run and that only the build is gated.

`lake check-lint` only checks that a driver is named. A driver name that does
not resolve makes `lake lint` fail, which fails the hook.

### 4. Inspect the project's strictness surface

Inspect `lakefile.lean` or `lakefile.toml`.

- If the project centralizes shared `leanOptions`, prefer `autoImplicit = false`
  or the equivalent project-wide option there instead of scattering
  file-local exceptions.
- Report every `set_option` that disables a linter or `warn.sorry`, with file
  and line. `--wfail` cannot see a warning that a source file switched off.
- If the project already exposes a checked formatter command, keep it under a
  separate stable hook name such as `lean-format`.
- If `lake check-test` exits 0, the project has a test driver. Tell the user
  that `lake test` belongs in CI; this skill does not add it to the hook.

### 5. Optional components

Apply these only on request, each from its reference:

- Proof acceptance gate: [references/proof-gate.md](references/proof-gate.md)
- Independent validation:
  [references/independent-validation.md](references/independent-validation.md)

### 6. CI workflow (component `ci`)

The gates run in CI as jobs of the `CI - Lean` workflow. Find the target
first: a workflow named `CI - Lean`, else `.github/workflows/ci-lean.yml`,
else another workflow that already runs one of the Lean gate scripts.

- **A target exists.** Inspect it and propose, as a change plan, the jobs of
  [ci-lean.yml.template](assets/ci/ci-lean.yml.template) that it lacks for
  the gates that are set up. Ask before changing it, keep its project-specific
  triggers, runners, and steps, and report job names that differ from the
  ones below when a quality profile requires them. A later run, for example
  after `/setup-rust-extraction` added `scripts/extraction-check.sh`, proposes
  the missing job the same way.
- **No target, `ci` selected.** Create `.github/workflows/ci-lean.yml` from
  the template. Replace `__DEFAULT_BRANCH__` with the default branch
  (`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`;
  ask if it cannot be determined). Keep only these jobs:
  - `Lean Lint`: always.
  - `Lean Proof Gate`: when the proof acceptance gate is set up.
  - `Lean Independent Validation`: when the user chose a recipe. Replace
    `__LEAN_VALIDATION_COMMAND__` with it, and ask about the user-namespace
    step for GitHub's `ubuntu-24.04` runners as
    [independent-validation.md](references/independent-validation.md)
    describes. Leave that step commented out until the user approves it.
  - `Rust Extraction`: when `scripts/extraction-check.sh` exists.
- **No target, `ci` not selected.** Tell the user the gate commands, that
  they currently run only in hooks or by hand, and that `components=ci`
  creates the workflow. Do NOT create a workflow file outside the `ci`
  component.

The template runs every job in the Nix dev shell, which must provide `lake`
for the release that `lean-toolchain` names (for example through `elan`) and
`timeout`. Without a flake, replace `nix develop -c` and the Nix steps with
the project's Lean installation, and keep the workflow name, job names,
permissions, and timeouts. Each job has its own timeout, longer than the time
limits of its script, so that the script reports a timeout. Keep every
`uses:` pinned to a full commit SHA with the version in a comment, and keep
`permissions: contents: read`.

### 7. Validate

Run `./scripts/lean-lint-check.sh`, or tell the user to run it. Run it a second
time as well: the second run uses the build cache and must give the same
result.

If the build or lint fails, fix the code or the project lint configuration. Do
NOT drop `--wfail`, add `set_option` lines that silence a warning, or narrow
the linter scope to get the hook green. If a warning comes from a dependency,
report the dependency and the warning.

## Protected Files

When a gate or a proof fails, fix the proof or report the failure. Do NOT make
a gate pass by changing any of the following:

- the statement of a theorem listed in `verification/lean-theorems.txt`
- a definition that a listed theorem's statement refers to
- `verification/lean-theorems.txt`
- `verification/lean-axiom-allowlist.txt`
- a comparator challenge file or `comparator.json`
- the gate scripts, their time limits, or the `--wfail` flag
- `lean-toolchain` or `lake-manifest.json`

A change to any of these is a change to the specification or to the trusted
toolchain, not a fix. Stop, report the failing theorem with the gate output,
and leave the decision to a person who reviews the change. The same applies to
adding `sorry`, a new `axiom`, or native evaluation to get a proof through;
`sorryAx` is never an acceptable dependency.

## Important Notes

- Do NOT invent an auto-format hook that rewrites files during commit. Keep
  formatting editor- or project-command driven unless the repository already
  has a checked formatter surface.
- `lake lint --record-exceptions` edits source files to silence warnings. Do
  NOT run it from a hook or CI.
- Lake does not provide a universal `--clippy` or `--lint-all` flag. The lint
  surface is the project's driver or `builtinLint`, run through `lake lint`.
- The hook builds only the default targets. A module that no default target
  reaches is not compiled, so nothing in it is checked.
- The base script was run against Lean 4.36.0 on Linux and macOS and against
  Lean 4.27.0 on macOS. With Lean 4.27.0 a plain `lake build` without default
  targets exits 0 and prints no warning, which is why the script asks
  `lake check-build` first.
- A passing build shows that Lean's kernel accepted every proof in the default
  targets under whatever axioms they use. It says nothing about whether a
  statement is the right one to prove, and nothing about whether the Lean
  model corresponds to any implementation.
- Passing a gate does not qualify the Lean toolchain, Lake, or the checkers
  for any purpose. Tool qualification is a separate activity.

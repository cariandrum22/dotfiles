# Setup Rust Lint

Add check-only Rust gates to a Cargo project: `cargo fmt` in check mode and a
strict `cargo clippy` whose lint levels live in `[workspace.lints]` of the root
`Cargo.toml`, on a pinned toolchain. This is the `base` component and is always
set up. It implements the Rust linter policy rule (`linter-policy-rust.md`).

On request the skill also sets up opt-in components: a `cargo-deny` dependency
policy, a `no_std` build check for core crates, a crate dependency-direction
check, guidance on dynamic analysis, and the `CI - Rust` workflow. Every gate
is check-only and fails closed.

Passing these gates is not a proof of any property of the code, and it does not
qualify a toolchain. Each gate detects one named class of defect and nothing
more.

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

- The project must have a root `Cargo.toml`.
- The active Rust toolchain must provide `cargo`, `rustfmt`, and `clippy`.
- `python3` 3.15 or newer where hooks and CI run, for the lint inheritance
  and crate dependency checks. The scripts refuse to run on an older Python.
  The CI template installs it with `actions/setup-python`. In a Nix Flake
  project the hooks call `${pkgs.python315}/bin/python3` directly, so a
  commit made outside the dev shell does not pick up an older `python3`.
- `Cargo.lock` must be committed. Every gate passes `--locked`, so a missing or
  outdated lock file fails the gate instead of being rewritten by it. If the
  project ignores `Cargo.lock`, report it and ask before changing that.
- For Nix Flake projects: `git-hooks.nix` must be integrated in `flake.nix`,
  and the Rust toolchain in `devShells.default.packages` must expose the
  `rustfmt` and `clippy` components. If the hooks wiring is missing, tell the
  user to run `/setup-local-quality-loop components=git-hooks` first. If the
  flake has no Rust toolchain yet, the standard pattern is `rust-overlay`
  reading `rust-toolchain.toml`; see "Rust toolchain in a Nix flake" in
  [base.md](references/base.md).
- For non-Nix projects: `pre-commit` must be installed, or the user handles
  hook integration manually. If components are missing, tell the user to run
  `rustup toolchain install` in the repository after `rust-toolchain.toml`
  exists.
- Each reference lists the extra prerequisites of its component. Check only
  the ones the user selected.
- Do NOT run installation commands automatically. Tell the user which commands
  to run. Never run `rustup default` or change the user's global toolchain.

## Components

| Component | Sets up | Gate | Procedure |
| --- | --- | --- | --- |
| `base` (always) | pinned toolchain, `[workspace.lints]`, `clippy.toml`, hooks `workspace-lints-check`, `cargo-fmt-check`, `cargo-clippy-strict` | `./scripts/workspace-lints-check.py`, `./scripts/cargo-fmt-check.sh`, `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings` | [base.md](references/base.md) |
| `deny` | `deny.toml`: advisories, yanked crates, duplicate versions, wildcards, licenses, sources | `cargo deny --locked check` | [deny.md](references/deny.md) |
| `no-std` | `no-std-crates.txt`, `scripts/no-std-check.sh`: bare-metal target build of the listed core crates | `./scripts/no-std-check.sh` | [no-std.md](references/no-std.md) |
| `crate-deps` | `crate-deps.toml`, `scripts/crate-deps-check.py`: allow-list of declared dependencies per workspace crate | `./scripts/crate-deps-check.py` | [crate-deps.md](references/crate-deps.md) |
| `dynamic-analysis` | guidance only (Miri, Loom, `proptest`, `cargo-fuzz`); no files | none | [dynamic-analysis.md](references/dynamic-analysis.md) |
| `ci` | `.github/workflows/ci-rust.yml` (`CI - Rust`, job `Rust Lint`) when no workflow runs these gates; otherwise a proposed merge | the base and selected component gates, in the Nix dev shell | [ci.md](references/ci.md) |

Templates live in `assets/<component>/`. CI wiring for all components is in
[ci.md](references/ci.md).

## Steps

### 1. Determine the hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: use Path A (Nix `git-hooks.nix`) wherever a reference offers two
  paths.
- If no: use Path B (pre-commit local hooks).

Do NOT apply both paths.

### 2. Set up the `base` component

Follow [base.md](references/base.md). In short:

1. Pin the toolchain to an exact release.
2. Put the lint levels into `[workspace.lints]` of the root `Cargo.toml` and
   add `lints.workspace = true` to every member. This is the only place for
   lint levels; hook and CI commands carry no lint flags except `-D warnings`.
3. Create `clippy.toml`, `scripts/workspace-lints-check.py`, and
   `scripts/cargo-fmt-check.sh` from the templates.
4. Add the three hooks.

If the repository still passes lint levels on the command line (for example
`-W clippy::pedantic -D clippy::unwrap_used`), follow "Migrating from
command-line lint flags" in [base.md](references/base.md).

### 3. Select the optional components

The components other than `base` are opt-in. Do NOT add all of them by default.

If the user passed `components=...`, use that list. Accept only the names in
the table above; if a name is unknown, report it and ask. Otherwise inspect the
repository, tell the user which components look applicable and why, and ask
which ones to set up. Set up only the components the user confirms.

| Component | Looks applicable when |
| --- | --- |
| `deny` | the project has dependencies from outside the workspace, or `deny.toml` already exists. The policy rule requires it for such projects |
| `no-std` | the workspace declares one or more crates as a dependency-free or pure core, or a library crate carries `#![no_std]` |
| `crate-deps` | the workspace has several member crates with an intended layering |
| `dynamic-analysis` | the code has `unsafe` blocks, custom synchronization, parsers of untrusted input, or properties over large input spaces |
| `ci` | the repository is hosted on GitHub and no workflow runs the Rust gates yet, or a quality profile asks for `CI - Rust` |

Which crates count as the core, which dependencies each crate may have, and
which licenses are accepted are the user's decisions. Do NOT infer them and
write them into a manifest without confirmation.

If `deny` is not selected, tell the user that duplicate dependency versions,
wildcard requirements, and security advisories are then checked by no gate.

### 4. Set up each selected component

Follow the reference of each selected component from the table above. For
`dynamic-analysis`, report which tools fit the code and why; do NOT add hooks,
dependencies, test files, fuzz targets, or CI jobs unless the user asks for a
specific tool.

### 5. Wire the gates into CI

Follow [ci.md](references/ci.md). The base gates run in hooks and in CI. The
`deny`, `no-std`, and `crate-deps` gates run in CI and, on request, at the
`pre-push` stage; do NOT add them at the `pre-commit` stage.

With the `ci` component, create `.github/workflows/ci-rust.yml` from
[ci-rust.yml.template](assets/ci/ci-rust.yml.template) when no workflow runs
these gates, and propose a merge when one does. Without it, do NOT create a
workflow file.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/workspace-lints-check.py`
2. `./scripts/cargo-fmt-check.sh`
3. `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings`

For the selected components, also run:

- `deny`: `cargo deny --locked check`
- `no-std`: `./scripts/no-std-check.sh`
- `crate-deps`: `./scripts/crate-deps-check.py`

A gate that fails because a `TODO(user)` marker or an empty manifest is still
in place is pending user input. Report it as such; do NOT fill the placeholder
yourself.

If the formatting check reports drift, tell the user to run `cargo fmt --all`
manually and review the diff.

If Clippy reports violations, keep the lint levels intact and fix the code. Do
NOT add `#[allow]` attributes broadly just to make the gate pass. Where one
finding is accepted, use `#[expect(<lint>, reason = "...")]` on the smallest
item and ask the user for the reason.

## Important Notes

- Keep hooks and CI check-only. Do NOT add `cargo fmt` without `--check`,
  `cargo clippy --fix`, or `cargo fix` to hooks or CI.
- Lint levels have one home: `[workspace.lints]`. Do NOT add lint-level flags
  to hook or CI commands, crate-level `#![deny(...)]` or `#![warn(...)]`
  attributes, or `RUSTFLAGS`. The only flag the gate adds is `-D warnings`.
- Do NOT remove `lints.workspace = true` from a member, and do NOT lower a
  level in `[workspace.lints]`, to get the gate green. Both are the user's
  decision.
- A new toolchain release adds Clippy lints, and `-D warnings` turns them into
  errors. Raise the pinned version in `rust-toolchain.toml` in its own change
  and fix the new findings there.
- If a workspace is too large for one Clippy job, split the CI surface by
  package, but keep the same command and flags everywhere.
- Passing these gates is not a proof of any property and does not qualify a
  toolchain. Report each result as what the gate checked, not as a guarantee
  about the code.
- Do NOT weaken a gate to make it pass: no blanket `ignore` entries in
  `deny.toml`, no `skip` entries without a reason, no crates removed from
  `no-std-crates.txt`, and no widened allow-lists in `crate-deps.toml` without
  the user's decision.
- The formatting gate covers the workspace members and their path
  dependencies; the Clippy gate covers the workspace members only. A crate
  listed under `[workspace] exclude` that no member depends on, and a `.rs`
  file that no `mod` declaration reaches, are checked by neither. Report such
  crates and files to the user instead of assuming they are covered.

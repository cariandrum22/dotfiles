# Setup Rust Lint

Add `cargo fmt` and strict `cargo clippy` checks for a Cargo project. This
skill standardizes on the community formatter and a strict Clippy gate with
check-only hooks.

On request it also sets up opt-in components: a `cargo-deny` dependency policy,
a `no_std` build check for core crates, a crate dependency-direction check, and
guidance on dynamic analysis. Every gate is check-only and fails closed.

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
- For Nix Flake projects: ensure the chosen Rust toolchain in
  `devShells.default.packages` exposes the `rustfmt` and `clippy` components.
- For non-Nix projects: if the components are missing, tell the user to run
  `rustup component add rustfmt clippy`. Do NOT run it automatically.

The optional components have their own requirements. Check only the ones the
user selected in step 3. Tell the user the installation command for anything
missing. Do NOT run installation commands automatically.

- `deny`: `cargo-deny`. Upstream install command:
  `cargo install --locked cargo-deny`. In Nix dev shells the package is
  `cargo-deny`. The `deny.toml` template was checked against cargo-deny 0.22.2;
  confirm the installed version with `cargo deny --version`.
- `no-std`: a target without `std` installed for the active toolchain. The
  default is `thumbv7em-none-eabi`
  (`rustup target add thumbv7em-none-eabi`). For Nix toolchains, add the target
  to the toolchain definition the project already uses.
- `crate-deps`: `python3` 3.11 or newer (the script uses `tomllib`).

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

Add the hooks from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
hooks that already exist.

Hooks added:

- `cargo-fmt-check` - runs `cargo fmt --all -- --check`
- `cargo-clippy-strict` - runs strict `cargo clippy` checks across the whole
  workspace

#### A-2. Ensure the Rust toolchain is in the dev shell

Verify the project's dev shell provides `cargo`, `rustfmt`, and `clippy`. If
the toolchain is already managed via overlays or `fenix`, preserve the existing
pattern and only fill gaps.

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hooks from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate hooks that already exist.

Hooks added:

- `cargo-fmt-check` - runs `cargo fmt --all -- --check`
- `cargo-clippy-strict` - runs the strict Clippy gate for the workspace

### 2. Preserve existing Clippy configuration

If `clippy.toml` or `.clippy.toml` already exists, preserve it.

Do NOT create a Clippy config file by default. Keep the baseline strictness
explicit in hooks and CI so the policy remains visible and portable across
toolchain managers.

### 3. Select the optional components

The `cargo fmt` and Clippy hooks above are always set up. The components below
are opt-in. Do NOT add all of them by default.

If the user passed `components=...`, use that list. Otherwise inspect the
repository, tell the user which components look applicable and why, and ask
which ones to set up. Set up only the components the user confirms.

| Component | Looks applicable when | Step |
| --- | --- | --- |
| `deny` | the project has external dependencies, or `deny.toml` already exists | 4 |
| `no-std` | the workspace declares one or more crates as a dependency-free or pure core, or a library crate carries `#![no_std]` | 5 |
| `crate-deps` | the workspace has several member crates with an intended layering | 6 |
| `dynamic-analysis` | the code has `unsafe` blocks, custom synchronization, parsers of untrusted input, or properties over large input spaces | 7 |

Which crates count as the core, and which dependencies each crate may have, are
the user's decisions. Do NOT infer them from crate names and write them into a
manifest without confirmation.

Skip steps 4 to 8 for components that were not selected.

### 4. Dependency policy with `cargo-deny` (component `deny`)

If `deny.toml` does not exist, create it from
[deny.toml.template](assets/deny.toml.template).

If `deny.toml` (or `.cargo/deny.toml`) already exists, inspect it and ask the
user before changing it. Merge missing settings without replacing
project-specific exceptions, skips, or license decisions unless approved.

The template sets:

- `[advisories]`: yanked crates fail; unmaintained and unsound advisories apply
  to the whole dependency graph. Vulnerability advisories always fail.
- `[bans]`: duplicate versions of a crate fail (`multiple-versions = "deny"`)
  and wildcard version requirements fail (`wildcards = "deny"`). Path
  dependencies without a version are accepted only between unpublished
  workspace crates (`allow-wildcard-paths = true`).
- `[licenses]`: `allow = []` with a `TODO(user)` marker. cargo-deny denies every
  license that is not listed, so the gate fails until the list is filled in.
- `[sources]`: only the crates.io registry is allowed; unknown registries and
  git sources fail.

Ask the user for the accepted SPDX license identifiers and write exactly the
list they give. Do NOT choose a license policy for them, and do NOT copy the
licenses currently found in the dependency graph into `allow` just to get the
gate green. Report that the gate fails until the user has replaced the
`TODO(user)` marker.

If the project depends on another registry or on git repositories, ask the user
which ones are accepted and add them to `allow-registry` or `allow-git`.

The gate command is `cargo deny check`. It runs the advisories, bans, licenses,
and sources checks and exits non-zero when any of them reports an error. It
fetches the advisory database, so it needs network access.

Before creating or merging the file, compare the key names with the cargo-deny
documentation for the installed version
(<https://embarkstudios.github.io/cargo-deny/checks/cfg.html>). The schema has
changed across versions: `vulnerability`, `notice`, and `severity-threshold` in
`[advisories]` and `deny`, `copyleft`, `unlicensed`, `allow-osi-fsf-free`, and
`default` in `[licenses]` were removed and are now reported as errors. Do NOT
add them. If an existing file uses them, report it and propose the migration.

If the project already runs `cargo audit`, keep it unless the user asks to
remove it.

### 5. Core crate `no_std` build check (component `no-std`)

This check builds the crates the project declares as its dependency-free core
for a target that has no `std`.

Declaring `#![no_std]` and building for the host is not enough. `#![no_std]`
only stops that one crate from linking `std` implicitly. The host target still
provides `std`, so a dependency that uses `std` compiles and links without any
error, and the core crate depends on `std` transitively. On a target without
`std`, such a dependency fails to compile.

1. Ask the user which workspace crates are the core. Use the package names from
   `Cargo.toml`.
2. If `no-std-crates.txt` does not exist, create it from
   [no-std-crates.txt.template](assets/no-std-crates.txt.template) and add one
   line per crate the user named. Extra `cargo build` arguments may follow the
   name, such as `--no-default-features` when `std` support sits behind a
   default feature. If the file exists, inspect it and ask before changing it.
3. If `scripts/no-std-check.sh` does not exist, create it from
   [no-std-check.sh.template](assets/no-std-check.sh.template) and make it
   executable. If it exists, inspect it and ask before changing it.

The script runs `cargo build --package <crate> --target <target>` for each
listed crate. The target defaults to `thumbv7em-none-eabi`; set `NO_STD_TARGET`
to use another target without `std`, and `NO_STD_CRATES_FILE` to use another
list path.

The check fails when any of the following holds:

- `no-std-crates.txt` is missing or lists no crates.
- The target is unknown to `rustc` or not installed for the active toolchain.
- The target ships `std`, because the build could then not detect anything.
- A listed crate is not a workspace package, or its build fails.

State the scope of this check to the user in plain terms:

- `#![no_std]` and `#![forbid(unsafe_code)]` do not by themselves establish
  that a crate is pure. A `no_std` crate can still allocate, keep global state,
  read clocks or random sources through its dependencies, and call foreign
  functions. `forbid(unsafe_code)` covers only the crate that declares it, not
  its dependencies.
- The check detects one class of accidental dependency: a normal dependency
  that needs `std` for the built feature set. It detects nothing more. Build
  scripts and proc macros run on the host and are not covered, and features
  that are not enabled in the build are not covered.

If a listed crate fails, report the dependency that pulled in `std`. Do NOT
remove the crate from the list, and do NOT switch to a target that ships `std`,
to get the check green.

### 6. Crate dependency-direction check (component `crate-deps`)

This check reads `cargo metadata --format-version 1 --no-deps` and fails when a
workspace crate declares a dependency outside its allow-list.

1. Show the user the current dependencies of each workspace crate and ask for
   the intended allow-list per crate, for example a core crate that is allowed
   nothing and a ports crate that is allowed only the core.
2. If `crate-deps.toml` does not exist, create it from
   [crate-deps.toml.template](assets/crate-deps.toml.template) and add one
   `[crates.<package name>]` table per crate, as the user stated. If the file
   exists, inspect it and ask before changing it.
3. If `scripts/crate-deps-check.py` does not exist, create it from
   [crate-deps-check.py.template](assets/crate-deps-check.py.template) and make
   it executable. If it exists, inspect it and ask before changing it.

Manifest keys per crate:

| Key | Meaning |
| --- | --- |
| `workspace` | workspace crates this crate may depend on (required) |
| `external` | crates from outside the workspace it may depend on (required) |
| `dev_workspace` | extra workspace crates allowed as dev-dependencies |
| `dev_external` | extra external crates allowed as dev-dependencies |

Use `[]` to allow nothing and `["*"]` to allow any crate of that kind. Names
are package names, not renamed aliases.

How dependencies are treated:

- Normal and build dependencies are always checked, including optional and
  target-specific ones.
- Dev-dependencies are NOT checked unless the crate's entry has `dev_workspace`
  or `dev_external`. They are not part of the built crate, and test-only crates
  are commonly wanted in a core crate. When either key is present, each
  dev-dependency must be in the normal list or the matching dev list.
- Only declared (direct) dependencies are checked. Transitive dependencies of
  external crates are out of scope; use the `deny` component for those.

The check fails when any of the following holds:

- `crate-deps.toml` is missing, is not valid TOML, has no `[crates.<name>]`
  table, lacks `version = 1`, or has unknown keys or wrong value types.
- A crate listed in the manifest is not a workspace member.
- An allow-list names a workspace crate that does not exist.
- A workspace crate has no entry, unless the manifest sets
  `unlisted_crates = "allow"`. Ask the user before setting it.
- `cargo metadata` fails.
- A checked dependency is not in the allow-list.

If the check reports a violation, report the crate and the dependency. Do NOT
widen the allow-list or add `"*"` to get the check green; changing the
allow-list is the user's decision.

### 7. Dynamic-analysis guidance (component `dynamic-analysis`)

Read [dynamic-analysis.md](references/dynamic-analysis.md). It covers Miri
(`cargo miri test`), Loom, property tests (`proptest`), and `cargo-fuzz`, with
what a passing run of each does and does not show.

Report to the user which of these tools fit the code, with the file or module
that motivates each one. Do NOT add hooks for them, and do NOT add
dependencies, test files, fuzz targets, or CI jobs unless the user asks for a
specific tool.

### 8. Wire the selected gates into CI

`cargo deny check`, the `no_std` build, and the dependency-direction check run
in CI by default, not in commit hooks. They need network access or a full
build, which is too slow for every commit.

- If the project already has a CI workflow, propose adding the steps for the
  selected components from
  [ci-steps.yml.template](assets/ci-steps.yml.template) and ask the user before
  changing the workflow. Make sure the job's toolchain setup installs the
  `no_std` target and `cargo-deny` when those steps are added.
- If the project has no CI, tell the user the commands and that these gates
  currently run only when invoked manually. Do NOT invent a workflow file.

If the user also wants these gates before each push, add only the selected
hooks at the `pre-push` stage:

- Path A: [pre-push-hooks.nix.template](assets/pre-push-hooks.nix.template),
  which needs the `mkHookWithStages` helper from `/setup-local-quality-loop components=git-hooks`.
- Path B: [pre-push-hooks.yaml.template](assets/pre-push-hooks.yaml.template).
  Tell the user to run `pre-commit install --hook-type pre-push`.

Do NOT add these gates at the `pre-commit` stage.

### 9. Validate

Run the following commands, or tell the user to run them:

1. `cargo fmt --all -- --check`
2. `cargo clippy --workspace --all-targets --all-features -- -D warnings -W clippy::pedantic -W clippy::cargo -D clippy::unwrap_used -D clippy::expect_used -D clippy::panic -D clippy::todo -D clippy::unimplemented`

For the selected components, also run:

- `deny`: `cargo deny check`
- `no-std`: `./scripts/no-std-check.sh`
- `crate-deps`: `./scripts/crate-deps-check.py`

A gate that fails because a `TODO(user)` marker or an empty manifest is still
in place is pending user input. Report it as such; do NOT fill the placeholder
yourself.

If `cargo fmt` reports formatting drift, tell the user to run `cargo fmt --all`
manually and review the diff.

If Clippy reports violations, keep the lint levels intact and fix the code. Do
NOT add `#[allow]` attributes broadly just to make the hook pass.

## Important Notes

- Keep hooks and CI check-only. Do NOT add `cargo fmt` without `--check` or
  `cargo clippy --fix` to hooks.
- Prefer hook- or CI-level lint flags over crate-level `#![deny(...)]` changes
  unless the repository explicitly wants source-local lint policy.
- If a workspace is too large for one Clippy job, split the CI surface by
  package or domain, but keep the same lint-level set everywhere.
- Passing these gates is not a proof of any property and does not qualify a
  toolchain. Report each result as what the gate checked, not as a guarantee
  about the code.
- Do NOT weaken a gate to make it pass: no blanket `ignore` entries in
  `deny.toml`, no `skip` entries without a reason, no crates removed from
  `no-std-crates.txt`, and no widened allow-lists in `crate-deps.toml` without
  the user's decision.
- `deny.toml` exceptions (`ignore`, `skip`, `exceptions`) carry a reason. Ask
  the user for the reason instead of writing one for them.
- The `no_std` script reads the toolchain's target library directory to confirm
  the target has no `std`. Projects that build their own sysroot with
  `-Zbuild-std` need an adapted script; tell the user instead of removing the
  guard.
- The dependency-direction check compares declared dependencies by package
  name. It does not inspect source code, so it does not detect a layering
  violation made through an allowed crate.

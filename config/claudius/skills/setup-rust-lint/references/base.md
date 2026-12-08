# Base: toolchain pin, lint levels, formatting and Clippy gates

The `base` component of `/setup-rust-lint`. It is always set up. Templates are
in `assets/base/`.

## What it sets up

| File | Purpose |
| --- | --- |
| `rust-toolchain.toml` | exact toolchain release with `rustfmt` and `clippy` |
| root `Cargo.toml` | `[workspace.lints]`, the only place for lint levels |
| each member `Cargo.toml` | `[lints]` with `workspace = true` |
| `clippy.toml` | exempts test code from the panic-path lints |
| `scripts/workspace-lints-check.py` | fails when a member does not inherit the workspace lints |
| `scripts/cargo-fmt-check.sh` | `cargo fmt --all -- --check`, failing also on ignored rustfmt options |
| hooks | `workspace-lints-check`, `cargo-fmt-check`, `cargo-clippy-strict` |

## Steps

### 1. Pin the toolchain

A floating channel such as `stable` changes the lint set under the project.
Each release adds Clippy lints that are enabled by default, and the gate turns
every warning into an error, so an unpinned project starts failing without a
code change.

- Non-Nix projects: if `rust-toolchain.toml` (or the legacy `rust-toolchain`
  file) does not exist, create `rust-toolchain.toml` from
  [rust-toolchain.toml.template](../assets/base/rust-toolchain.toml.template).
  Replace `{{RUST_VERSION}}` with an exact `major.minor.patch` release. Propose
  the version that `rustc --version` prints for the toolchain the project
  builds with today, and ask the user to confirm it. If the file exists with a
  floating channel (`stable`, `beta`, `nightly` without a date), report it and
  propose the exact release; ask before changing it.
- Nix Flake projects: the flake pins the toolchain. Do NOT add a second pin
  unless the flake already reads `rust-toolchain.toml`. Check that the pinned
  toolchain is an exact release and has the `rustfmt` and `clippy` components;
  if the toolchain is managed through an overlay or `fenix`, keep that pattern
  and only fill gaps. If the flake provides no Rust toolchain yet, propose
  the pattern below.

`rustup toolchain install`, run without arguments in the repository, installs
the release, components, and targets the file names. Tell the user to run it;
do NOT run it yourself.

#### Rust toolchain in a Nix flake

The standard pattern is the `rust-overlay` flake input reading
`rust-toolchain.toml`. The file stays the only pin, for developers with
rustup, for CI, and for the dev shell, and it carries the components and the
targets, including a bare-metal target for the `no-std` component. The
`cargo` and `rustc` packages of nixpkgs have one release per nixpkgs revision
and no extra targets, so they cannot pin a release and a `no_std` target
together.

Create `rust-toolchain.toml` as for a non-Nix project, then propose these
additions to `flake.nix`:

```nix
inputs.rust-overlay = {
  url = "github:oxalica/rust-overlay";
  inputs.nixpkgs.follows = "nixpkgs";
};

# In the per-system let block. Add `rust-overlay` to the outputs arguments.
pkgs = import nixpkgs {
  inherit system;
  overlays = [ rust-overlay.overlays.default ];
};
# rust-toolchain.toml is the only pin of the Rust toolchain.
rustToolchain = pkgs.rust-bin.fromRustupToolchainFile ./rust-toolchain.toml;

# In devShells.default.packages:
rustToolchain
```

- The flake reads only files that git tracks; `rust-toolchain.toml` must be
  added before `nix develop` sees it.
- `flake.lock` pins the overlay revision, which bounds the releases it
  knows. A release newer than the locked overlay fails evaluation; the user
  then runs `nix flake update rust-overlay` and commits the lock file. Do NOT
  update the lock yourself.
- `channel` must be an exact release; the overlay also accepts a dated
  nightly such as `nightly-2026-01-15`.
- Hooks and CI then take `cargo`, `rustfmt`, and `clippy` from the dev shell.
  The `rustup toolchain install` step of
  [ci-steps.yml.template](../assets/base/ci-steps.yml.template) is not used.

### 2. Put the lint levels into `[workspace.lints]`

Merge the tables from
[workspace-lints.toml.template](../assets/base/workspace-lints.toml.template)
into the root `Cargo.toml`. A single-package project uses the same
`[workspace.lints]` tables in its only `Cargo.toml`; Cargo accepts them without
a `members` list.

If `[workspace.lints]`, `[lints]`, or crate-level lint attributes already
exist, show the user the difference and ask before changing levels. Keep
stricter existing levels. Keep existing `allow` entries only when the user
confirms each one.

Then add to the `Cargo.toml` of every workspace member:

```toml
[lints]
workspace = true
```

Notes on the table:

- Lint groups carry `priority = -1`. Without it a group and a single lint have
  the same priority, the single lint cannot override the group, and Clippy
  reports `clippy::lint_groups_priority` as an error.
- Levels are `warn` for the groups and `deny` for the panic-path lints. `warn`
  keeps editors and plain `cargo clippy` usable during work; the gate adds
  `-D warnings`, which makes every warning an error, including warnings from
  `rustc` itself.
- `clippy::nursery` is not enabled. Its lints are still under development and
  change between releases. Do NOT add the `clippy::restriction` group as a
  whole either; pick single lints from it, as the template does.
- `multiple_crate_versions` and `wildcard_dependencies` are set to `allow`
  because the `deny` component owns both findings. Inside a workspace,
  `wildcard_dependencies` also inspects only the first package that
  `cargo metadata` lists, so it misses wildcard requirements in other members.
- `unsafe_code = "forbid"` reports the use of `unsafe` in the workspace
  crates, and an `#[allow(unsafe_code)]` further down is a compile error
  instead of an exception. If a member needs `unsafe`, ask the user and use
  `unsafe_code = "deny"` instead, with
  `#[expect(unsafe_code, reason = "...")]` on each item that needs it and
  `#![forbid(unsafe_code)]` at the top of the crates that must stay free of
  it. With `deny`, also add `unsafe_op_in_unsafe_fn = "deny"` when the
  workspace is on an edition before 2024; from edition 2024 that lint warns by
  default and the gate already makes it an error.
- This lint says nothing about dependencies, the standard library, or foreign
  code, and it does not make a crate pure. Do NOT report a crate as safe or
  pure because the lint passes.
- A member cannot combine `workspace = true` with its own lint entries; Cargo
  rejects that manifest. A lint that should differ for one crate is handled
  with `#[expect(...)]` in that crate's source, or by changing the workspace
  level.
- Custom `cfg` names fail the gate as `unexpected_cfgs` unless they are
  declared. Declare them in the workspace table, because a member cannot add
  its own entry. For a project with Kani harnesses that is
  `unexpected_cfgs = { level = "warn", check-cfg = ['cfg(kani)'] }` under
  `[workspace.lints.rust]`.

### 3. Create `clippy.toml`

If neither `clippy.toml` nor `.clippy.toml` exists, create `clippy.toml` in the
workspace root from
[clippy.toml.template](../assets/base/clippy.toml.template). If one exists,
keep it and propose adding the three keys.

The file sets `allow-unwrap-in-tests`, `allow-expect-in-tests`, and
`allow-panic-in-tests`. They exempt `#[test]` functions and `#[cfg(test)]`
modules from `unwrap_used`, `expect_used`, and `panic`. Helper functions in
`tests/*.rs` that are not `#[test]` functions stay under the lints.

Do NOT put lint levels or an `msrv` key into this file. Clippy reads the
minimum supported Rust version from `rust-version` in `Cargo.toml`. An unknown
key in `clippy.toml` is a Clippy error, so the gate fails on a misspelled key.

### 4. Leave rustfmt on its defaults

Do NOT create `rustfmt.toml` by default. The default style is the community
style, and `cargo fmt` takes the edition from `Cargo.toml`.

If `rustfmt.toml` or `.rustfmt.toml` exists, keep it, but check it: on a
stable toolchain rustfmt ignores unstable options (for example
`imports_granularity` and `group_imports`) and unknown options. It prints a
`Warning:` line and still exits 0. `scripts/cargo-fmt-check.sh` turns that
warning into a failure. Report such options to the user and propose removing
them; `rustfmt --help=config` lists the options the installed release accepts.

### 5. Create the check scripts

Create both scripts from the templates and make them executable. If a script
already exists, inspect it and ask before changing it.

- `scripts/workspace-lints-check.py` from
  [workspace-lints-check.py.template](../assets/base/workspace-lints-check.py.template).
  It reads `cargo metadata --format-version 1 --no-deps` and fails when the
  root manifest has no `[workspace.lints.clippy]` table, when a workspace
  member lacks `lints.workspace = true` (no `[lints]` table, an empty one, or
  one with its own entries), when `cargo metadata` fails, and when a manifest
  cannot be parsed.
- `scripts/cargo-fmt-check.sh` from
  [cargo-fmt-check.sh.template](../assets/base/cargo-fmt-check.sh.template).
  It runs `cargo fmt --all -- --check` and fails on formatting drift, on any
  rustfmt error, and on a rustfmt configuration warning.

Why the first script is needed: a member without `lints.workspace = true` is
compiled with the default lint levels, and the Clippy gate exits 0 for it.
Recent Cargo releases print a `missing_lints_inheritance` warning for such a
member, but the warning does not change the exit status, older releases do not
print it, and an empty `[lints]` table silences it.

### 6. Add the hooks

- Path A: add the hooks from
  [hooks.nix.template](../assets/base/hooks.nix.template) to the
  `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.
- Path B: add the hooks from
  [pre-commit-hooks.yaml.template](../assets/base/pre-commit-hooks.yaml.template)
  to the `repos` list of `.pre-commit-config.yaml`. Create the file if it does
  not exist.

Do NOT duplicate hooks that already exist.

| Hook id | Command |
| --- | --- |
| `workspace-lints-check` | `./scripts/workspace-lints-check.py` |
| `cargo-fmt-check` | `./scripts/cargo-fmt-check.sh` |
| `cargo-clippy-strict` | `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings` |

## Feature sets

`--all-features` checks one feature set. It has two limits:

- If the workspace has mutually exclusive features, `--all-features` does not
  compile. Do NOT drop the flag silently. Ask the user for the supported
  feature sets and run the Clippy gate once per set, for example
  `--no-default-features --features <set>`, in hooks and CI alike.
- A combination that is not built is not checked. A feature that only compiles
  together with another one passes the gate.

`cargo-hack` covers the second limit. It is optional and is not installed by
this skill. Tell the user the commands when the workspace has more than a few
features:

- `cargo hack check --workspace --each-feature --locked` builds each feature
  alone, plus the no-default and all-features sets. Add
  `--exclude-all-features` when features are mutually exclusive.
- `cargo hack check --workspace --feature-powerset --locked` builds every
  combination. `--mutually-exclusive-features a,b` leaves out combinations
  that contain both, and `--depth <n>` bounds the combination size.

The powerset grows exponentially, so it belongs in CI, not in a hook.

## Minimum supported Rust version

If the project declares `rust-version`, Clippy uses it:
`clippy::incompatible_msrv` reports standard-library items that are newer than
the declared version. It does not check language features or the versions that
dependencies need. A declared `rust-version` that is lower than the pinned
toolchain is only checked by building with that release; [ci.md](ci.md) has
the step. Do NOT add or change `rust-version` without the user's decision.

## Migrating from command-line lint flags

Earlier setups passed the lint levels in the hook and CI commands:

```text
cargo clippy --workspace --all-targets --all-features -- -D warnings \
  -W clippy::pedantic -W clippy::cargo -D clippy::unwrap_used \
  -D clippy::expect_used -D clippy::panic -D clippy::todo \
  -D clippy::unimplemented
```

Those levels applied only where that exact command ran; editors and plain
`cargo clippy` used the defaults. To migrate, present this plan and ask:

1. Add `[workspace.lints]` and `lints.workspace = true` as in step 2.
2. Replace the hook and CI commands with
   `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings`.
   Remove every other `-W`, `-D`, and `-A` flag from them.
3. Replace the `cargo fmt --all -- --check` hook entry with
   `./scripts/cargo-fmt-check.sh` and add the `workspace-lints-check` hook. The
   hook ids `cargo-fmt-check` and `cargo-clippy-strict` stay the same.
4. Add `rust-toolchain.toml` and `clippy.toml`, and commit `Cargo.lock`.

Tell the user what changes in behavior:

- `unwrap`, `expect`, and `panic!` are accepted inside `#[test]` functions and
  `#[cfg(test)]` modules. The old flags rejected them there.
- `clippy::multiple_crate_versions` and `clippy::wildcard_dependencies` are no
  longer reported by Clippy. The `deny` component reports both.
- `unsafe_code` is now a workspace lint; the old flags did not set it.
- `--locked` makes the gate fail when `Cargo.lock` is missing or does not
  match `Cargo.toml`.

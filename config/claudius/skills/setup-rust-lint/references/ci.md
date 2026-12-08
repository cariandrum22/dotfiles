# CI and pre-push wiring

Shared by all components of `/setup-rust-lint`. The template is
[ci-steps.yml.template](../assets/base/ci-steps.yml.template).

## CI baseline

Every step is check-only, uses `--locked`, and runs on the pinned toolchain.

| Step | Command | Fails on |
| --- | --- | --- |
| toolchain | `rustup toolchain install` | the pinned release, a component, or a target cannot be installed |
| Python | `actions/setup-python` with `python-version: "3.15"` | Python 3.15 cannot be installed |
| lint inheritance | `./scripts/workspace-lints-check.py` | a member that does not inherit `[workspace.lints]` |
| format | `./scripts/cargo-fmt-check.sh` | formatting drift, ignored rustfmt options |
| lint | `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings` | any Clippy or compiler warning |
| docs | `RUSTDOCFLAGS="-D warnings" cargo doc --workspace --all-features --no-deps --locked` | rustdoc warnings such as broken intra-doc links |
| tests | `cargo test --workspace --all-features --locked` | failing unit, integration, and doc tests |

Then one step per selected component: `cargo deny --locked check`,
`./scripts/no-std-check.sh`, `./scripts/crate-deps-check.py`.

Notes:

- The only action of the template is `actions/setup-python`, pinned to a full
  commit SHA, for the Python scripts (they need 3.15 or newer). Drop it when
  the job runs in a Nix dev shell that provides Python 3.15. If the project's
  workflow uses an action to install Rust, keep it pinned to a full commit SHA
  and make sure it installs the release from `rust-toolchain.toml`, not a
  floating channel.
- `rustup toolchain install` without arguments needs rustup 1.28 or newer. Do
  not rely on rustup installing the toolchain on first use; current rustup
  releases warn that this behavior is deprecated.
- `cargo test` is run without `--all-targets` on purpose: with that flag Cargo
  skips doc tests.
- `cargo doc` without `RUSTDOCFLAGS="-D warnings"` exits 0 on rustdoc warnings.
- A passing `cargo test` step says nothing when the workspace has no tests.
  Report that to the user; do NOT write tests as part of this setup.
- When the workspace has mutually exclusive features, replace `--all-features`
  with the supported feature sets in every step; see "Feature sets" in
  [base.md](base.md).

## Steps

- If the project already has a CI workflow, propose adding the base steps and
  the steps for the selected components, and ask the user before changing the
  workflow. Do NOT duplicate steps that already run the same command. Make
  sure the job provides `cargo-deny`, the `no_std` target, and Python 3.15 or
  newer when the matching steps are added.
- If the project has no CI, tell the user the commands and that the component
  gates currently run only when invoked manually. Do NOT invent a workflow
  file.

## Minimum supported Rust version

Add this step only when the project declares a `rust-version` that is lower
than the pinned toolchain. Use the declared version in place of `<msrv>`:

```yaml
- name: Build with the declared rust-version
  run: |
    rustup toolchain install <msrv> --profile minimal
    cargo +<msrv> check --workspace --all-features --locked
```

Without this step the declared version is not checked: the pinned toolchain
accepts newer language features without a warning.

## Pre-push hooks for the component gates

`cargo deny --locked check`, the `no_std` build, and the dependency-direction
check need network access or a full build, so they are not commit hooks. If the
user also wants them before each push, add only the selected hooks at the
`pre-push` stage, from `assets/<component>/`:

- Path A: `pre-push-hooks.nix.template`, which needs the `mkHookWithStages`
  helper from `/setup-local-quality-loop components=git-hooks`.
- Path B: `pre-push-hooks.yaml.template`. Tell the user to run
  `pre-commit install --hook-type pre-push`.

Do NOT add these gates at the `pre-commit` stage. The base hooks have no
`stages` entry, so with pre-commit they also run before a push once the
`pre-push` hook type is installed.

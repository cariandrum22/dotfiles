# CI and pre-push wiring

Shared by all components of `/setup-rust-lint`. Two templates:

- [ci-rust.yml.template](../assets/ci/ci-rust.yml.template): the whole
  `CI - Rust` workflow for a Nix flake project, created by the `ci`
  component.
- [ci-steps.yml.template](../assets/base/ci-steps.yml.template): the steps
  alone, without Nix, for merging into a job that installs the toolchain
  itself. Its steps are indented for the `steps:` list of a job.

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

Find the target first: a workflow named `CI - Rust`, else
`.github/workflows/ci-rust.yml`, else another workflow that already runs
`cargo clippy` or `./scripts/cargo-fmt-check.sh`.

- **A target exists.** Inspect it and propose adding the base steps and the
  steps for the selected components as a change plan; ask the user before
  changing the workflow. Do NOT duplicate steps that already run the same
  command. Make sure the job provides `cargo-deny`, the `no_std` target, and
  Python 3.15 or newer when the matching steps are added. Keep the
  project's triggers, runner, and job names, but report a job name other
  than `Rust Lint` when a quality profile requires that name.
- **No target, `ci` component selected.** Create
  `.github/workflows/ci-rust.yml` from
  [ci-rust.yml.template](../assets/ci/ci-rust.yml.template). Replace
  `__DEFAULT_BRANCH__` with the default branch
  (`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`; ask
  if it cannot be determined). Drop the steps of the components that are not
  set up. The template runs every step in the Nix dev shell, so the shell
  must provide the toolchain of `rust-toolchain.toml`, Python 3.15 or newer,
  and `cargo-deny` when `deny` is set up. Without a flake, replace
  `nix develop -c` and the Nix steps with the toolchain and Python steps of
  [ci-steps.yml.template](../assets/base/ci-steps.yml.template), and keep the
  workflow name, job name, permissions, and timeout.
- **No target, `ci` not selected.** Tell the user the commands, that the
  gates currently run only when invoked manually, and that
  `components=ci` creates the workflow. Do NOT create a workflow file
  outside the `ci` component.

The workflow template provides the name `CI - Rust` and the job `Rust Lint`
(a required-check name, unique across workflows), `permissions:
contents: read`, a job timeout, a per-ref `concurrency` group, a checkout with
`persist-credentials: false`, and actions pinned to full commit SHAs with the
version in a comment. Keep every `uses:` pinned; to change a version, resolve
the tag to its commit and update the comment in the same change. Do not write
a SHA from memory.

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

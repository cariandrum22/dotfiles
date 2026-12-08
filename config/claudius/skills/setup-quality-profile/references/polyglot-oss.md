# Polyglot OSS Quality Profile

Use this profile for a repository that mixes one or more general-purpose
language or model surfaces such as Rust, Haskell, Lean, Python, Ruby, Go,
PureScript, C, SQL, TypeScript, TLA+, and Tamarin without clearly fitting
the existing Rails-monorepo or OpenTofu-infra archetypes.

## Commit Scope Taxonomy

Keep the scope taxonomy small and durable.

Shared baseline scopes:

- `ci`
- `config`
- `deps`
- `docs`
- `nix`
- `release`
- `scripts`
- `security`
- `tests`
- `tooling`

Add durable repository domains only when they represent clear ownership
surfaces, for example:

- `api`
- `cli`
- `compiler`
- `core`
- `crates`
- `packages`
- `parser`
- `proofs`
- `runtime`
- `sdk`
- `web`

Do NOT default to language names as commit scopes unless the repository really
uses language-segmented top-level ownership such as `rust/`, `python/`, or
`lean/`.

## Workflow Naming

Preferred workflow display names:

- `CI - Lint` for repo-wide policy and low-cost validation
- `CI - Rust`
- `CI - Haskell`
- `CI - Lean`
- `CI - Python`
- `CI - Ruby`
- `CI - Go`
- `CI - PureScript`
- `CI - C`
- `CI - SQL`
- `CI - TypeScript`
- `CI - Kani`
- `CI - TLA+`
- `CI - Tamarin`
- `Deploy - <Target>`
- `Release - <Target>`

Avoid generic names such as `CI`, `Checks`, `Build`, or `Deploy`.

## Job Naming

Prefer stable human-readable job `name:` fields for checks that may become
required:

- `Lint`
- `Rust Lint`
- `Haskell Lint`
- `Lean Lint`
- `Python Lint`
- `Ruby Lint`
- `Go Lint`
- `PureScript Lint`
- `C Lint`
- `SQL Lint`
- `TypeScript Lint`
- `Kani Verify`
- `TLA+ Model Check`
- `Tamarin Prove`

Keep the display name stable even if the underlying command changes.

## Step Naming

Use `Verb + target` naming. Add path qualifiers when there are multiple app or
package surfaces.

Good examples:

- `Install Rust dependencies`
- `Run Haskell format checks`
- `Run Lean builtin lint`
- `Run Python type checks`
- `Install web dependencies (packages/web)`
- `Lint PR title`

Avoid generic steps such as `Setup`, `Run script`, or `Checks`.

## Local Hook Naming

Preferred hook names:

- `rust-lint`
- `haskell-lint`
- `lean-lint`
- `python-lint`
- `ruby-lint`
- `ts-lint`
- `ts-typecheck`
- `commitlint`
- `commitlint-pre-push`

Component skills may still install lower-level tool hooks when they are clearer
and already established, for example `cargo-fmt-check`,
`cargo-clippy-strict`, `ruff-check`, `ruff-format-check`, `mypy-check`,
`go-format-check`, `golangci-lint-run`, `purs-tidy-check`,
`purescript-strict-check`, `clang-format-check`, `clang-tidy-check`,
`sqlfluff-lint`, `kani-manifest`, `tlaplus-parse`, `tamarin-wellformed`, and
`tsc-noEmit`. Use the language-level names above for aggregate wrapper hooks or
branch-protection-facing check names; do not rename existing component hook IDs
solely for profile aesthetics.

Use stronger domain-oriented hook names only when the repository already has a
clear surface contract that is better than language-level naming.

## Linter Policy

### Rust

The Rust baseline should include:

- `./scripts/cargo-fmt-check.sh` (runs `cargo fmt --all -- --check`)
- `cargo clippy --workspace --all-targets --all-features --locked`
- `-D warnings`
- `clippy::pedantic`
- `clippy::cargo`
- explicit denials for `unwrap`, `expect`, `panic`, `todo`, and `unimplemented`

### Haskell

The Haskell baseline should include:

- `./scripts/haskell-format-check.sh` (Ormolu, check-only)
- `hlint .`
- `./scripts/haskell-strict-check.sh`: the warning set lives in `cabal.project`
  or `stack.yaml`, the gate adds `-Werror`, and it builds tests and benchmarks
  into its own build directory

### Lean

The Lean baseline should include:

- `./scripts/lean-lint-check.sh`, which runs `lake build --wfail`, then
  `lake lint` (a lint driver or `builtinLint`; absence is a recorded opt-out)
- preservation of project-specific lint drivers or custom Lake lint executables

Formatting stays project-specific unless the repository already exposes a
checked formatter command.

### Python

Use `/setup-python-lint`.

### Ruby

Use `/setup-ruby-lint` for general Ruby surfaces.

If the repository also uses typed Ruby, add the `sorbet` component:
`/setup-ruby-lint components=rubocop,sorbet`.

### Go, PureScript, C, and SQL

Use `/setup-go-lint`, `/setup-purescript-lint`, `/setup-c-lint`, and
`/setup-sql-lint`. Their rules are `linter-policy-go.md`,
`linter-policy-purescript.md`, `linter-policy-c.md`, and
`linter-policy-sql.md`.

### Kani, TLA+, and Tamarin

Use `/setup-kani`, `/setup-tlaplus-lint`, and `/setup-tamarin-lint`. Keep
Kani runs, TLC runs, and Tamarin proving out of commit hooks; the commit hooks
check only manifests, parsing, and well-formedness. A passing run is a result
about the harness or the model, not about the whole implementation.

### TypeScript

For plain TS and JS packages, prefer
`/setup-typescript-quality components=typecheck,biome`.

For framework-heavy, browser-extension, GraphQL, security-sensitive, or
functional-rule-heavy surfaces, prefer
`/setup-typescript-quality components=eslint`.

## CI Policy

- Use `fetch-depth: 0` in lint workflows.
- Install language dependencies before running `pre-commit`.
- Keep commitlint and PR-title lint in the repo-wide `CI - Lint` workflow.
- Keep hooks and CI check-only.
- Split language-specific workflows only when their dependency boot cost or run
  time justifies a dedicated surface.
- The `ci` component of `/setup-rust-lint`, `/setup-lean-lint`, `/setup-kani`,
  `/setup-tlaplus-lint`, and `/setup-tamarin-lint` creates the workflow of
  that stack with the names above (`.github/workflows/ci-rust.yml`,
  `ci-lean.yml`, `ci-kani.yml`, `ci-tlaplus.yml`, `ci-tamarin.yml`). Generate
  `CI - Lint` after the last stack skill that adds a hook.

## Required Checks

Required checks are selected by job name alone. Typical minimum:

- `Lint` (reported by `CI - Lint`)

Add language-specific checks to branch protection only when they are stable,
always-on, and clearly owned by the repository.

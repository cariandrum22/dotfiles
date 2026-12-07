# Polyglot OSS Quality Profile

Use this profile for a repository that mixes one or more general-purpose
language surfaces such as Rust, Haskell, Lean, Python, Ruby, and TypeScript
without clearly fitting the existing Rails-monorepo or OpenTofu-infra
archetypes.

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
- `CI - TypeScript`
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
- `TypeScript Lint`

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
`cargo-clippy-strict`, `ruff-check`, `ruff-format-check`, `mypy-check`, and
`tsc-noEmit`. Use the language-level names above for aggregate wrapper hooks or
branch-protection-facing check names; do not rename existing component hook IDs
solely for profile aesthetics.

Use stronger domain-oriented hook names only when the repository already has a
clear surface contract that is better than language-level naming.

## Linter Policy

### Rust

The Rust baseline should include:

- `cargo fmt --all -- --check`
- `cargo clippy --workspace --all-targets --all-features`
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

- `lake build --wfail`
- `lake lint` (a lint driver or `builtinLint`; absence is a recorded opt-out)
- preservation of project-specific lint drivers or custom Lake lint executables

Formatting stays project-specific unless the repository already exposes a
checked formatter command.

### Python

Use `/setup-python-lint`.

### Ruby

Use `/setup-ruby-lint` for general Ruby surfaces.

If the repository also uses typed Ruby, add the `sorbet` component:
`/setup-ruby-lint components=rubocop,sorbet`.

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

## Required Checks

Typical minimum:

- `CI - Lint / Lint`

Add language-specific checks to branch protection only when they are stable,
always-on, and clearly owned by the repository.

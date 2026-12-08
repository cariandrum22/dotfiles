# Setup Quality Profile

Apply a shared quality profile by composing the existing repository-baseline, local-quality-loop,
and GitHub-guardrails layers with profile-specific stack guidance.

**The argument `$ARGUMENTS` is required** and must begin with one of:

- `rails-monorepo`
- `tofu-infra`
- `polyglot-oss`
- `assured-rust-backend`

An optional suffix may provide `<primary-owner>[,<security-contact>]`, for example:

- `rails-monorepo,@example/platform,@example/security`
- `tofu-infra,@example/infrastructure`
- `polyglot-oss,@example/maintainers,@example/security`
- `assured-rust-backend,@example/maintainers,@example/security`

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

## Profile References

Read the matching profile reference before changing anything:

- `rails-monorepo`: [references/rails-monorepo.md](references/rails-monorepo.md)
- `tofu-infra`: [references/tofu-infra.md](references/tofu-infra.md)
- `polyglot-oss`: [references/polyglot-oss.md](references/polyglot-oss.md)
- `assured-rust-backend`:
  [references/assured-rust-backend.md](references/assured-rust-backend.md)

Extract these values from the reference:

- commitlint scope taxonomy
- workflow, job, and step naming conventions
- stable required check names
- stack-specific linting expectations
- acceptable CI skip rules

## Steps

### 1. Confirm the profile fits the repository

Inspect the repository layout before editing.

Use `rails-monorepo` when the repository has a Rails API plus other app or package surfaces under a
shared root.

Use `tofu-infra` when the repository primarily manages Terraform or OpenTofu code, typically with
`envs/` and `modules/` or similar directories.

Use `polyglot-oss` when the repository mixes one or more general-purpose
language or model surfaces such as Rust, Haskell, Lean, Python, Ruby, Go,
PureScript, C, SQL, TypeScript, TLA+, or Tamarin and does not clearly fit
the Rails-monorepo or OpenTofu-infra archetypes.

Use `assured-rust-backend` when the repository is, or will be, a Rust backend
whose critical properties are to be backed by Lean specifications and proofs
and bounded checks, and the user asks for that assurance scaffolding. Do not
choose it only because the repository contains Rust and Lean; that is
`polyglot-oss`.

If the repository does not clearly fit any profile, stop and tell the user
which assumptions failed.

A repository without commits fits a profile only through what the user says
it will become; confirm the profile with the user. Pull requests need a base
branch, so the baseline of step 2 becomes the first commit of the default
branch (ask before pushing it), and every later step goes through a pull
request. The stack skills inspect existing code: before them, ask the user
for the names of the packages, crates, or projects, and create only the
minimal build files they need, in a pull request of their own. Do not invent
code, specifications, or models.

For `assured-rust-backend`, follow the composition order in its reference
instead of steps 2 to 5 below. It runs `/setup-local-quality-loop` and
`/setup-github-guardrails` with `assured-rust-backend`, which both treat as
`polyglot-oss` plus the scopes and naming of its reference. It
produces scaffolding and gates, not an assured system: say so in the summary.

### 2. Apply the repository policy baseline

Run `/setup-repository-baseline` first.

Pass through any inferred or user-provided owner and security-contact values so the baseline
documents, `CODEOWNERS`, and templates match the profile rollout.

### 3. Apply the shared local quality loop

If the repository has no root `flake.nix`, run `/setup-nix-flake` first:
`/setup-local-quality-loop` stops without one.

Run `/setup-local-quality-loop <profile>`.

This establishes the shared Nix hook foundation, commitlint, and the stable naming surface for the
core `CI - Lint` workflow. For `tofu-infra` it also generates the lint workflow. For
`rails-monorepo` and `polyglot-oss`, step 4 still adds hooks, so the local loop defers the lint
workflow to the end of step 4.

### 4. Add profile-specific stack guardrails

#### `rails-monorepo`

Run `/setup-rails-project`.

If the application uses Sorbet, run `/setup-ruby-lint components=sorbet` first so
that the `ci` component of `/setup-rails-project` picks up the type-check step.

Then run `/setup-typescript-quality components=eslint` for the frontend and package surfaces that need
more than Biome, passing `profile=rails-monorepo`.

If the repo also has plain TypeScript packages without framework-specific linting needs, use
`/setup-typescript-quality components=typecheck`, optionally adding the `biome` component,
selectively for those simpler surfaces.

#### `tofu-infra`

The shared local quality loop already adds the core IaC hook pack for this profile.

After it finishes, inspect for any repository-specific release or deployment scripts and keep their
names aligned with the profile reference.

#### `polyglot-oss`

Inspect the repository before applying language skills. Do NOT blindly apply
every language-specific skill.

Apply the matching skills only for real surfaces:

- Rust (`Cargo.toml`, `crates/`, or a Cargo workspace):
  `/setup-rust-lint`
- Kani (`#[kani::proof]` harnesses or a stated need for bounded model checking):
  `/setup-kani`
- Haskell (`.cabal`, `cabal.project`, `stack.yaml`):
  `/setup-haskell-lint`
- Lean (`lean-toolchain` and `lakefile.lean` or `lakefile.toml`):
  `/setup-lean-lint`
- Python (`pyproject.toml`, `.python-version`, or clear Python package surface):
  `/setup-python-lint`
- Generic Ruby (`Gemfile` or `gems.rb`, outside Rails-monorepo scope):
  `/setup-ruby-lint`
- Go (`go.mod`):
  `/setup-go-lint`
- PureScript (`spago.yaml` or `spago.dhall`):
  `/setup-purescript-lint`
- TLA+ (`.tla` specifications):
  `/setup-tlaplus-lint`
- Tamarin (`.spthy` theories):
  `/setup-tamarin-lint`
- C or C++ (`.c`, `.h`, `.cc`, `.cpp` sources with a build that can emit
  `compile_commands.json`):
  `/setup-c-lint`
- SQL (`.sql` files such as migrations or queries):
  `/setup-sql-lint`
- Rust verified through a Lean model extracted with Charon and Aeneas:
  `/setup-rust-extraction`, after `/setup-lean-lint`
- TypeScript:
  use `/setup-typescript-quality components=eslint profile=polyglot-oss` for framework-heavy,
  browser-extension, GraphQL, security-sensitive, or functional-rule-heavy
  surfaces; otherwise use `/setup-typescript-quality components=typecheck`, optionally
  adding the `biome` component

`/setup-rust-lint`, `/setup-lean-lint`, `/setup-kani`, `/setup-tlaplus-lint`,
and `/setup-tamarin-lint` create their stack workflow (`CI - Rust`,
`CI - Lean`, `CI - Kani`, `CI - TLA+`, `CI - Tamarin`) only through their `ci`
component. Include `ci` in their component list when the repository has no
workflow for that stack yet; when it has one, the Existing Configuration
Policy of that skill applies.

If the Ruby surface also uses Sorbet, run
`/setup-ruby-lint components=rubocop,sorbet` instead of plain `/setup-ruby-lint`.

If the repository actually contains a Rails API plus additional app surfaces
under one root, stop and switch to `rails-monorepo` instead of partially
simulating it under `polyglot-oss`.

#### Generate the lint workflow last

For `rails-monorepo` and `polyglot-oss`, run `/setup-nix-flake components=ci-lint` after the last
stack skill. It reads the final hook configuration and adds the preparation steps those hooks need,
such as dependency installation.

### 5. Align the GitHub-hosted guardrails

Run `/setup-github-guardrails <profile>`.

This keeps workflow names, check names, PR-title enforcement, and optional branch-protection
recommendations aligned with the same profile reference.

### 6. Finish cleanly

Run the automated-checks part of step 2 of `/setup-repository-baseline` again
(the `__AUTOMATED_CHECKS__` list in `CONTRIBUTING.md`). In step 2 of this
skill the list could only name the workflows that existed then. For
`assured-rust-backend`, the last step of its composition order does this.

Summarize:

- which component skills were applied
- which commitlint scopes were used
- which workflow and job names were created or normalized
- which checks should be required in branch protection
- any manual follow-up still needed for stack-specific linting
- every `TODO(user)` marker left, such as a missing security contact
- every host feature the host rejected, with its message and what stays
  unprotected
- every gate deferred or failing until a person adds content or decides

## Important Notes

- Profiles are opinionated starting points, not blind scaffolding.
- Stable workflow and job names are part of the repository API because branch protection and merge
  policy depend on them.
- Keep commit scopes aligned to the repository taxonomy. Remove stale scopes when a domain does not
  exist in the target repository.
- Prefer a shared repo-wide lint workflow plus a small number of stack-specific workflows over many
  overlapping checks.

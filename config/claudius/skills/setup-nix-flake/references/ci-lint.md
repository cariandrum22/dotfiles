# `ci-lint` component

Generate the repo-wide lint workflow: `.github/workflows/lint.yml`, named
`CI - Lint`, with one job named `Lint` that runs the hooks of `flake.nix` in
the project dev shell.

Component `ci-lint` of `/setup-nix-flake`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

This component is the only writer of the lint workflow. Other components own
the content of the steps it inserts:

| Step content | Owner |
|---|---|
| Commit message and pull request title steps | `commitlint` component of `/setup-local-quality-loop` |
| Full-history secret scan step | `secrets` component of `/setup-local-quality-loop` |
| Workflow and job names, permissions, Action pinning, required checks | `/setup-github-guardrails` verifies them |

The stack workflows are not written here: `CI - Rust`, `CI - Lean`,
`CI - Kani`, `CI - TLA+`, `CI - Tamarin`, and `CI - Assurance` belong to the
`ci` component of `/setup-rust-lint`, `/setup-lean-lint`, `/setup-kani`,
`/setup-tlaplus-lint`, `/setup-tamarin-lint`, and
`/setup-assurance-governance`.

## Steps

### 1. Read `flake.nix`

Extract from the `hooks = { ... }` block:

- the enabled hooks
- whether the `commitlint` and `commitlint-pre-push` hooks exist
- whether the `gitleaks` hook exists
- hooks that need preparation on a fresh checkout (Step 3)

If `flake.nix` has no git-hooks.nix hook configuration, stop. A lint
workflow without hooks would pass without checking anything.

### 1a. Report expected hooks that are missing

`CI - Lint` runs exactly the hooks of `flake.nix`, so a hook that a setup
skill should have added but that is missing is checked by no workflow.
Before generating the workflow, compare the enabled hook IDs with the hook
IDs the repository's gate scripts imply:

| Evidence in the repository | Expected hook ID | Stage |
|---|---|---|
| `scripts/workspace-lints-check.py` | `workspace-lints-check` | pre-commit |
| `scripts/cargo-fmt-check.sh` | `cargo-fmt-check`, `cargo-clippy-strict` | pre-commit |
| `scripts/lean-lint-check.sh` | `lean-lint` | pre-commit |
| `scripts/kani-check.sh` | `kani-manifest` | pre-commit |
| `scripts/tlaplus-check.sh` | `tlaplus-parse` | pre-commit |
| `scripts/tamarin-check.sh` | `tamarin-wellformed` | pre-commit |
| `scripts/protected-inputs-check.sh` | `protected-inputs-check` | pre-commit, deferred while the manifest has no entries |
| `commitlint.config.cjs` | `commitlint`, `commitlint-pre-push` | commit-msg, pre-push |
| `scripts/extraction-check.sh`, `scripts/negative-controls-check.sh`, `scripts/no-std-check.sh`, `scripts/crate-deps-check.py`, `deny.toml` | `extraction-check`, `negative-controls-check`, `no-std-check`, `crate-deps-check`, `cargo-deny-check` | pre-push, only when the user wanted them as hooks |

When the run is part of a quality profile, also compare with the hook list of
that profile reference (for `assured-rust-backend`, its "Local Hook Naming"
section).

Report every expected pre-commit hook that is missing, with the evidence that
implies it, and ask the user before generating the workflow: add the hook
first (with the skill that owns it, for example `/setup-kani`), or record
that it is left out on purpose. List missing pre-push hooks as information
only. Do NOT add hooks to `flake.nix` in this component, and do NOT generate
the workflow silently while an expected hook is missing.

### 2. Create or update the workflow

Find the target first: an existing workflow named `CI - Lint`, else
`.github/workflows/lint.yml`.

If no such workflow exists, create `.github/workflows/lint.yml` from
[lint.yml.template](../assets/ci-lint/lint.yml.template). Replace
`__DEFAULT_BRANCH__` with the default branch of the repository
(`git symbolic-ref --short refs/remotes/origin/HEAD`, without the `origin/`
prefix; ask if it cannot be determined).

If the workflow already exists, inspect it and ask the user before changing
it. Merge the missing Nix setup, cache, preparation, hook, commit message,
and secret scan steps into it. Do not replace the
workflow wholesale unless the user explicitly approves that replacement.
Preserve project-specific triggers, path filters, job names, matrices,
permissions, concurrency, and environment variables unless they conflict with
the lint policy.

The template provides:

- the name `CI - Lint` and the job name `Lint`; the required check is
  selected by the job name `Lint` alone, so keep it unique across workflows
- triggers: every pull request, and pushes to the default branch only, so a
  pull request branch is not linted twice
- `permissions: contents: read` and a job timeout
- a `concurrency` group per workflow and ref; a newer run cancels the older
  one for a pull request, never for the default branch
- checkout with `fetch-depth: 0`, which the commit range and history scan
  steps need, and `persist-credentials: false`: no step fetches or pushes
  after the checkout
- actions pinned to full commit SHAs with the version in a comment
- a hook step that fails when the dev shell did not generate
  `.pre-commit-config.yaml`, then runs
  `pre-commit run --all-files --show-diff-on-failure`

Keep every `uses:` reference pinned to a full commit SHA. To change a
version, resolve the tag to its commit, for example with
`gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha`, and update
the version comment in the same change. The endpoint returns the commit, also
for an annotated tag. Do not write a SHA from memory.

### 3. Add preparation steps

A hook needs a preparation step when it cannot pass on a fresh checkout
without something that is neither committed nor provided by the dev shell.
For every enabled hook, read its entry (and the script it calls) and check
for these cases:

| Case | Example | Step to insert before "Run pre-commit hooks" |
|---|---|---|
| The tool downloads plugins | `tflint` | `nix develop -c tflint --init` |
| The hook needs installed project dependencies | a type checker or linter that resolves `node_modules`, a gem bundle, or a virtualenv | the project's locked install command, such as `nix develop -c pnpm install --frozen-lockfile` |
| The hook needs generated sources | generated clients, compiled schemas | the project's generate command |

Known hooks:

| Hook | Initialization step |
|---|---|
| `tflint` | `nix develop -c tflint --init` |

Take install and generate commands from the project (lock files, justfile,
README). If a hook's needs are unclear, list it as an open item in the
summary. Do not guess a command and do not skip the hook.

Run every preparation command inside the dev shell so that CI uses the
pinned toolchain. With git-hooks.nix the package of the `tflint` hook may be
a per-file wrapper and not the real CLI. Check
`nix develop -c bash -lc 'head -n 2 "$(command -v tflint)"'`. If it is a
wrapper, add `pkgs.tflint` to `devShells.default.packages` before
`pre-commit-check.enabledPackages` so that `nix develop -c tflint --init`
resolves to the real binary.

### 4. Add the commit message and secret scan steps

Insert these after "Run pre-commit hooks". They are needed because
`pre-commit run --all-files` runs only `pre-commit` stage hooks and has no
staged changes to scan.

- If the commitlint hooks are present, add the steps of the `commitlint`
  component of `/setup-local-quality-loop`: read the
  `setup-local-quality-loop` skill asset
  `assets/commitlint/ci-steps.yml.template`.
- If the `gitleaks` hook is present, add the step of the `secrets`
  component: read the `setup-local-quality-loop` skill asset
  `assets/secrets/ci-steps.yml.template`.

Before changing the workflow, check whether equivalent commitlint or PR-title
lint steps or a history secret scan already exist. Do NOT duplicate them. If
existing steps use a weaker strategy, such as a `HEAD~1` range, a call
without `--config`, a pull request title linted with `--edit`, or a
`git fetch` that needs the checkout credentials, explain the proposed update
and ask the user before replacing or rewriting those steps.

If neither hook is present, skip this step and say so in the summary.

### 5. Preserve local/CI parity

Do not skip hooks in CI by default. The workflow runs the same checks as
`pre-commit run --all-files` in the dev shell.

If a hook cannot run in CI, first make it deterministic and offline. For
OpenTofu validation, prefer `tofu init -backend=false` with locked providers
and no cloud credentials. Add `SKIP` only when the hook still needs an
unavailable external resource, and state the reason inline next to the
`SKIP` entry.

## Important Notes

- If the workflow already exists, merge/update it in place; ask the user
  before any broad replacement or policy-changing rewrite.
- Derive everything from `flake.nix` and the repository. Do not hardcode
  project-specific details.
- Use the Determinate Systems actions of the template for Nix installation
  and caching; do not mix in another installer action.
- Keep the permissions at `contents: read`. The steps of this workflow need
  no token with write access and no `id-token`.
- Keep `fetch-depth: 0`. The commit message and secret scan steps fail on a
  shallow clone; they do not fetch the missing history themselves.
- A hook that reports "no files to check" was skipped, not passed. When a
  hook that should have files is skipped in CI, treat it as a finding.

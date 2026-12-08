# Setup Nix Flake

Create a minimal `flake.nix` with an empty dev shell and a `.envrc` for
direnv. Every other Nix-based skill builds on this skeleton.

Two opt-in components add the Nix-specific gates on top of it:

| Component | Sets up | Procedure |
|---|---|---|
| `lint` | Check-only Nix hooks (`nixfmt`, `statix`, `deadnix`) and the `formatter` output for `nix fmt` | [lint.md](references/lint.md) |
| `ci-lint` | The `CI - Lint` GitHub Actions workflow (`.github/workflows/lint.yml`), which runs the hooks of `flake.nix` in the project dev shell | [ci-lint.md](references/ci-lint.md) |

Templates live in `assets/<component>/`. The skeleton templates stay in
`assets/`.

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

## Arguments

`$ARGUMENTS` is optional and may provide:

- `components=...`: a comma-separated list of the component names above.
- a short project description for the flake's `description` field, such as
  `Development environment for my-api`. Without one, use
  `Development environment for <directory name>`.

Example: `/setup-nix-flake components=lint,ci-lint`

Everything other than the `components=...` token is the project description,
never a component list. The components take no arguments.

`components=...` selects the kind of run:

- Without `components=...`: skeleton run. Run Steps 1 to 6 and apply no
  component.
- With `components=...`: component-only run. Skip Steps 1 to 6 and apply the
  listed components in Step 7.

If a project description is given in a component-only run, report that the
skeleton steps are not part of that run and ask.

## Component Selection

Every component is opt-in. Read `$ARGUMENTS`.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise apply no component. Do NOT apply all components blindly: the
skeleton is intentionally minimal. Set up only the components the user names
through `components=...`, and list the others under Downstream Skills.

## Prerequisites

| Run | Needs |
|---|---|
| Skeleton | `nix` with `nix-command` and `flakes` enabled. Without it, create the files and report that Steps 5 and 6 were not run. `direnv` is optional; without it, warn and continue. |
| `lint` | git-hooks.nix integrated in `flake.nix`. If it is not, tell the user to run `/setup-local-quality-loop components=git-hooks` first. |
| `ci-lint` | A `flake.nix` with a hook configuration. It only reads `flake.nix` and writes YAML, so it needs no local `nix`. If `flake.nix` is missing, tell the user to run `/setup-nix-flake` without `components=...` first. |

## Steps

### 1. Check for an existing flake

If `flake.nix` already exists in the project root, do NOT overwrite it. Skip
to Step 3.

### 2. Create `flake.nix`

Create `flake.nix` from [flake.nix.template](assets/flake.nix.template).
Replace `__PROJECT_DESCRIPTION__` with the description.

The skeleton has:

- the `nixpkgs` input on the `nixpkgs-unstable` branch. `flake.lock` pins the
  revision. Use a release branch such as `nixos-<YY.MM>` instead only when
  the user asks for it.
- the `flake-utils` input and `flake-utils.lib.eachSystem` over an explicit
  system list: `x86_64-linux`, `aarch64-linux`, `aarch64-darwin`.
- a per-system `let` block where downstream skills add bindings.
- `devShells.default` with empty `packages` and an empty `shellHook`.

The skeleton has no other output and no language-specific input, package,
overlay, `nixConfig`, or binary cache setting. Components and downstream
skills add what they own: `lint` adds `formatter`, and
`/setup-local-quality-loop components=git-hooks` may add `checks`.

Do not use `eachDefaultSystem`. Its list contains `x86_64-darwin`, which
current nixpkgs and git-hooks.nix no longer support, so a flake that uses it
fails to evaluate for that system. Remove a system from the list when the
project does not need it.

### 3. Create `.envrc`

If `.envrc` does not exist, create it from
[envrc.template](assets/envrc.template).

If it exists and contains `use flake`, skip this step. If it does not,
inspect the current content, explain the proposed `use flake` addition, and
ask the user before appending it.

Do NOT run `direnv allow`. Allowing an `.envrc` is the user's security
decision.

### 4. Update `.gitignore`

`.envrc.local` (machine-specific overrides such as tokens and paths) and
`.direnv/` (the direnv cache) MUST NOT be tracked.

If `.gitignore` does not exist, create it with these two entries. If it
exists and lacks one, explain the proposed entry and ask the user before
appending it.

If `.gitignore` lists `flake.lock`, warn the user: `flake.lock` MUST be
committed. Do not edit that entry yourself.

### 5. Create `flake.lock`

A flake only sees files that git tracks. Tell the user to `git add flake.nix`
(do not stage files yourself), then run:

```shell
nix flake lock
```

This downloads the inputs. `flake.lock` is the pin of every input and must be
committed. If the command cannot run, report that the lock file is missing.

### 6. Validate

Evaluate the dev shell without building it:

```shell
nix eval --raw .#devShells.<system>.default.drvPath
```

Use the system of the current machine. The command must print a `.drv` path.
If it cannot run, report the skeleton as not validated.
Never report a check as passed that did not run.

### 7. Apply the selected components

Run this step only in a component-only run.

Apply the listed components in this order, not in the order given: `lint`,
then `ci-lint`. For each one, read its reference file and follow that
procedure.

- `lint`: read [lint.md](references/lint.md).
- `ci-lint`: read [ci-lint.md](references/ci-lint.md). `ci-lint` must run last
  because it reads the final hook configuration.

Summarize which components were applied and which were skipped.

## Downstream Skills

After the skeleton, apply in this order:

1. `/setup-local-quality-loop components=git-hooks`: the git-hooks.nix input
   and dev shell wiring
2. `/setup-nix-flake components=lint`: Nix lint hooks
3. Language-specific lint skills: packages and hooks
4. `/setup-nix-flake components=ci-lint`: the lint workflow, generated from
   the final hook configuration

## Dev Shell Packages Added Later

The skeleton adds no package. When a downstream skill needs one of these, it
proposes the addition to `devShells.default.packages`, following the existing
configuration policy:

- **Python 3.15.** The record and gate checkers of `/qualify-toolchain`,
  `/claim`, `/decision-record`, and `/setup-github-guardrails` (the
  credential-separation check), and the Python scripts of `/setup-rust-lint`
  and `/setup-sql-lint`, refuse to run on a Python older than 3.15. When the
  project uses any of them, the dev shell must provide `pkgs.python315`.
  Confirm the attribute in the pinned nixpkgs
  (`nix shell --inputs-from . nixpkgs#python315 -c python3 --version`) and report
  when it is missing; do NOT lower the required version. A quality profile
  that composes these skills, such as `assured-rust-backend`, adds it once.
- **Rust.** The standard pattern is the `rust-overlay` input reading
  `rust-toolchain.toml`, so that this file stays the only pin of the release,
  the components, and the targets, including `no_std` targets. See "Rust
  toolchain in a Nix flake" in the `setup-rust-lint` skill's
  `references/base.md`. The `cargo` and `rustc` packages of nixpkgs cannot pin
  a release and an extra target together.

## Important Notes

- The skeleton is intentionally empty. Do NOT populate `packages`; downstream
  skills and the user do that.
- Downstream skills rely on one shape: a per-system function with `system`
  and `pkgs` in its `let` block that returns the outputs of that system.
  Keep it when changing the system list.
- Do NOT add `flake-compat`, `default.nix`, or `shell.nix` shims.
- The `.envrc` uses `return 1`, not `exit 1`: direnv sources the file, and
  `exit` would end the user's shell.
- The skeleton run is idempotent. On a project that already has `flake.nix`
  and `.envrc` it only verifies and fills gaps.

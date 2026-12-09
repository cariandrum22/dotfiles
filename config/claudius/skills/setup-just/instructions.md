# Setup Just

Create a `justfile` with the mandatory settings and the six mandatory
recipes. The policy behind it is the just build tool rule
(`build-tool-just.md`).

One opt-in component adds the justfile checks:

| Component | Sets up | Procedure |
|---|---|---|
| `lint` | The `meta-check`, `meta-format`, and `meta-evaluate` recipes and the `just-fmt-check` and `just-evaluate` hooks that run them | [lint.md](references/lint.md) |

Templates live in `assets/<component>/`. The justfile template stays in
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

Skill arguments are optional and may provide:

- `components=...`: a comma-separated list of the component names above.
- the project name for the justfile metadata, such as `my-project`. Without
  one, use the name of the current directory.

Example: `setup-just components=lint`

Everything other than the `components=...` token is the project name, never a
component list. The component takes no arguments.

`components=...` selects the kind of run:

- Without `components=...`: justfile run. Run Steps 1 to 6 and apply no
  component.
- With `components=...`: component-only run. Skip Steps 1 to 6 and apply the
  listed components in Step 7.

If a project name is given in a component-only run, report that the justfile
steps are not part of that run and ask.

## Component Selection

Every component is opt-in. Read the skill arguments.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise apply no component. Do NOT apply all components blindly: the
mandatory justfile stays minimal. Set up only the components the user names
through `components=...`, and mention the others as a next step.

## Prerequisites

- `just` 1.50.0 or later, where `just --fmt` is stable. Check with
  `just --version`. In a Nix flake project, `pkgs.just` MUST be in
  `devShells.default.packages`; propose adding it if it is missing.
  Otherwise tell the user to install `just`. Do NOT proceed without it:
  Step 6 has to run.
- The `lint` component adds hooks. In a Nix flake project, git-hooks.nix must
  be integrated in `flake.nix`; if it is not, tell the user to run
  `setup-local-quality-loop components=git-hooks` first. In other projects,
  `pre-commit` must be installed.

## Steps

### 1. Create the justfile

If `justfile` (or `Justfile`) already exists in the project root, skip
creation and go to Step 2.

Otherwise create `justfile` (lowercase, no extension) from
[justfile.template](assets/justfile.template). Replace `__PROJECT_NAME__`
with the project name.

### 2. Verify the mandatory settings

These settings belong at the top of the justfile, before any recipe:

```just
set shell := ["bash", "-euo", "pipefail", "-c"]
set positional-arguments
set export
```

- `set shell` runs every recipe line in bash strict mode: exit on error
  (`-e`), on unset variables (`-u`), and on a failing pipeline stage
  (`-o pipefail`).
- `set positional-arguments` passes recipe arguments as `$1`, `$2`, so that
  they can be quoted in shell.
- `set export` exports just variables to the recipes.

If an existing justfile is missing a setting or uses different values, inspect
the current content, explain the behavior change, and ask the user before adding
or replacing mandatory settings. Preserve project-specific shell behavior unless
the user approves the baseline change.

Do NOT add `set dotenv-load` or `set windows-shell`. Both are project
decisions.

### 3. Verify the mandatory recipes

| Recipe | Signature | Purpose |
|---|---|---|
| `default` | `default:` | Run `just --list --unsorted` |
| `help` | `help:` | Print `project_name` and `just --list --unsorted` |
| `install` | `install: install-deps install-tools install-hooks` | Delegate to the three recipes below |
| `install-deps` | `install-deps:` | Install project dependencies |
| `install-tools` | `install-tools:` | Install development tools |
| `install-hooks` | `install-hooks:` | Install git hooks |

If an existing justfile is missing a recipe, inspect nearby setup recipes,
propose a wrapper or stub, and ask the user before editing. Do NOT change
existing recipes that already match the signature.

If a recipe with the same purpose exists under another name (for example
`setup` instead of `install`), do NOT rename it. Ask
before adding the mandatory recipe name as a wrapper that delegates to the
existing one.

### 4. Verify the section marker

The mandatory recipes are grouped under this comment block:

```just
# =========================================================================
# Mandatory Recipes
# =========================================================================
```

In a justfile created in this run the template already has it. In an
existing justfile, ask the user before adding the marker. Do NOT move or
reorder recipes outside the mandatory block.

### 5. Coordinate with Nix (conditional)

Skip this step if the project root has no `flake.nix`.

`flake.nix` owns dependencies and tools. Do NOT repeat package installation
in recipes. Set the stub bodies and add the note above the mandatory block:

```just
# NOTE: This project uses Nix Flakes. Dependencies and tools are managed
# by flake.nix. The install-deps and install-tools recipes are stubs.
```

- `install-deps` and `install-tools`: `@echo "Managed by flake.nix"`
- `install-hooks`, when git-hooks.nix is integrated:
  `@echo "Installed by the flake dev shell"`

### 6. Validate

Run both commands and fix a justfile created in this run until both pass:

```shell
just --fmt --check
just --summary
```

`just --fmt --check` exits 1 with a diff when the root justfile is not in
canonical format. `just --summary` exits non-zero when the justfile or one
of its modules does not compile. If `just --fmt --check` asks for
`--unstable`, the installed `just` is older than 1.50.0: stop and report it
instead of adding the flag.

For an existing justfile, report failures and let the user decide; do not
reformat it unasked.

### 7. Apply the selected components

Run this step only in a component-only run.

- `lint`: read [lint.md](references/lint.md) and follow that procedure.

Summarize which components were applied and which were skipped.

## Important Notes

- The file is named `justfile`. Do NOT create `Justfile`, `justfile.just`,
  or another variant.
- A recipe that needs other shell options uses a shebang body
  (`#!/usr/bin/env bash` followed by its own `set` line). Do not weaken
  `set shell` for it.
- The mandatory set is the six recipes above. Do NOT add build, test, lint,
  format, deploy, or release recipes, color variables, or a `version`
  variable; those are project decisions. The only other recipes this skill
  writes are the three `meta-*` recipes of the `lint` component.
- Preserve every existing custom recipe unchanged.
- The skill is idempotent: a second run creates no duplicates.

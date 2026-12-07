## Build Tool Policy - Just

> To apply this policy to a repository, run `/setup-just`; this file states what is
> required and why. Formatting and validation of the justfile are defined in
> `linter-policy-just.md`.

### Document Map
- [Scope and Intent](#scope-and-intent)
- [Mandatory Setup](#mandatory-setup)
- [Mandatory Recipes](#mandatory-recipes)
- [Nix Flake Integration](#nix-flake-integration)
- [Operational Guardrails](#operational-guardrails)

### Scope and Intent

[`just`](https://github.com/casey/just) is the command runner for project tasks. One
`justfile` in the repository root gives every contributor and every CI job the same entry
points. It replaces ad-hoc shell scripts and `make` targets used as task aliases; it is not
a build system and does not track file dependencies.

### Mandatory Setup

1. **Availability**: `just` 1.50.0 or later. In a Nix flake project, declare `pkgs.just`
   in the dev shell (see `dev-environment-nix-flakes.md`) and do not install it by other
   means. Elsewhere, install a pinned release with the system package manager.

2. **File name**: `justfile`, lowercase, without an extension, in the repository root.

3. **Settings**, at the top of the file:

   ```just
   set shell := ["bash", "-euo", "pipefail", "-c"]
   set positional-arguments
   set export
   ```

   - `set shell` runs every recipe line in bash strict mode. A failing command, an unset
     variable, or a failing pipeline stage stops the recipe. This setting is not
     negotiable.
   - `set positional-arguments` passes recipe arguments as `$1`, `$2`, so that they can
     be quoted.
   - `set export` exports just variables to recipe commands.

4. **Opt-in settings**: `set dotenv-load` and `set windows-shell` are project decisions.
   Add them only when the project needs them, and never load a dotenv file that is
   tracked by git.

### Mandatory Recipes

Every justfile has these six recipes, grouped under a `Mandatory Recipes` comment block:

| Recipe | Signature | Purpose |
|---|---|---|
| `default` | `default:` | List the recipes (`just --list --unsorted`) |
| `help` | `help:` | Print the project name and the recipe list |
| `install` | `install: install-deps install-tools install-hooks` | Bootstrap a working copy |
| `install-deps` | `install-deps:` | Install project dependencies |
| `install-tools` | `install-tools:` | Install development tools |
| `install-hooks` | `install-hooks:` | Install git hooks |

Minimal justfile:

```just
set shell := ["bash", "-euo", "pipefail", "-c"]
set positional-arguments
set export

project_name := "my-project"

# =========================================================================
# Mandatory Recipes
# =========================================================================

# Default recipe — list available tasks
default:
    @just --list --unsorted

# Display project help
help:
    @echo "{{ project_name }}"
    @echo ""
    @just --list --unsorted

# Install everything
install: install-deps install-tools install-hooks

# Install project dependencies
install-deps:
    @echo "install-deps: not configured"

# Install development tools
install-tools:
    @echo "install-tools: not configured"

# Install git hooks
install-hooks:
    @echo "install-hooks: not configured"
```

Everything else (build, test, lint, format, deploy, release) is project-specific. Add
those recipes when the project has the task; do not add empty placeholders.

When a recipe with the same purpose already exists under another name, keep it and add
the mandatory name as a wrapper that depends on it.

### Nix Flake Integration

In a project with a `flake.nix`, the flake is the single declaration of toolchains and
dependencies. `just` is the task layer on top of it.

- Do NOT install packages in recipes. `install-deps` and `install-tools` are stubs that
  say `Managed by flake.nix`.
- With git-hooks.nix, entering the dev shell installs the git hooks; `install-hooks` is a
  stub as well.
- Recipes assume that they run inside the dev shell (`nix develop`, or direnv). A recipe
  that must work outside it wraps its command: `nix develop -c <command>`.
- Language-level dependency installs that the flake does not manage (for example a
  lockfile-based package install) belong in a named recipe, so that CI and developers
  run the same command.

### Operational Guardrails

1. **Check-only by default**: recipes that CI or a hook calls (`lint`, `fmt-check`,
   `meta-check`) only check. A recipe that rewrites files has a name that says so
   (`format`, `fix`) and is run by the developer.
2. **Fail loudly**: do not append `|| true` or redirect errors away to make a recipe pass.
   A recipe that cannot do its work exits non-zero.
3. **Shebang recipes** start with `#!/usr/bin/env bash` and `set -euo pipefail`. `set shell`
   does not apply to them.
4. **Arguments**: quote positional arguments (`"$1"`). Validate an argument that selects
   an environment, a path, or a destructive action before using it.
5. **Secrets**: never write a secret into the justfile. Read it from the environment and
   stop when it is missing.
6. **Long scripts**: move a recipe body of more than about twenty lines into a script under
   `scripts/` and call it, so that `shellcheck` and `shfmt` cover it.
7. **Documentation**: every public recipe has a comment on the line above it. Private
   recipes start with `_`.
8. **Dependencies between recipes** use just's dependency syntax
   (`release: check test build`), not nested `just <recipe>` calls.

### Compliance Checklist

- [ ] The file is `justfile` in the repository root
- [ ] The three mandatory settings are present and unchanged
- [ ] The six mandatory recipes exist
- [ ] No recipe installs packages that `flake.nix` manages
- [ ] Recipes called by hooks or CI do not modify files
- [ ] No secret is written in the justfile

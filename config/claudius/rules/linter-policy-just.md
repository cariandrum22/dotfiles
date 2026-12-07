## Linter and Formatter Configuration Policy - Just

> This document extends `linter-policy-common.md`. To apply it to a repository, run
> `/setup-just components=lint`; this file states what is required and why. The structure of
> the justfile itself is defined in `build-tool-just.md`.

### Required Tools

`just` is its own formatter and validator. No third-party linter is required.

1. **just --fmt** (REQUIRED - Formatter)
   - Check: `just --justfile <file> --fmt --check` (prints a diff and exits 1 when the file
     is not in canonical format)
   - Format: `just --justfile <file> --fmt`
   - Requires just 1.50.0 or later, where `--fmt` is stable. Do NOT pass `--unstable`;
     upgrade `just` instead.
   - The canonical format is not configurable.

2. **just --summary** (REQUIRED - Compile Check)
   - Exits non-zero when the justfile, a module, or an import has a syntax error, an
     undefined variable or recipe, or an unknown setting
   - Do NOT use `just --evaluate` as a gate. It runs every backtick expression and fails on
     an unset `env()` variable, so it executes project commands and depends on the
     environment.

### Check Every Justfile

`just --fmt --check` checks only the file it is given. It does not follow `mod` or
`import`, so a root-only check passes while a module is unformatted. The format check MUST
run once per tracked `justfile` and `*.just` file, and MUST fail when it finds no file to
check.

`just --summary` on the root justfile compiles its modules and imports as well.

### Recipes

The checks live in the justfile so that the developer, the hook, and CI run the same
commands:

| Recipe | Purpose | Run by |
|---|---|---|
| `meta-check` | Format check of every tracked justfile | developer, hook, CI |
| `meta-evaluate` | Compile check (`just --summary`) | developer, hook, CI |
| `meta-format` | Format every tracked justfile in place | developer only |

`/setup-just components=lint` provides the recipe bodies.

### Check-only Gates

Hooks and CI run `meta-check` and `meta-evaluate` only. `just --fmt` without `--check`
rewrites the file and MUST NOT run in a hook or a CI job.

A `meta-check` recipe that formats on failure, such as
`just --fmt --check || just --fmt`, is forbidden for the same reason.

### Hook Configuration

With [git-hooks.nix](https://github.com/cachix/git-hooks.nix):

```nix
just-fmt-check = mkHook "just-fmt-check" "${pkgs.just}/bin/just meta-check";
just-evaluate = mkHook "just-evaluate" "${pkgs.just}/bin/just meta-evaluate";
```

With pre-commit, without Nix:

```yaml
- repo: local
  hooks:
    - id: just-fmt-check
      name: Check justfile formatting
      entry: just meta-check
      language: system
      files: (^|/)justfile$|\.just$
      pass_filenames: false
    - id: just-evaluate
      name: Check that the justfile compiles
      entry: just meta-evaluate
      language: system
      files: (^|/)justfile$|\.just$
      pass_filenames: false
```

Do NOT use a third-party hook that formats justfiles in place.

### CI/CD Integration

In a Nix flake project the lint workflow runs the hooks through the dev shell, which
includes these two. Without Nix, install a pinned `just` release and run:

```yaml
- name: Check justfiles
  run: |
    just meta-check
    just meta-evaluate
```

### Style Guidelines

1. **Document every public recipe** with a comment on the line above it. The comment is
   the description in `just --list`.
2. **Names**: kebab-case for recipes, snake_case for variables. Prefix related recipes
   (`db-migrate`, `db-reset`). Start private recipes with `_` or mark them `[private]`.
3. **Settings first**: put `set` lines at the top of the file, before variables and
   recipes.
4. **Quote arguments**: with `set positional-arguments`, use `"$1"` in recipe bodies.
   Interpolating `{{ arg }}` into shell code splits and expands the value.
5. **Validate arguments** that select an environment or a path before acting on them.
6. **No secrets** in the justfile. Read them from the environment and fail when one is
   missing.
7. **Modules**: split a large justfile with `mod` and keep module files under `.just/` or
   next to the code they operate on.

### Editor Integration

- **VSCode**: a just syntax extension. Format-on-save is a developer action and is allowed.
- **Vim/Neovim**: `au BufNewFile,BufRead justfile,*.just set ft=just`

### Compliance Checklist

- [ ] `just` is 1.50.0 or later and no command passes `--unstable` for `--fmt`
- [ ] `meta-check` covers every tracked `justfile` and `*.just` file
- [ ] `meta-evaluate` runs `just --summary`, not `just --evaluate`
- [ ] Hooks and CI never run `just --fmt` without `--check`
- [ ] Every public recipe has a description comment
- [ ] No secret is written in a justfile

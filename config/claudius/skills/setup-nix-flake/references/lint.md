# Setup Nix Lint & Formatter

Add Nix-specific lint hooks and `nix fmt` formatter output to the project's `flake.nix`.

Component `lint` of `/setup-nix-flake`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- The project must have `git-hooks.nix` integrated in `flake.nix` (with `mkHook`/`mkHookWithStages` helpers available). If not, tell the user to run `/setup-local-quality-loop components=git-hooks` first.

## Steps

### 1. Add Nix lint hooks to `flake.nix`

Add the hooks from [hooks.nix.template](../assets/lint/hooks.nix.template) into the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate hooks that already exist — if a hook already exists, skip it.

Hooks added:

- **nixfmt** — Nix code formatter
- **statix** — Nix anti-pattern linter
- **deadnix** — Dead code detection for Nix (`noLambdaArg`, `noLambdaPatternNames`, `noUnderscore`)

### 2. Add the `formatter` output

Add the formatter output from [formatter.nix.template](../assets/lint/formatter.nix.template) to the flake outputs (sibling of `checks` and `devShells`). Skip if a `formatter` output already exists.

This provides `nix fmt` support via a wrapper that:
- Formats only git-tracked `.nix` files under the given path arguments
- Formats all git-tracked `.nix` files when no arguments are given
- Avoids passing directories such as `.` or `.direnv` directly to `nixfmt`

## Important Notes

- Do NOT remove or modify any existing hooks.
- These are Nix-specific tools only. Other linters (shellcheck, editorconfig, typos, gitleaks, etc.) belong in separate skills.

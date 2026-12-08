# `lint` component

Check the formatting of every justfile and check that the justfile compiles,
locally and in CI. `just` has its own formatter and parser; no third-party
tool is involved.

Component `lint` of `/setup-just`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

The policy behind these checks is the just linter policy rule
(`linter-policy-just.md`).

## Prerequisites

- `just` 1.50.0 or later. `just --fmt` is stable from that release; older
  releases need `--unstable`, which this component does not use.
- A `justfile` in the project root. If there is none, tell the user to run
  `/setup-just` first.
- Nix flake projects: git-hooks.nix is integrated in `flake.nix`, with the
  `mkHook` helper. If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.
- Other projects: `pre-commit` is installed.

## What the checks do

| Recipe | Hook | Command | Fails when |
|---|---|---|---|
| `meta-check` | `just-fmt-check` | `just --justfile <file> --fmt --check` for every tracked `justfile`, `Justfile`, or `.justfile` (any case, any directory) and `*.just` file | a file is not in canonical format, or no justfile is tracked |
| `meta-evaluate` | `just-evaluate` | `just --summary` | the justfile or one of its modules or imports does not compile |
| `meta-format` | none | `just --justfile <file> --fmt` for the same files | never run by a hook or CI |

Two details shape this design:

- `just --fmt --check` looks only at the file it is given. It passes while a
  `mod` or `import` file is unformatted, so `meta-check` loops over every
  tracked justfile.
- The compile check uses `just --summary`, not `just --evaluate`.
  `--evaluate` runs every backtick expression and fails on an unset
  `env()` variable, so it executes project commands on each commit and
  depends on the environment. `--summary` reports syntax errors, undefined
  variables and recipes, and unknown settings without running anything. The
  names `just-evaluate` and `meta-evaluate` are kept for existing
  repositories.

## Steps

### 1. Choose the hook integration

- `flake.nix` exists and has a `git-hooks` (or `pre-commit-hooks`) input:
  Path A.
- Otherwise: Path B.

Apply exactly one path. The hooks call the recipes of Step 2.

#### Path A: git-hooks.nix

Add the hooks from [hooks.nix.template](../assets/lint/hooks.nix.template)
to the `hooks = { ... }` block of `git-hooks.lib.${system}.run`. Skip a hook
that already exists; if its entry differs, report the difference and ask.

The entries call `just` by store path. Also make sure `pkgs.just` is in
`devShells.default.packages`, so that developers and CI have the same `just`.

#### Path B: pre-commit local hooks

Add the hooks from
[pre-commit-hooks.yaml.template](../assets/lint/pre-commit-hooks.yaml.template)
to the `repos` list of `.pre-commit-config.yaml`; create the file if it does
not exist. Skip hook ids that already exist.

If the file references a third-party just hook repository, such as
`instrumentl/pre-commit-just`, report it. Its format hook rewrites files,
which a hook must not do. Propose the local hooks instead, and
ask the user before changing the existing `.pre-commit-config.yaml`.

### 2. Add the recipes

Append [recipes.just.template](../assets/lint/recipes.just.template) to the
`justfile`, after the mandatory recipes. Skip a recipe name that already
exists; if its body differs, report the difference and ask the user before
changing it. Do NOT rename existing recipes.

### 3. Validate

Run both recipes:

```shell
just meta-check
just meta-evaluate
```

If `meta-check` fails on an existing justfile, show the diff and let the user
decide. Do NOT run `just meta-format` unasked: formatting is the developer's
action. If the commands cannot run, say that the checks were not executed.

## Important Notes

- Do NOT remove or modify any existing hooks without explicit user approval.
- Hooks and CI run `meta-check` and `meta-evaluate` only. `meta-format` is
  for the developer.
- The canonical format of `just --fmt` is not configurable. Accept it.
- A justfile that git does not track yet is not checked. Tell the user which
  files to add.

# `tftpl` component: template rendering check

Add a check-only hook that renders every `.tftpl` file with `templatefile()` in
the OpenTofu console. It catches template syntax errors and variables that the
template uses but the variables file does not define.

Component `tftpl` of `/setup-tofu-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Argument

In this file, `$ARGUMENTS` means the `key=value` pairs in the skill arguments
other than `components=...`. The component reads one pair:

- `vars_file=<path>`: the shared variables file, relative to the repository
  root. Default: `tftpl.vars.json`.

`vars_file` is applied at setup time. When it is not the default, step 2 creates
the file at that path and step 3 writes the path into the generated script as
the default of `shared_vars_file`. The hook entry stays the same.

The script also reads two environment variables at run time. They are for a
one-off run, not for configuring the hook:

- `TFTPL_VARS_FILE`: overrides the shared variables file.
- `TFTPL_ENGINE`: `tofu` (default) or `terraform`. The script does not fall
  back to another engine when the selected one is missing.

## Prerequisites

- `tofu` is available in the environment the hook runs in. With Path A the hook
  adds `pkgs.opentofu` to the dev shell.
- The repository tracks at least one `.tftpl` file. The hook fails when there
  is none.

## Steps

### 1. Choose the hook integration

- If `flake.nix` exists and has a `git-hooks` (or `pre-commit-hooks`) input,
  follow **Path A**.
- Otherwise follow **Path B**.

Apply exactly one path.

#### Path A: Nix `git-hooks.nix`

Add the hook from [hooks.nix.template](../assets/tftpl/hooks.nix.template) into
the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`. The template
is a complete hook definition and needs no helper function.

#### Path B: pre-commit local hook

If `.pre-commit-config.yaml` does not exist, create it. Add the hook from
[pre-commit-hooks.yaml.template](../assets/tftpl/pre-commit-hooks.yaml.template)
to the `repos` list.

With either path the hook id is `tftpl-validate`. It runs
`./scripts/tftpl-validate.sh` without file arguments when a template, a
variables file, or the script changes, so every tracked template is rendered
again. If the hook already exists, compare it with the template and follow the
Existing Configuration Policy.

### 2. Create the variables files

If the shared variables file does not exist, create it from
[tftpl.vars.json.template](../assets/tftpl/tftpl.vars.json.template). Read each
template and add every variable it uses, with a sample value of the right type.
Use placeholder values. Never put a real secret in a variables file.

If the variables file already exists, inspect it and ask the user before
changing it. Add only the missing variables, and keep the existing sample
values.

When two templates need different values or types for the same variable name,
give one of them its own file: `<template path>.vars.json`, next to the
template (for example `templates/motd.tftpl.vars.json`). The script uses that
file for that template instead of the shared one.

### 3. Create `scripts/tftpl-validate.sh`

If `scripts/tftpl-validate.sh` does not exist, create it from
[tftpl-validate.sh.template](../assets/tftpl/tftpl-validate.sh.template) and
make it executable (`chmod +x`).

If the script already exists, inspect it and ask the user before changing it.
Add the missing behavior below without replacing project-specific logic unless
the user approves. A script from an earlier version of this component runs the
console in the repository root or in `TFTPL_CONSOLE_DIR`. Propose the scratch
directory instead.

The script:

- renders each template with
  `templatefile(<template>, jsondecode(file(<variables file>)))`;
- runs the console in an empty temporary directory. `templatefile()` is a pure
  function and needs no module context. A console started in a directory that
  declares a backend loads the state and fails when the backend is not
  initialized, so the script never runs it there;
- discards the rendered output;
- checks every template and exits non-zero if any of them fails.

### 4. Verify

Run `./scripts/tftpl-validate.sh` and report the result. If a template fails,
fix its syntax or add the missing variable to its variables file.

## What makes the gate fail

- A template does not render: a syntax error, an undefined variable, or a
  value of the wrong type.
- A template has neither `<template path>.vars.json` nor the shared file.
- A variables file is not valid JSON.
- `tofu` (or the engine in `TFTPL_ENGINE`) is not in `PATH`.
- The repository tracks no `.tftpl` file, or a file passed as an argument does
  not exist.

## Important Notes

- The hook is check-only. Do NOT generate rendered files in hooks or CI.
- Do NOT print rendered template bodies in hook or CI logs. Rendered output can
  contain sensitive values.
- A variable that is in the variables file but unused by the template is not
  reported.

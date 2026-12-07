# Setup OpenTofu Project

Set up a complete linting, formatting, security scanning, CI, and commit message enforcement stack for an OpenTofu IaC project. This skill orchestrates the following individual skills in order.

It also carries the OpenTofu-specific gates as opt-in components: `lint`,
`tftpl`, and `security`. This skill replaces `/setup-tofu-lint`,
`/setup-tftpl-lint`, and `/setup-iac-security`. Each component keeps its former
procedure, hook ids, script names, and generated file names, so repositories
set up by the former skills stay compatible.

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

## Prerequisites

- A full project setup expects a Nix flake project. Step 1 adds the
  `git-hooks.nix` infrastructure that every later step depends on.
- The `lint` and `security` components add hooks to `flake.nix`.
  `git-hooks.nix` must be integrated in `flake.nix`. In a component-only run,
  if it is not, tell the user to run `/setup-local-quality-loop components=git-hooks` first.
- The `tftpl` component needs `tofu` or `terraform` in the environment and a
  variables JSON file for template rendering. It supports both Nix
  `git-hooks.nix` and pre-commit local hooks.
- Each reference lists the full prerequisites of its component. Check them
  before applying that component.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `lint` | OpenTofu code quality hooks (tofu fmt, hclfmt, tflint, backend-free tofu validate) with `.tofu-root-modules`, provider locks, and bounded provider constraints | [lint.md](references/lint.md) |
| `tftpl` | `templatefile()` rendering check for `.tftpl` files with the `tftpl-validate` hook, `scripts/tftpl-validate.sh`, and `tftpl.vars.json` | [tftpl.md](references/tftpl.md) |
| `security` | IaC security scanning hooks (tfsec, trivy) | [security.md](references/security.md) |

Templates live in `assets/<component>/`.

## Arguments

**The argument `$ARGUMENTS` is optional** and may provide:

- `components=...`: a comma-separated list of the component names above.
- a comma-separated list of allowed commitlint scopes, such as
  `ci,deps,docs,envs,modules,nix,scripts,security,tooling`. If no scope list is
  given, run `/setup-local-quality-loop components=commitlint` without explicit scopes so it can infer the
  repository taxonomy.
- `engine=...`, `vars_file=...`, `console_dir=...`: `key=value` pairs for the
  `tftpl` component.

Example: `/setup-tofu-project components=tftpl engine=tofu vars_file=tftpl.vars.json`

A bare comma-separated list is always a commitlint scope list, never a
component list. It keeps the meaning it had before the components were added.

The `key=value` pairs keep the meaning they had in `/setup-tftpl-lint`. Pass
them to the `tftpl` component unchanged; [tftpl.md](references/tftpl.md)
defines how to read them and the defaults when they are omitted. The `lint` and
`security` components take no arguments.

`components=...` also selects the kind of run:

- Without `components=...`: full project setup. Run every step of the
  Execution Order below. This is what `/setup-tofu-project` always did.
- With `components=...`: component-only run. Apply only the listed components
  and skip the steps that run other skills. This is what `/setup-tofu-lint`,
  `/setup-tftpl-lint`, and `/setup-iac-security` did on their own.

If a commitlint scope list is given in a component-only run, report that
`/setup-local-quality-loop components=commitlint` is not part of that run and ask. If `engine=...`,
`vars_file=...`, or `console_dir=...` is given and the `tftpl` component is not
selected, report it and ask.

## Component Selection

Every component is opt-in. Read `$ARGUMENTS`.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly.

- `lint`, `security`: propose these by default. They are the OpenTofu gates
  that `/setup-tofu-project` applied before the components were added.
- `tftpl`: propose when the repository has `.tftpl` files, or already has
  `scripts/tftpl-validate.sh` or a `tftpl-validate` hook.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

## Execution Order

Apply each skill or component in the following order. For each skill step, follow the instructions defined in that skill. For each component step, read its reference file and follow that procedure. If a step's prerequisites are already satisfied (e.g. hooks already exist), skip the redundant parts but still verify correctness.

In a component-only run, apply only steps 6 to 8, and only for the listed
components. In a full project setup, skip the component steps that were not
selected.

### Step 1: `/setup-local-quality-loop components=git-hooks`
Add `git-hooks.nix` infrastructure to `flake.nix` (input, helpers, devShell wiring).

### Step 2: `/setup-nix-flake components=lint`
Add Nix lint hooks (nixfmt, statix, deadnix) and `nix fmt` formatter output.

### Step 3: `/setup-local-quality-loop components=shell`
Add shell script linting (shellcheck, shfmt).

### Step 4: `/setup-local-quality-loop components=file-hygiene`
Add file quality checks (editorconfig, whitespace, large files, data format validation, markdownlint, typos).

### Step 5: `/setup-local-quality-loop components=secrets`
Add secret detection (gitleaks, ripsecrets, detect-aws-credentials, detect-private-keys).

### Step 6: `lint` component
Read [lint.md](references/lint.md).
Add OpenTofu code quality hooks (tofu fmt, hclfmt, tflint, tofu validate).

### Step 7: `tftpl` component
Read [tftpl.md](references/tftpl.md).
Add the `tftpl-validate` hook, `scripts/tftpl-validate.sh`, and `tftpl.vars.json`, using the `key=value` pairs from `$ARGUMENTS` when given.

### Step 8: `security` component
Read [security.md](references/security.md).
Add IaC security scanning (tfsec, trivy).

### Step 9: `/setup-local-quality-loop components=commitlint`
Add commitlint with Conventional Commits rules, git hooks, and CI enforcement.
Pass the commitlint scope list from `$ARGUMENTS` through only when explicit scopes were provided; otherwise let
`/setup-local-quality-loop components=commitlint` infer and optimize scopes from the repository layout.

### Step 10: `/setup-nix-flake components=ci-lint`
Generate `.github/workflows/lint.yml` from the flake.nix hook configuration using Determinate Systems actions.

### Step 11: `/setup-github-guardrails tofu-infra`
Normalize workflow names, job names, permissions, required-check recommendations, and Action pinning
against the OpenTofu infrastructure profile.

## After Completion

Summarize what was set up, including which components were applied and which were skipped, and list any required config files the user needs to create:
- `.editorconfig`

Only list files that do not already exist in the project root.

Also mention these optional override files if they do not exist and the project would benefit from custom rules:
- `.markdownlint.json` — markdownlint uses defaults when this is missing
- `.typos.toml` — typos uses defaults when this is missing

Also summarize any remaining reproducibility gaps:
- root modules missing `.terraform.lock.hcl`
- provider constraints with no upper bound
- lint workflows that skip local hooks in CI
- GitHub Actions left on mutable tag references
- deploy/apply workflows that bypass the required lint gate

## Important Notes

- Each step is idempotent — if hooks or config already exist, they are skipped, not duplicated.
- The execution order matters: `/setup-local-quality-loop components=git-hooks` must run first as all other skills depend on it.
- `/setup-nix-flake components=ci-lint` must run after all hooks are in place because it reads the final hook configuration to generate CI.
- `/setup-github-guardrails` must run after workflows exist so it can normalize the hosted enforcement surface.
- The `lint`, `tftpl`, and `security` components must run before `/setup-nix-flake components=ci-lint` for the same reason: each one adds hooks.
- After a component-only run, list only what the applied components need. The config-file and reproducibility lists above belong to a full project setup.
- This skill is designed for OpenTofu IaC projects. For application projects with different language tooling, use the individual skills selectively instead.

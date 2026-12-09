# Setup OpenTofu Project

Set up the quality gates of an OpenTofu infrastructure repository: formatting,
linting, validation, security scanning, secret detection, commit message
enforcement, and CI. A full run applies the shared setup skills in order
together with the OpenTofu gates. The OpenTofu gates are opt-in components
(`lint`, `tftpl`, `security`) that can also be applied on their own.

The policy these gates implement is `rules/linter-policy-terraform.md`.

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

- The project is a Nix flake project. If `flake.nix` does not exist, stop and
  tell the user to run `setup-nix-flake` first. Do NOT create `flake.nix` here.
- The `lint` and `security` components add hooks to `flake.nix`, so
  `git-hooks.nix` must be integrated there. A full run does that in step 1. In
  a component-only run, if it is missing, stop and tell the user to run
  `setup-local-quality-loop components=git-hooks` first.
- The `tftpl` component also works without Nix, through a pre-commit local
  hook.
- Each reference lists the full prerequisites of its component. Check them
  before applying that component.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `lint` | Check-only hooks `tofu-format`, `hclfmt`, `tflint`, and `tofu-validate-no-backend`, with `.tflint.hcl`, `.tofu-root-modules`, and committed provider locks | [lint.md](references/lint.md) |
| `tftpl` | `templatefile()` rendering check for `.tftpl` files: the `tftpl-validate` hook, `scripts/tftpl-validate.sh`, and `tftpl.vars.json` | [tftpl.md](references/tftpl.md) |
| `security` | The `trivy-config` hook, which blocks on HIGH and CRITICAL misconfigurations, with reasoned ignores in `.trivyignore.yaml` | [security.md](references/security.md) |

Templates live in `assets/<component>/`.

## Arguments

Skill arguments are optional and may provide:

- `components=...`: a comma-separated list of the component names above.
- a comma-separated list of allowed commitlint scopes, such as
  `ci,deps,docs,envs,modules,nix,scripts,security,tooling`.
- `vars_file=<path>`: the shared variables file of the `tftpl` component.
  [tftpl.md](references/tftpl.md) defines it.

Examples:

- `setup-tofu-project`
- `setup-tofu-project ci,deps,docs,modules,nix,security`
- `setup-tofu-project components=tftpl vars_file=tftpl.vars.json`

A bare comma-separated list is always a commitlint scope list, never a
component list.

### Run mode

`components=...` decides the kind of run. This is the only place that rule is
defined:

- **Full project setup** (no `components=...`): run every step of the
  Execution Order. The components are chosen as described in Component
  Selection.
- **Component-only run** (`components=...` given): apply only the listed
  components, steps 6 to 8, and none of the steps that run other skills.

So `setup-tofu-project components=lint,security` adds only those two sets of
hooks, while `setup-tofu-project` with `lint` and `security` confirmed also
sets up the shared hooks, commitlint, CI, and guardrails.

In a component-only run, a commitlint scope list has no effect. Report it and
ask. In either mode, if `vars_file=...` is given and `tftpl` is not selected,
report it and ask.

## Component Selection

Every component is opt-in. Read the skill arguments.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly.

- `lint`, `security`: propose these by default. They are the core OpenTofu
  gates.
- `tftpl`: propose when the repository has `.tftpl` files, or already has
  `scripts/tftpl-validate.sh` or a `tftpl-validate` hook.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

## Execution Order

For a skill step, follow that skill's instructions. For a component step, read
its reference file and follow that procedure. If a step's result already
exists, do not duplicate it, but still check that it is correct.

| Step | Run | Adds |
|---|---|---|
| 1 | `setup-local-quality-loop components=git-hooks` | `git-hooks.nix` input, `pre-commit-check`, and dev shell wiring in `flake.nix` |
| 2 | `setup-nix-flake components=lint` | Nix lint hooks and the `nix fmt` formatter output |
| 3 | `setup-local-quality-loop components=shell` | Shell script lint hooks |
| 4 | `setup-local-quality-loop components=file-hygiene` | File hygiene hooks |
| 5 | `setup-local-quality-loop components=secrets` | Secret detection hooks |
| 6 | `lint` component, [lint.md](references/lint.md) | OpenTofu format, lint, and validate hooks |
| 7 | `tftpl` component, [tftpl.md](references/tftpl.md) | Template rendering check, with `vars_file` from the skill arguments when given |
| 8 | `security` component, [security.md](references/security.md) | Misconfiguration scanning hook |
| 9 | `setup-local-quality-loop components=commitlint` | Commit message rules and git hooks; its CI steps are written by step 10 |
| 10 | `setup-nix-flake components=ci-lint` | `.github/workflows/lint.yml`, generated from the hook configuration |
| 11 | `setup-github-guardrails tofu-infra` | Workflow names, permissions, required checks, and Action pinning for the OpenTofu infrastructure profile |

Skip steps 6 to 8 for components that were not selected.

In step 9, pass the commitlint scope list from the skill arguments only when one
was
given. Otherwise run the step without explicit scopes so that it infers them
from the repository layout.

The order matters:

- Step 1 must run first. Every later step adds to what it creates.
- The `lint`, `tftpl`, and `security` components must run before `setup-nix-flake components=ci-lint`,
  because step 10 reads the final hook configuration to generate CI.
- Step 11 must run after the workflows exist.

## After Completion

Say which steps and components were applied and which were skipped.

List the required config files that are still missing. Each gate below fails
until its file exists:

- `.editorconfig` (file hygiene, full project setup only)
- `.tflint.hcl` (`lint`)
- `.tofu-root-modules`, and a committed `.terraform.lock.hcl` in every root
  module it lists (`lint`)
- the shared variables file, `tftpl.vars.json` by default (`tftpl`)

List only files that do not exist, and only for the steps and components that
were applied.

Also mention these optional override files if they do not exist and the project would benefit from custom rules:
- `.markdownlint.json` — markdownlint uses defaults when this is missing
- `.typos.toml` — typos uses defaults when this is missing

After a full project setup, also summarize any remaining reproducibility gaps:

- root modules without `required_version` or with provider constraints that
  have no upper bound
- root modules that are not listed in `.tofu-root-modules`
- Trivy findings that were ignored, with their statements
- lint workflows that skip local hooks in CI
- GitHub Actions left on mutable tag references
- deploy/apply workflows that bypass the required lint gate

## Important Notes

- Every step is idempotent. Existing hooks and config are checked, not
  duplicated.
- Every hook this skill adds is check-only. Formatters and fixers are run by
  the developer, never by a hook or a CI job.
- No step runs `tofu plan` or `tofu apply`, and none needs cloud credentials.
- For the repository layout (stacks, modules, state boundaries), use
  `setup-iac-structure`. List each executable stack it creates in
  `.tofu-root-modules`.

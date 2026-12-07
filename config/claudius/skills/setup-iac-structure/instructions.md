# Setup IaC Structure

Lay out or migrate the structure of an infrastructure-as-code repository for
OpenTofu/Terraform: directory layout, state boundaries, ownership metadata,
catalogs, and the migration path. The structure comes from opt-in components:
`multicloud` for AWS, Azure, and GCP infrastructure, and `google-workspace` for
Google Workspace and Cloud Identity. This skill replaces
`/setup-multicloud-iac-structure` and `/setup-google-workspace-iac`. Each
component keeps its former procedure, target layout, metadata file names, and
safety rules, so repositories laid out by the former skills stay compatible.

This skill focuses on repository architecture, not linting or CI. For quality
gates, use `/setup-tofu-project` after the structure is in place.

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

- The repository holds, or is about to hold, OpenTofu/Terraform (and for
  `multicloud`, optionally Terragrunt) infrastructure code.
- Neither component needs cloud or directory credentials to create the layout.
  Plans, imports, and state moves need credentials that the user has approved.
  Do NOT run an apply from this skill.
- Each reference lists the full rules of its component. Read it before applying
  that component.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `multicloud` | Corporate multi-cloud, multi-region layout for AWS, Azure, and GCP OpenTofu/Terragrunt repositories: `stacks/<cloud>/` state boundaries, global/regional splits, provider ownership paths, metadata files, deployment catalog, and reusable module placement | [multicloud.md](references/multicloud.md) |
| `google-workspace` | Google Workspace and Cloud Identity layout under `stacks/google-workspace/`: state boundaries, credential policy, identity data policy, group-management modes, and AWS federation separation | [google-workspace.md](references/google-workspace.md) |

Neither component has templates. The layouts are defined in the references.

## Arguments

`$ARGUMENTS` is optional and may provide:

- `components=...`: a comma-separated list of the component names above.
- `new` or `migrate`: whether to create the structure in a new repository or
  migrate an existing one. It applies to every selected component.
- the target clouds and regions for the `multicloud` component, such as
  `aws,gcp` or `aws ap-northeast-1`.
- the domain or customer for the `google-workspace` component, such as
  `example.com`.

Example: `/setup-iac-structure components=multicloud new aws,gcp`

`new|migrate`, the target clouds and regions, and the domain or customer keep
the meaning they had in `/setup-multicloud-iac-structure` and
`/setup-google-workspace-iac`. Pass them to the selected component unchanged.
A bare comma-separated list is never a component list.

If `new` or `migrate` is omitted, infer it from the repository: use `migrate`
when stack roots, backend configuration, or managed objects already exist, and
`new` otherwise. Report the assumption.

If both components are selected and it is unclear which component a value
belongs to, report it and ask.

## Steps

### 1. Select the components

Every component is opt-in. Read `$ARGUMENTS`.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly. No component is
proposed without evidence from the repository or the request.

- `multicloud`: propose when the user asked for a directory standard,
  state-boundary model, or migration path for AWS, Azure, or GCP
  infrastructure, or the repository already holds stacks, Terragrunt
  configuration, or provider configuration for those clouds.
- `google-workspace`: propose when the user asked to manage Google Workspace
  domains, Cloud Identity, groups, organizational units, admin roles,
  SAML/OIDC applications, or workspace security settings as code, or the
  repository already holds Google Workspace or Cloud Identity resources.
  Google Cloud platform resources belong to the GCP section of `multicloud`,
  not to this component.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

### 2. Apply the selected components in order

Apply the selected components in the order below. For each one, read its
reference file and follow that procedure. Skip the sections for components that
were not selected.

#### 2.1 `multicloud`

Read [multicloud.md](references/multicloud.md). Create or migrate the
multi-cloud, multi-region layout, using `new|migrate` and the target clouds and
regions from `$ARGUMENTS` when given.

#### 2.2 `google-workspace`

Read [google-workspace.md](references/google-workspace.md). Define the Google
Workspace and Cloud Identity layout, state boundaries, and management modes,
using `new|migrate` and the domain or customer from `$ARGUMENTS` when given.

## After Completion

Give the Completion Summary that each applied component's reference defines.
Also say which components were applied and which were skipped.

## Important Notes

- Both components share the top-level `stacks/`, `modules/`, `catalog/`,
  `docs/`, and `results/` directories. `multicloud` runs first so that
  `stacks/google-workspace/` is added beside the `stacks/<cloud>/` directories
  it created. Do not let one component move or rename paths that the other
  owns.
- Keep the state boundaries of the two components separate. A Google Workspace
  state must not manage cloud account resources, and a cloud stack must not
  manage directory objects.
- Do not move state, import existing objects, or change group membership
  without the migration table and the user approval that the component's
  reference requires.

# `google-workspace` component: Google Workspace and Cloud Identity layout

Define a safe infrastructure-as-code model for Google Workspace and Cloud
Identity: domains, groups, organizational units, admin roles, SAML/OIDC
applications, and workspace security settings. Google Cloud platform resources
belong to the GCP section of the `multicloud` component, not here.

Component `google-workspace` of `/setup-iac-structure`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Core Principles

- Treat the Google Workspace customer, primary domain, and Cloud Identity tenant
  as the top-level ownership boundary.
- Separate identity governance from Google Cloud project infrastructure.
- Keep users, groups, applications, and security policy in separate state
  boundaries unless the repository documents a deliberate reason to combine them.
- Prefer declarative catalogs for intended ownership and membership, but do not
  silently switch existing directories to authoritative management.
- Never manage passwords, recovery channels, backup codes, or one-time secrets
  in state.
- Keep super-admin and break-glass access small, explicit, and manually
  reviewable.
- Make OAuth scopes and domain-wide delegation grants minimal and auditable.

## Provider Selection

No single maintained provider covers all of Google Workspace. Choose a provider
for each object class, and check its status again before you recommend it,
because this changes:

| Object class | Provider | Status |
|---|---|---|
| Groups and group memberships | `hashicorp/google`: `google_cloud_identity_group`, `google_cloud_identity_group_membership` | Maintained. Uses the Cloud Identity API. |
| Organizational units, users, admin roles, role assignments, group settings, domains | `hashicorp/googleworkspace` | Archived by its publisher. The last release is `0.7.0` (June 2022) and it receives no fixes. |

Rules:

- Use `hashicorp/google` wherever it has the resource.
- Do not adopt the archived `hashicorp/googleworkspace` provider for a new
  state without the user's explicit decision. If a repository already uses it,
  pin it exactly (`version = "0.7.0"`) and record the plan to move off it.
- A community fork of that provider is a third-party dependency that receives
  directory admin credentials. Before proposing one, check that it has recent
  releases, that the releases are signed, and that it is published on the
  registry the project uses. Show the user what you found and let the user
  decide. Pin the exact version.
- When no acceptable provider exists for an object class, keep that class
  `catalog-only` (see Existing Directory Safety) instead of forcing it into
  state.
- Record the provider chosen for each object class, with the date and the
  reason, in `docs/identity/provider-decision.md`.

Every root module declares its providers in `versions.tf` with bounded
constraints and commits `.terraform.lock.hcl`, as
`rules/linter-policy-terraform.md` requires.

## Target Layout

Use this shape for new repositories or as a migration target:

```text
stacks/
  google-workspace/
    customers/<customer-id-or-domain>/
      customer.hcl
      global/
        bootstrap/
        domains/
        security/
      identity/
        organizational-units/
        groups/
        group-settings/
        admin-roles/
      applications/
        saml/<application>/
        oidc/<application>/
      devices/
        chrome/
        mobile/

modules/
  google-workspace/
    group/
    saml-app/
    admin-role/

catalog/
  identity/
    groups.yaml
    applications.yaml

docs/
  identity/

results/
```

Create only the directories for object classes that the repository will manage.

The leaf directories are stacks. They follow the Stack File Standard and the
orchestration mode (`terragrunt` or `plain`) that
[multicloud.md](multicloud.md) defines, so the metadata file is `customer.hcl`
with Terragrunt and `customer.yaml` without it. When the `multicloud` component
is not applied, use `plain` unless the repository already uses Terragrunt.

Use provider-native identifiers in state and metadata:

- `customer_id`
- `primary_domain`
- `domain`
- `org_unit_path`
- `group_email`
- `application_id`

## State Boundary Guidance

Use separate root modules for:

- bootstrap provider access, delegated service accounts, and audit-only data
  sources
- domains and customer-wide settings
- organizational units
- groups and group settings
- group memberships when the membership set is large or imported
- admin roles and role assignments
- SAML or OIDC applications
- Chrome, mobile, or endpoint device policy

Do not combine all Google Workspace resources into one state for convenience.
Directory-wide changes can be high blast-radius, and plans become hard to
review.

## Existing Directory Safety

Before adopting an existing Google Workspace object:

1. Export or inspect the current object and its owners.
2. Decide whether the resource will be authoritative or additive.
3. Show the user the proposed import and management mode.
4. Ask the user before changing membership, admin role bindings, app assignment,
   or security policy.

For groups, explicitly classify each group:

- `authoritative`: the configuration owns the full membership set.
- `additive`: the configuration manages only selected members or settings.
- `catalog-only`: the catalog records intent, and nothing applies membership.

Do not convert a group to authoritative management unless the user approves the
complete membership source of truth.

## Identity Data and Artifact Policy

Treat Google Workspace exports, group membership lists, admin role assignments,
application assignments, and plan output as identity and access data even when
they are not credentials.

- Do not commit raw admin exports, user lists, group membership dumps, role
  assignment exports, application assignment exports, or unsanitized plan output
  unless the user explicitly approves committing that exact artifact.
- Commit `catalog/identity/` files only after the user confirms they are the
  intended source of truth and they have been reviewed for personal data and
  authorization exposure.
- Prefer storing raw discovery exports outside the repository, or in an
  encrypted/approved evidence location defined by the repository. If `results/`
  is used, sanitize or mask user emails, external identities, recovery metadata,
  and admin-role bindings before committing.
- Include `data_sensitivity` and `commit_allowed` in migration tables for any
  artifact derived from a live directory.

## Credential and Secret Policy

Keep credentials outside the repository:

- Use environment variables, CI secrets, or a secret manager for provider
  credentials.
- Do not commit service-account keys, OAuth client secrets, delegated admin user
  emails, refresh tokens, or `.tfvars` files containing sensitive values.
- Prefer short-lived or centrally rotated credentials where the provider and CI
  platform support them.
- Keep domain-wide delegation scopes minimal and document why each scope is
  required.

Provider configuration should read credential material from the environment or
from sensitive variables supplied by CI. Do not hard-code credentials in
`providers.tf`.

## AWS and External IdP Integration

When Google Workspace or Cloud Identity federates users into AWS:

- Keep the Google Workspace SAML/OIDC application in a Google Workspace app
  state boundary.
- Keep AWS IAM Identity Center, IAM roles, account assignments, and permission
  sets in AWS infrastructure state.
- Connect the two through explicit catalog metadata such as app name, entity ID,
  ACS URL, group mapping, and owner.
- Do not let a Google Workspace state mutate AWS account assignments directly.

This keeps identity application configuration separate from cloud account
authorization.

## Migration Workflow

1. Inventory existing domains, OUs, groups, admin roles, applications, and
   high-risk security settings.
2. Produce a migration table with `object`, `current_owner`, `target_state`,
   `management_mode`, `import_command`, `data_sensitivity`, `commit_allowed`,
   and `risk`.
3. Import one object class at a time.
4. Run plans with read-only review first and confirm destructive diffs before
   apply.
5. Move membership-heavy resources last, after the source of truth is clear.

Store only sanitized reproducible command output in `results/`. Store raw
identity exports outside the repository unless the user explicitly approves a
repository location.

## Validation

For each root module:

1. Run `tofu fmt -check -diff`.
2. Run `tofu init -backend=false -lockfile=readonly`, then `tofu validate`.
   This needs a committed `.terraform.lock.hcl`. Create it first if it is
   missing.
3. Run a plan only with approved credentials and the intended state backend.

Linting and security scanning are not repeated here. Tell the user to run
`/setup-tofu-project` for those gates, and to list each root module in
`.tofu-root-modules` so that its `tofu-validate-no-backend` hook covers steps 1
and 2. If the hooks are already installed, run them instead.

Do not run an apply until the user has reviewed the import and management-mode
table for existing objects.

## Completion Summary

When finished, report:

- state boundaries created or changed
- the provider chosen for each object class, and any archived or third-party
  provider in use
- existing objects imported or left unmanaged
- authoritative vs additive group-management choices
- identity/access artifacts committed, sanitized, or kept outside the repository
- domain-wide delegation scopes and credential assumptions
- validation commands run
- remaining high-risk manual approvals

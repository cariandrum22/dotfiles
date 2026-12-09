# `multicloud` component: multi-cloud, multi-region layout

Create or migrate an infrastructure repository into a standard layout for AWS,
Azure, and GCP, with one state per stack and an explicit split between global
and regional resources.

Component `multicloud` of `setup-iac-structure`. The Existing Configuration Policy in
the skill's `SKILL.md` applies to every step below.

In this file, "the skill arguments" means the remaining arguments without the
`components=...` token.

## Core Principles

- `stacks/` contains execution units. One stack is one root module and one state.
- `modules/` contains reusable modules and must not own backend state.
- Cloud provider ownership is explicit under `stacks/<cloud>/`.
- Region is a first-class rollout and state axis, not only a tag or local variable.
- Separate `global/` stacks from `regions/<provider-region>/` stacks.
- Paths use provider-native region names such as `ap-northeast-1`, `japaneast`, and
  `asia-northeast1`.
- Resource names may use short region codes, but path names and tags use full region names.
- Environment and region metadata must be explicit in a metadata file or in variables. Do not
  infer them with fragile path regexes when writing new structure.
- One state should not manage resources in multiple regions unless the resource is genuinely global
  or a deliberate traffic-policy/control-plane stack.
- Application intent belongs in a deployment catalog; provider stacks remain the source of truth for
  provider-owned resources.

## Orchestration Mode

Terragrunt is an option, not a requirement. The directory layout is the same in
both modes. Choose one mode for the whole repository and record it in
`docs/infrastructure-as-code/directory-structure.md`:

- **`terragrunt`**: use it when the repository already has `terragrunt.hcl`
  files or the user asks for Terragrunt. Each stack has a `terragrunt.hcl`
  that generates the backend configuration and reads the metadata files.
  Metadata files are `<boundary>.hcl`.
- **`plain`**: OpenTofu only. This is the default for a new repository when
  the user has not asked for Terragrunt. Each stack is a self-contained root
  module with its own `backend.tf`. Metadata files are `<boundary>.yaml`, and
  a stack reads them explicitly, for example
  `yamldecode(file("${path.module}/../../account.yaml"))`.

Do not convert a repository from one mode to the other as part of a layout
migration. That is a separate change with its own state-migration plan.

## Target Layout

Use this shape for new repositories and as the migration target for existing ones. Metadata files
are shown with the `terragrunt` extension; in `plain` mode they end in `.yaml`.

```text
stacks/
  aws/
    accounts/root/<OU>/<Account>/
      account.hcl
      global/<component>/
      regions/<aws-region>/<component>/
    modules/

  azure/
    tenants/<tenant>/
      tenant.hcl
      global/<component>/
      subscriptions/<subscription-or-landing-zone>/
        subscription.hcl
        global/<component>/
        regions/<azure-region>/<component>/
    modules/

  gcp/
    organizations/<org>/
      organization.hcl
      global/<component>/
      folders/<folder>/
      projects/<project>/
        project.hcl
        global/<component>/
        regions/<gcp-region>/<component>/
    modules/

  google-workspace/        # owned by the `google-workspace` component

modules/
  _naming/
  aws_name_adapter/
  azure_name_adapter/
  gcp_name_adapter/

catalog/
  applications/<application>/<environment>.yaml
  regions/<cloud>/<region>.yaml

docs/
  infrastructure-as-code/

results/
```

`stacks/google-workspace/` is not created by this component. It is listed so
that both components agree on where it goes. Agent working notes are not part
of the layout; `rules/intermediate-artifacts-policy.md` says where they go.

## Stack File Standard

For each executable stack, prefer this minimum file set:

```text
terragrunt.hcl          # `terragrunt` mode
backend.tf              # `plain` mode
README.md
versions.tf
providers.tf
locals.tf
variables.tf
outputs.tf
.terraform.lock.hcl
```

Add domain files only when needed:

```text
network.tf
security.tf
iam.tf
dns.tf
observability.tf
data.tf
```

- `versions.tf` holds the `terraform` block: `required_version` with an upper bound, and
  `required_providers` with a bounded constraint for each provider. `providers.tf` holds the
  `provider` blocks.
- Commit `.terraform.lock.hcl` in every stack.
- Name `.tf` files in lowercase, after the domain they hold. Use one word where one is enough
  (`network.tf`) and kebab-case for more (`private-dns.tf`). Use kebab-case for stack directories
  and snake_case for identifiers inside the code.
- Generated files may be committed only when the repository documents them as committed generated
  artifacts.

`rules/linter-policy-terraform.md` states the pinning rules in full.

## Required Metadata Files

Create metadata files at durable ownership boundaries. The extension is `.hcl` in `terragrunt` mode
and `.yaml` in `plain` mode:

- `account` for AWS accounts.
- `tenant` for Azure tenants.
- `subscription` for Azure subscriptions or landing zones.
- `organization` for GCP organizations.
- `project` for GCP projects.
- `region` in each `regions/<region>/` directory when multiple regional stacks share the same
  region.
- `environment` only when environment is not already encoded by account, subscription, project,
  or catalog boundary.

Metadata should contain explicit values such as `cloud`, `environment`, `region`, `region_code`,
`account_name`, `subscription_name`, or `project_id`. Avoid deriving critical values solely from
directory names inside reusable logic.

## Global vs Regional Classification

Place these under `global/`:

- AWS Organizations, IAM Identity Center, account vending, SCPs, global IAM policy.
- Public Route53 hosted zones, registrar integration, DNSSEC governance.
- Azure Entra ID, management groups, tenant-wide policy.
- GCP organization policy, folder policy, IAM federation, project factory.
- Cross-region traffic policy where the policy itself is global.

Place these under `regions/<region>/`:

- VPC/VNet/VPC Network, subnets, route tables, TGW, Cloud WAN, peering, NAT, firewall.
- Compute, Kubernetes, databases, load balancers, private DNS resolvers, regional logs.
- FreeIPA replicas, RADIUS servers, VPN/remote-access edges, maintenance paths.
- Region-local observability and data-event logging.

If a stack contains both global and regional resources, split it before adding another region unless
the user explicitly accepts a temporary migration state.

## Deployment Catalog

Use `catalog/` to describe desired application placement without making it a provider state
boundary.

Recommended minimum:

```text
catalog/
  applications/<app>/<environment>.yaml
  regions/aws/<aws-region>.yaml
  regions/azure/<azure-region>.yaml
  regions/gcp/<gcp-region>.yaml
```

Application catalog files should describe:

- target clouds and regions
- environment
- owning team or service
- dependency order
- provider stack paths
- data residency constraints
- active/passive or active/active policy

Provider stacks may consume catalog data only through explicit variables or generated configuration
committed by the user. Do not create hidden coupling.

## Validation

Validate a stack without touching its backend:

1. `tofu fmt -check -diff -recursive .`
2. In each stack that has a committed lock file:
   `tofu init -backend=false -lockfile=readonly`, then `tofu validate`.
3. Run a plan only with the intended backend, after the user has confirmed the credentials and the
   state ownership.

`setup-tofu-project` turns steps 1 and 2 into hooks, together with linting and security scanning.
Its `tofu-validate-no-backend` hook validates the stacks listed in `.tofu-root-modules`, so add
each executable stack to that file. If the hooks are already installed, run them instead of the
commands above.

## Migration Workflow

1. Inspect the current repository before editing.
   - List existing stack roots and backend keys.
   - Identify cloud, account/subscription/project, environment, region, and component.
   - Identify stacks that mix global and regional resources.
   - Identify the orchestration mode in use.

2. Produce a migration map.
   - Use a table with `current_path`, `target_path`, `state_key`, `classification`, and
     `migration_risk`.
   - Store reproducible command output in `results/`.

3. Create the target skeleton first.
   - Add metadata files and README files.
   - Do not move real state in the same step as the first skeleton creation unless the user
     explicitly requested a one-shot migration.

4. Move one state boundary at a time.
   - Back up remote state or confirm backend versioning before changing backend keys.
   - Prefer keeping backend keys stable during directory-only moves.
   - When backend keys must change, use the tool's supported state migration flow and verify state
     resource addresses before and after.

5. Update dependencies.
   - Replace hard-coded paths with explicit dependency outputs.
   - Avoid regional stacks directly mutating global traffic or DNS policy unless they are the
     designated global policy stack.
   - Update `.tofu-root-modules` when a stack path changes.

6. Validate each wave as described in Validation.
   - The expected plan for pure directory moves is no infrastructure change.

## New Repository Workflow

For a new repository:

1. Determine the target clouds from the skill arguments or the user's request. If the target clouds are
   unclear, ask before creating cloud-specific directories. Do not create `stacks/aws`,
   `stacks/azure`, or `stacks/gcp` for clouds outside the confirmed scope.
2. Choose the orchestration mode. Use `plain` unless the user asked for Terragrunt.
3. Create only the selected `stacks/<cloud>` directories, plus `modules`, `catalog`, `docs`, and
   `results`.
4. Add provider-specific `modules/` directories only when provider-specific modules exist.
5. Add `_naming` and provider adapter modules only for selected clouds that need shared naming.
6. Add region catalog files only for governed regions in the selected clouds.
7. Add a short `docs/infrastructure-as-code/directory-structure.md` describing the orchestration
   mode, the state boundary, and the global/regional rules.
8. Tell the user to run `setup-tofu-project` for the quality gates, and to list each executable
   stack in `.tofu-root-modules`.

## Safety Rules

- Do not collapse all regions for one application into one state.
- Do not use `global/` for resources that are provider-regional only.
- Do not create empty placeholder project directories unless the repository has a documented
  inventory reason. An empty stack directory also fails validation once it is listed in
  `.tofu-root-modules`.
- Do not move or rename state files without an explicit migration table.
- Do not place dumps, backups, or one-off exports at repository root. Use `results/` for
  reproducible command output and a documented archive location for retained historical data.
- Do not delete old paths until the new stack has been planned and dependencies have been updated.

## Completion Summary

When finished, report:

- orchestration mode
- directories created or moved
- state boundaries changed
- global/regional splits introduced
- catalog files added
- validation commands run
- stacks not yet listed in `.tofu-root-modules` or without a lock file
- remaining migration risks

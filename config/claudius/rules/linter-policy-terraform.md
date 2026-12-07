## Linter and Formatter Configuration Policy - Terraform

> This document extends `linter-policy-common.md`. It covers the Terraform language as run
> by **OpenTofu**, which is the default CLI, and by Terraform (see "Terraform" at the end).
> The file keeps its name because the language, the file extensions, and most tools are
> shared. To apply it to a repository, run the `/setup-tofu-project` skill; this file states
> what is required and why. For the repository layout, see `/setup-iac-structure`.

### Required Tools

1. **tofu fmt** (REQUIRED - Formatter)
   - Check: `tofu fmt -check -diff -recursive .` (exits 3 when a file is not formatted)
   - Fix, by the developer only: `tofu fmt -recursive .`
   - Accepts `.tf`, `.tofu`, `.tfvars`, `.tftest.hcl`, and `.tofutest.hcl` files, and
     rejects any other extension

2. **hclfmt** (REQUIRED when the repository has other `.hcl` files)
   - Formats HCL that `tofu fmt` does not accept, such as Terragrunt files and
     `.tflint.hcl`
   - Check: run `hclfmt -check <file>` and compare its output with the file. Without
     `-check`, `hclfmt` exits 0 on a file it cannot parse.
   - Fix, by the developer only: `hclfmt -w <file>`

3. **tflint** (REQUIRED - Linter)
   - Check: `tflint --config "$PWD/.tflint.hcl" --recursive`
   - One `.tflint.hcl` at the repository root. `--recursive` otherwise reads a separate
     config in each directory.
   - File arguments are not supported (`tflint main.tf` is an error). A wrapper that lints
     one file with `--chdir` and `--filter` checks only that file.
   - `tflint` does not read `.tofu` files. Keep configuration in `.tf` files, so that every
     file is linted.

4. **tofu validate** (REQUIRED - Validation)
   - Check, for each root module:
     `tofu init -backend=false -lockfile=readonly && tofu validate`
   - `-backend=false` keeps validation away from remote state and credentials.
     `-lockfile=readonly` fails when the lock file does not match the configuration,
     instead of rewriting it.
   - `tofu validate` succeeds on an empty directory and fails without `init` when a
     provider is required. Validate an explicit list of root modules
     (`.tofu-root-modules`) and reject a listed directory that has no configuration.

5. **Trivy** (REQUIRED - Security Scanner)
   - Check: `trivy config --misconfig-scanners terraform --severity HIGH,CRITICAL
     --exit-code 1 .`
   - Trivy is the only scanner. Do NOT add `tfsec`: its maintainers direct users to
     Trivy, which contains the same engine, so both tools report the same findings. Do NOT
     add Checkov by default: it duplicates most findings and brings a second ignore
     mechanism. Add it only for a compliance requirement that Trivy does not cover.

6. **templatefile() rendering check** (REQUIRED when the repository has `.tftpl` files)
   - Render each template with `templatefile()` in `tofu console`, in an empty directory,
     and discard the output.

Secret detection is required by the common policy and is not repeated here.

### Check-only Gates

Hooks and CI jobs only check. They never run `tofu fmt` without `-check`, `hclfmt -w`,
`tflint --fix`, or an `init` that may rewrite `.terraform.lock.hcl`. They never run
`tofu plan` or `tofu apply`, and they need no cloud credentials.

A gate that exits zero must have checked something. Each of these must fail:

- no `.tflint.hcl`, or a plugin that `.tflint.hcl` declares but that is not installed
- no root-module list, an empty list, or a listed root with no configuration or no
  `.terraform.lock.hcl`
- no tracked `.tf` file for the linter or the scanner (both exit 0 on an empty tree)
- a `.tofu` file that the linter would skip
- an HCL file that does not parse

### Version Pinning

- **Tools**: `opentofu`, `tflint`, `hclfmt`, and `trivy` come from the project's Nix flake,
  so `flake.lock` pins them for the hook, CI, and the developer. Do not install them
  another way.
- **Language version**: every root module sets `required_version` with an upper bound.
- **Providers**: every provider is declared in `required_providers` with a bounded
  constraint (`~>` or an explicit upper bound). A bare `>=` is not allowed.
- **Lock file**: every root module commits `.terraform.lock.hcl`, with hashes for each
  platform that runs it (`tofu providers lock -platform=linux_amd64
  -platform=darwin_arm64`). A provider upgrade is a reviewed change to that file, made with
  `tofu init -upgrade`.
- **Modules**: a registry module sets `version`. A Git module pins a tag or a commit.

```hcl
terraform {
  required_version = ">= 1.8.0, < 2.0.0"

  required_providers {
    aws = {
      source  = "hashicorp/aws"
      version = "~> 6.0"
    }
  }
}
```

The numbers above are an example. Use the versions the project runs.

### TFLint Configuration

`.tflint.hcl` at the repository root:

```hcl
tflint {
  required_version = ">= 0.50"
}

config {
  call_module_type = "local"
}

plugin "terraform" {
  enabled = true
  preset  = "recommended"
}

rule "terraform_comment_syntax" {
  enabled = true
}

rule "terraform_documented_outputs" {
  enabled = true
}

rule "terraform_documented_variables" {
  enabled = true
}

rule "terraform_naming_convention" {
  enabled = true
  format  = "snake_case"
}

rule "terraform_unused_required_providers" {
  enabled = true
}
```

- The `recommended` preset includes `terraform_required_version`,
  `terraform_required_providers`, `terraform_typed_variables`,
  `terraform_unused_declarations`, `terraform_module_pinned_source`, and
  `terraform_module_version`, which enforce the pinning rules above.
- `terraform_standard_module_structure` is not enabled. It requires `main.tf`,
  `variables.tf`, and `outputs.tf` in every module, which a stack split into domain files
  does not have.
- Add the ruleset of each cloud provider the repository uses. Prefer a ruleset packaged
  by Nix (`pkgs.tflint.withPlugins`), declared as `plugin "aws" { enabled = true }` with
  no `version` or `source`. For a ruleset that Nix does not package, declare an exact
  `version` and `source` and run `tflint --init` before the linter, locally and in CI.
- Disable a rule only with a comment that gives the reason.

### Security Scanning Policy

- HIGH and CRITICAL findings block. MEDIUM and LOW findings do not block; review them from
  time to time with `trivy config --misconfig-scanners terraform --severity MEDIUM,LOW .`
- The scan uses the checks embedded in the pinned Trivy binary (`--skip-check-update` with
  an empty cache), so the result does not depend on the network or on the day it runs.
  New checks arrive with a flake update.
- The policy is set on the command line of the hook. A `trivy.yaml` in the repository is
  not read (`--config ""`), so it cannot lower the severity or the exit code.
- Every ignore is an entry in `.trivyignore.yaml` with a `statement` that gives the
  reason. Limit it with `paths`, and set `expired_at` when it waits for a fix:

  ```yaml
  misconfigurations:
    - id: AWS-0107
      paths:
        - "stacks/aws/accounts/root/network/prod/global/bastion/security.tf"
      statement: Ingress is restricted to the office range by the upstream firewall.
      expired_at: 2027-06-30
  ```

- A plain `.trivyignore` file and inline `trivy:ignore` or `tfsec:ignore` comments are
  not allowed. Neither can be checked for a reason.

### Code Conventions

1. **Variables and outputs**: every `variable` has a `type` and a `description`, and every
   `output` has a `description`. Add a `validation` block where the set of valid values is
   known.
2. **Naming**: `snake_case` for every identifier.
3. **Secrets**: never give a secret a default value, never commit a `.tfvars` file that
   holds one, and mark secret variables and outputs `sensitive = true`. A sensitive value
   is still stored in state, so prefer a reference to a secret manager.
4. **State**: use a remote backend with encryption at rest, versioning, and locking. Keep
   the backend configuration in the root module, never in a reusable module.
5. **Root modules and modules**: a reusable module declares `required_providers` but
   configures no provider and no backend.

### CI/CD Integration

CI runs the same hooks as the developer, in the same Nix dev shell:

```bash
nix develop -c pre-commit run --all-files
```

Do not add a separate CI action for each tool. A second installation path has its own
versions and its own configuration, and the results drift apart. When `.tflint.hcl`
declares a plugin with a `source`, run `nix develop -c tflint --init` before the hooks.
`/setup-nix-flake components=ci-lint` generates this workflow.

`tofu init` downloads providers, so the validation hook needs network access and cannot
run in a build sandbox that has none.

### Terraform

For a repository that runs Terraform instead of OpenTofu:

- Replace `tofu` with `terraform` in the commands above. `fmt -check -diff`,
  `init -backend=false -lockfile=readonly`, `validate`, and `providers lock -platform=...`
  take the same flags.
- Terraform does not load `.tofu` and `.tofutest.hcl` files, and `terraform fmt` rejects
  them.
- `tflint`, `hclfmt`, and Trivy apply unchanged.
- `/setup-tofu-project` generates hooks that call `pkgs.opentofu`. Change the package in
  those hooks. `pkgs.terraform` has an unfree license in nixpkgs, so the flake must allow
  it explicitly.
- Use one CLI for a root module, in the hooks, in CI, and for plan and apply.

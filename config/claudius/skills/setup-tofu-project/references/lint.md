# `lint` component: OpenTofu format, lint, and validate

Add check-only OpenTofu code quality hooks to the project's `flake.nix`.

Component `lint` of `/setup-tofu-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. The policy behind
these hooks is `rules/linter-policy-terraform.md`.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`. If not, stop and tell the user
  to run `/setup-local-quality-loop components=git-hooks` first.
- Each root module to validate has a committed `.terraform.lock.hcl`
  (step 3 explains how to create one).

## Steps

### 1. Add the hooks to `flake.nix`

Add the hooks from [hooks.nix.template](../assets/lint/hooks.nix.template) into
the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.

| Hook id | What it checks |
|---|---|
| `tofu-format` | `tofu fmt -check -diff` on `.tf`, `.tofu`, `.tfvars`, `.tftest.hcl`, and `.tofutest.hcl` files. These are all the extensions `tofu fmt` accepts. |
| `hclfmt` | Every other `.hcl` file parses and matches `hclfmt` output. It never writes. |
| `tflint` | `tflint --recursive` over the whole repository with the root `.tflint.hcl`. |
| `tofu-validate-no-backend` | `tofu init -backend=false -lockfile=readonly` and `tofu validate` for every directory in `.tofu-root-modules`. |
| `terraform-validate` | Disabled. `tofu-validate-no-backend` replaces it. |

If a hook with the same id already exists, compare it with the template and
follow the Existing Configuration Policy. Two cases need a change, not a skip:

- `tflint.enable = true;` (the `git-hooks.nix` built-in). Its wrapper runs
  `tflint --chdir "$(dirname $1)" --filter "$(basename $1)"`, so it lints only
  the first file that pre-commit passes and ignores the root `.tflint.hcl`.
  Propose replacing it with the template hook.
- A `tofu-format` hook whose `files` pattern is `\.(tf|tfvars)$`. Propose the
  template pattern so that `.tofu` and test files are checked.

The hooks get their tools from `pkgs` (`pkgs.opentofu`, `pkgs.tflint`,
`pkgs.hclfmt`), so `flake.lock` pins every tool version. Do not add a version
manager or a host-installed binary.

### 2. Create `.tflint.hcl`

If `.tflint.hcl` does not exist at the repository root, create it from
[tflint.hcl.template](../assets/lint/tflint.hcl.template). The `tflint` hook
fails when the file is missing.

The template enables the bundled `terraform` ruleset with the `recommended`
preset, which includes `terraform_required_version`,
`terraform_required_providers`, `terraform_module_pinned_source`, and
`terraform_module_version`. It adds the documentation, naming, comment, and
unused-provider rules. It leaves out `terraform_standard_module_structure`,
because a stack that splits its code into domain files has no `main.tf`.

Add a provider ruleset for each cloud the repository uses. Do it in one of two
ways, and do not mix them:

- **Nix (preferred).** nixpkgs packages `tflint-ruleset-aws` and
  `tflint-ruleset-google`. In the hook, set
  `tflint = pkgs.tflint.withPlugins (p: [ p.tflint-ruleset-aws ]);` and add
  `plugin "aws" { enabled = true }` to `.tflint.hcl` with no `version` or
  `source`. `flake.lock` pins the ruleset and nothing is downloaded.
- **`tflint --init`.** For a ruleset nixpkgs does not package (for example
  `azurerm`), declare `version` and `source` in the `plugin` block and run
  `tflint --init` before the hook, locally and in CI. Pin an exact `version`.
  `tflint` fails when a declared plugin is not installed, so a missing
  `--init` cannot pass silently.

`tflint` does not read `.tofu` files. The hook fails when the repository tracks
any, so that code is not left unlinted. Keep configuration in `.tf` files.

### 3. Declare root modules and lock their providers

For each root module that CI validates or production applies:

- Add its directory to `.tofu-root-modules`, one path per line. Use `.` for a
  single root at the repository root. Blank lines and `#` comments are allowed.
- Set `required_version` in the `terraform` block, with an upper bound.
- Declare every provider in `required_providers` with a bounded constraint
  (`~>` or an explicit upper bound), not a bare `>=`.
- Commit `.terraform.lock.hcl`. Create it once with `tofu init`, then record
  hashes for every platform that runs the hooks, for example
  `tofu providers lock -platform=linux_amd64 -platform=darwin_arm64`.
- Confirm that `tofu init -backend=false -lockfile=readonly && tofu validate`
  works without cloud credentials.

Do not list a root module until its lock file is committed. Updating a provider
is a deliberate change: run `tofu init -upgrade`, review the lock file diff,
and commit it. Neither a hook nor CI may rewrite the lock file.

Reusable modules are validated through the locked root modules that call them.
Do not list a module-only directory unless it has its own committed lock file.

If a repository holds only reusable modules and validates them elsewhere, set
`TOFU_VALIDATE_ALLOW_NO_LOCKED_ROOTS=1` on the `tofu-validate-no-backend` hook
with an inline comment that names the external validation path. Do not use this
for a repository that has root modules.

### 4. Verify

Run the hooks once and report the result:

```bash
nix develop -c pre-commit run tofu-format --all-files
nix develop -c pre-commit run hclfmt --all-files
nix develop -c pre-commit run tflint --all-files
nix develop -c pre-commit run tofu-validate-no-backend --all-files
```

Report existing findings to the user. Do not reformat or fix code as part of
this component unless the user asks.

## What makes each gate fail

A hook that exits zero has done its work. These cases fail instead of passing
with nothing checked:

- `tflint`: `.tflint.hcl` is missing, a declared plugin is not installed, the
  repository tracks `.tofu` files, or it tracks no `.tf` files.
- `tofu-validate-no-backend`: `.tofu-root-modules` is missing or lists no
  directory, a listed directory does not exist, has no configuration file
  (`tofu validate` succeeds on an empty directory), or has no
  `.terraform.lock.hcl`, or the lock file does not match the configuration
  (`-lockfile=readonly`).
- `hclfmt`: a file does not parse. Without `-check`, `hclfmt` exits zero and
  echoes such a file unchanged.

## Important Notes

- All four hooks are check-only. The developer runs `tofu fmt -recursive` and
  `hclfmt -w` to fix formatting. A hook or CI job never does.
- `tofu validate` needs the providers, so `tofu-validate-no-backend` downloads
  them on each run and needs network access. It uses a temporary `TF_DATA_DIR`
  and an empty `TF_CLI_CONFIG_FILE`, so it never reads a real backend, cached
  `.terraform` state, or host credentials. Set `TF_PLUGIN_CACHE_DIR` to reuse
  downloads.
- `tflint` and `tofu-validate-no-backend` use `pass_filenames = false`, so a
  change in a module still checks the root modules that call it.
- For Terraform instead of OpenTofu, see the "Terraform" section of
  `rules/linter-policy-terraform.md`.

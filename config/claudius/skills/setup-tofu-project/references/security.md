# `security` component: OpenTofu misconfiguration scanning

Add one security scanning hook, `trivy-config`, to the project's `flake.nix`.

Component `security` of `/setup-tofu-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. The policy behind
this hook is `rules/linter-policy-terraform.md`.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`. If not, stop and tell the user
  to run `/setup-local-quality-loop components=git-hooks` first.

## Scanner choice

Trivy is the only scanner. `tfsec` is not added: its maintainers direct users
to Trivy, which contains the same Terraform engine, so running both reports
each finding twice. Checkov is not added either. A second scanner means a
second ignore mechanism and overlapping findings. Add one only when the
repository has a compliance requirement that Trivy does not cover.

## Steps

### 1. Add the hook to `flake.nix`

Add the hook from [hooks.nix.template](../assets/security/hooks.nix.template)
into the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.

The hook runs `trivy config` on the whole repository with:

- `--misconfig-scanners terraform`: it scans OpenTofu and Terraform
  configuration (`.tf`, `.tofu`, and their JSON forms) and nothing else. To scan
  Dockerfiles, Kubernetes manifests, or CloudFormation too, add those scanners
  to the flag deliberately.
- `--severity HIGH,CRITICAL --exit-code 1`: a HIGH or CRITICAL finding blocks.
  MEDIUM and LOW findings do not block and are not printed.
- `--skip-check-update` with an empty cache: Trivy uses the checks embedded in
  the binary that `flake.lock` pins. The scan needs no network, and the set of
  checks changes only when the flake is updated.
- `--config ""`: a `trivy.yaml` in the repository is not read, so it cannot
  lower the severity or the exit code. Change the policy in the hook.

### 2. Migrate earlier hooks

If `flake.nix` already has hooks from an earlier version of this component,
propose these changes and follow the Existing Configuration Policy:

- Remove the `tfsec` hook, any `.tfsec/` configuration, and `tfsec` from CI.
- Replace a `trivy` hook that runs `trivy config --severity
  CRITICAL,HIGH,MEDIUM,LOW` with the template hook. The hook id changes from
  `trivy` to `trivy-config`. Update any `SKIP=` list or CI step that names it.

### 3. Handle existing findings

Run `nix develop -c pre-commit run trivy-config --all-files` and show the user
the findings. For each one, the user chooses to fix it or to record an ignore.
Do not add an ignore that the user has not approved.

Ignores live in `.trivyignore.yaml` at the repository root and nowhere else:

```yaml
misconfigurations:
  - id: AWS-0107
    paths:
      - "stacks/aws/accounts/root/network/prod/global/bastion/security.tf"
    statement: Ingress is restricted to the office range by the upstream firewall.
    expired_at: 2027-06-30
```

- `statement` is required. The hook fails when an entry has none.
- Limit each entry with `paths`. An entry without `paths` hides the check
  everywhere.
- Set `expired_at` on an ignore that waits for a fix.
- Use the id that Trivy prints, such as `AWS-0107`.

The hook also fails when a `.trivyignore` file exists, or when a `.tf` or
`.tofu` file holds an inline `trivy:ignore` or `tfsec:ignore` comment. Neither
form can be checked for a reason.

## What makes the gate fail

- A HIGH or CRITICAL finding that `.trivyignore.yaml` does not cover.
- No tracked `.tf` or `.tofu` file. Trivy reports a clean result for a
  directory with nothing to scan, so the hook rejects that case.
- An ignore without a `statement`, a `.trivyignore` file, or an inline ignore.
- Trivy fails to start or cannot parse `.trivyignore.yaml`.

## Important Notes

- The hook is check-only and uses `pass_filenames = false`.
- `.direnv` and `.terraform` are skipped, so downloaded modules are not
  scanned. Vendored modules elsewhere in the repository are.
- To see the non-blocking findings, run
  `trivy config --misconfig-scanners terraform --severity MEDIUM,LOW .` in the
  dev shell.
- Secret detection is a separate gate:
  `/setup-local-quality-loop components=secrets`.

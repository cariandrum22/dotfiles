## CI Policy - GitHub Actions

> This document extends `ci-policy-common.md`. Read that baseline first. The setup skills
> generate workflows that follow this policy: `/setup-nix-flake components=ci-lint` writes
> the lint workflow, stack skills such as `/setup-rails-project components=ci` write their
> own workflow, and `/setup-github-guardrails` verifies names, permissions, pinning, and
> required checks.

### Workflow Requirements

Every workflow file meets all of the following.

1. **Name.** `CI - <Purpose>` for validation, `Deploy - <Target>` for delivery,
   `Release - <Target>` for publication. Every job that can be a required check has a
   `name:` that is unique across all workflows of the repository; a required check is
   selected by the job name.
2. **Permissions.** A top-level `permissions:` block with `contents: read`. Once one
   permission is listed, all others are `none`. A job that needs more (`id-token: write`
   for OIDC, `security-events: write` for a SARIF upload) declares it at job level.
3. **Pinned actions.** Every `uses:` of an action from another repository is a full
   40-character commit SHA with the release tag in a trailing comment. Resolve it, do not
   write it from memory:

   ```shell
   gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha
   ```

   `@v4`, `@main`, and `@master` are not pins: a tag or branch can be moved to other code.
4. **Checkout.** `persist-credentials: false`, unless a later step of the job pushes or
   fetches with the token. `fetch-depth: 0` only in a job that reads the history.
5. **Timeout.** Every job has `timeout-minutes`.
6. **Concurrency.** A validation workflow cancels the superseded run of a pull request
   and never a run on the default branch:

   ```yaml
   concurrency:
     group: ${{ github.workflow }}-${{ github.ref }}
     cancel-in-progress: ${{ github.event_name == 'pull_request' }}
   ```

7. **Triggers.** Validation runs on `pull_request` and on `push` to the default branch.
   Do NOT use `pull_request_target` or `workflow_run` to build, test, or execute code
   from a pull request: both run with the secrets and the token of the base repository,
   also for a fork. A workflow whose job is a required check has no `paths` or
   `branches` filter; a skipped workflow leaves the required check pending.
8. **Untrusted input.** A value that an outsider controls (pull request title, branch
   name, issue text) is passed to a script through `env:` and read as a shell variable.
   It is never written as `${{ ... }}` inside `run:`.
9. **Check-only and fail-closed.** No step commits, pushes, or runs a fixer. No
   `continue-on-error: true` and no `|| true` on a gating step.

### Lint Workflow

The repo-wide lint workflow is `.github/workflows/lint.yml`, named `CI - Lint`, with one
job named `Lint`. It runs the hooks of the project in the Nix dev shell, so CI uses the
tool versions of `flake.lock`:

```yaml
name: CI - Lint

on:
  pull_request:
  push:
    branches:
      - main

permissions:
  contents: read

concurrency:
  group: ${{ github.workflow }}-${{ github.ref }}
  cancel-in-progress: ${{ github.event_name == 'pull_request' }}

jobs:
  lint:
    name: Lint
    runs-on: ubuntu-latest
    timeout-minutes: 30
    steps:
      - name: Checkout repository
        uses: actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1
        with:
          # The commit range and history scan steps read the whole history.
          fetch-depth: 0
          persist-credentials: false

      - name: Install Nix
        uses: DeterminateSystems/determinate-nix-action@d807decd753207f0fad037e6bef17ded35c92b04 # v3.24.5

      - name: Cache Nix store
        uses: DeterminateSystems/magic-nix-cache-action@84c0677f58dcedf3b91f8223ce36a9ea5b3c84b7 # v15

      - name: Run pre-commit hooks
        run: |
          nix develop -c bash -euo pipefail -c '
            if [ ! -L .pre-commit-config.yaml ]; then
              echo "::error::The dev shell did not generate .pre-commit-config.yaml." >&2
              exit 1
            fi
            pre-commit run --all-files --show-diff-on-failure
          '
```

After the hook step the workflow has, when the matching hooks are enabled:

| Step | Checks | Fails when |
| --- | --- | --- |
| `Lint commit messages (push)` | the commits of the push | a message breaks the commitlint rules; the clone is shallow |
| `Lint commit messages (pull_request)` | every commit of the pull request | a message breaks the rules; the range is empty; the clone is shallow |
| `Lint PR title` | the title, which becomes the squash subject | the title is empty or breaks the rules |
| `Scan git history for secrets` | every commit, with gitleaks | a secret is found; the clone is shallow |

These steps are needed because `pre-commit run --all-files` runs only `pre-commit` stage
hooks and has no staged changes to scan. Their content is owned by the `commitlint` and
`secrets` components of `/setup-local-quality-loop`; do not write variants by hand.

A project without Nix uses the setup action of its language, pinned in the same way, then
a frozen install and the gate commands of the language rule (`linter-policy-*.md`).

### Vulnerability Scanning

Trivy is the scanner for dependencies and configuration. The policy is the one of
`linter-policy-terraform.md`:

- HIGH and CRITICAL findings fail the job. MEDIUM and LOW do not.
- `--scanners vuln,misconfig`. The secret scanner of Trivy stays off; gitleaks is the
  secrets scanner.
- Every ignore is an entry in `.trivyignore.yaml` with a `statement` that gives the reason
  and, when it waits for a fix, an `expired_at` date. An expired entry no longer
  suppresses the finding. A plain `.trivyignore` file is not used.

In a Nix Flake project the scan is a hook or a `run:` step with Trivy from the dev shell:

```yaml
- name: Scan dependencies and configuration with Trivy
  run: >-
    nix develop -c trivy fs --scanners vuln,misconfig --severity HIGH,CRITICAL
    --exit-code 1 --ignorefile .trivyignore.yaml .
```

Without Nix, use the action pinned to a commit and pin the Trivy release as well:

```yaml
- name: Scan dependencies and configuration with Trivy
  uses: aquasecurity/trivy-action@ed142fd0673e97e23eac54620cfb913e5ce36c25 # v0.36.0
  with:
    version: v0.77.0
    scan-type: fs
    scan-ref: .
    scanners: vuln,misconfig
    severity: HIGH,CRITICAL
    exit-code: "1"
    trivyignores: .trivyignore.yaml
```

- `exit-code` must be set. Without it Trivy reports findings and exits 0.
- `.trivyignore.yaml` must exist, if only as an empty file. Trivy stops with an error
  when the named ignore file is missing.
- The vulnerability database is downloaded at run time, so the same commit can fail on a
  later day. That is intended for a vulnerability gate; fix or record the finding.
- Do NOT add a second scanner for the same findings, and do NOT upload results with a
  workflow-level `security-events: write`.

### Keeping Pins Current

Create `.github/dependabot.yml`, or the equivalent Renovate rule:

```yaml
version: 2
updates:
  - package-ecosystem: "github-actions"
    directory: "/"
    schedule:
      interval: "weekly"
```

Review an action update like a dependency update: the SHA and the version comment change
together.

### Local Execution With act

[act](https://github.com/nektos/act) runs a workflow in a local container. Use it to see
that a workflow starts, that its `run:` steps work, and that a gate fails when it should.

```shell
# push event, with a payload that carries `before`, `after`, and the repository
act push -W .github/workflows/lint.yml -e push.json \
  -P ubuntu-latest=catthehacker/ubuntu:act-latest

# pull request event: the payload supplies the title and the base branch
act pull_request -W .github/workflows/lint.yml -e pull_request.json \
  -P ubuntu-latest=catthehacker/ubuntu:act-latest
```

On an arm64 machine add `--container-architecture linux/arm64`.

act is not GitHub. It does not show that a workflow is correct in these respects:

- `permissions` and the token: act has no `GITHUB_TOKEN` scopes and no `id-token`.
- `actions/checkout`: act copies the working tree, with its local refs and without the
  merge commit that GitHub creates for a pull request.
- Caches and artifacts: the cache service of GitHub is absent, so cache actions do
  nothing or warn.
- `concurrency`, required checks, branch protection, and rulesets.
- Runner images: the act images hold fewer tools than GitHub-hosted runners.
- `services:` run as sibling containers; port mapping and health checks can differ.

Do not commit an act secrets file. Do not weaken a workflow to make it run under act.

### Do Not

- Do NOT reference an action by a tag or a branch.
- Do NOT grant write permissions at workflow level.
- Do NOT add a debugging action that opens a remote shell (tmate and similar) to a
  workflow in the default branch.
- Do NOT run a self-hosted runner for a public repository.
- Do NOT cache a directory whose content decides a gate (for example the `output/`
  directory of a strict PureScript build).

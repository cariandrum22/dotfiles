## CI Policy - Common Principles

### Scope

This document states the continuous integration requirements that hold for every CI
provider. The provider documents (`ci-policy-github-actions.md`, `ci-policy-gitlab.md`)
show how to meet them and must not contradict them. The setup skills generate
configuration that follows this policy; when a skill and this document disagree, fix one of
them, do not work around it in a project.

### CI Is Check-Only

- A CI job reports problems. It never rewrites files, commits, or pushes fixes. Formatters
  and auto-fixers are run by the developer; CI runs their check mode (`--check`, `--diff`,
  `--dry-run`).
- CI runs the same commands as the local gate. In a Nix Flake project that is
  `pre-commit run --all-files` inside the dev shell, so that the tool versions are the
  ones of `flake.lock`. Do not install a second, unpinned copy of a tool in CI.
- Do not skip a local hook in CI by default. If a hook cannot run in CI, make it
  deterministic and offline first; a skip needs a written reason next to it.

### Gates Fail Closed

A zero exit code from a tool that did not do its work is not a pass.

- A missing tool, a missing configuration file, an empty set of inputs, and a timeout fail
  the job with a message that names the cause.
- Do not use `continue-on-error`, `allow_failure`, `|| true`, or a warning-only mode on a
  job that gates a merge.
- Checks that read the git history (commit message lint, secret scan) need the full
  history. They fail on a shallow clone; they do not pass because they saw no commits.
- Every job has a timeout.
- A cache must not let a gate pass without checking. Do not cache the output directory of
  a build whose warnings are the gate.

### Pinned Inputs

- Third-party CI code is pinned to an immutable reference: a full commit SHA for a GitHub
  Action, a digest or an exact version tag for a container image, a locked version for a
  tool. `latest`, a branch name, and a major-version tag are not pins.
- The version is written next to the pin, and an update bot (Dependabot or Renovate)
  keeps the pins current.
- Dependencies are installed from the lock file in frozen mode (`npm ci`,
  `bundle install` with a committed `Gemfile.lock`, `cargo ... --locked`,
  `pnpm install --frozen-lockfile`).

### Least Privilege

- The job token has read access to the repository contents and nothing else, unless a
  job states the additional permission it needs.
- Pipelines for changes from outside the repository (forks) get no secrets and no write
  token.
- Never store secrets in repository files. Secrets come from the provider's secret store
  or from short-lived OIDC credentials. Do not print them, and do not pass untrusted text
  (a pull request title, a branch name) into a script by string interpolation; pass it as
  an environment variable.

### Required Checks

Every change is checked before it is merged into a protected branch:

| Check | Tool | Notes |
| --- | --- | --- |
| Repository hooks | the hook set of the project | all files, check-only |
| Commit messages and the change title | commitlint | every commit of the change, and the title that becomes the squash subject |
| Secrets | gitleaks | one scanner; the hook scans staged changes, CI scans the full history |
| Lint, type check, tests | the language rule (`linter-policy-*.md`) | |
| Coverage | `code-coverage-policy.md` | enforced by the test command |
| Vulnerabilities and misconfiguration | Trivy, where the project has something it scans | HIGH and CRITICAL block; ignores are recorded with a reason |

- Do not add a second scanner for the same class of finding. Two tools report the same
  problems and need two ignore lists.
- Lint and static analysis run before integration tests and deployment steps.
- The names of the checks that are required for a merge are stable. Renaming one needs a
  matching change of the branch protection.

### Artifacts and Caches

- Cache keys include the lock file checksum.
- Reports that are needed to understand a failure (test results, coverage, scan output)
  are uploaded even when the job fails, with a retention period.
- Artifacts must not contain secrets.

### Provider Extensions

- GitHub Actions: `ci-policy-github-actions.md`.
- GitLab CI/CD: `ci-policy-gitlab.md`.
- Another provider documents how it meets this baseline before it is used.

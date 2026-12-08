# Setup GitHub Guardrails

Verify and align the GitHub-hosted policy surface of a repository with a
shared quality profile: workflow and job names, token permissions, Action
pinning, triggers, the separation of credentials between execution contexts,
required checks, and the branch-protection assumptions behind them.

**The argument `$ARGUMENTS` is required** and must be one of:

- `rails-monorepo`
- `tofu-infra`
- `polyglot-oss`
- `assured-rust-backend`: `polyglot-oss` plus the workflow, job, and
  required-check names of its own reference

## Ownership

This skill verifies workflows and normalizes their policy surface. It does not
generate a workflow and it does not write CI steps.

| Surface | Owner |
|---|---|
| `.github/workflows/lint.yml` (`CI - Lint`) | `/setup-nix-flake components=ci-lint`, the only writer of the lint workflow |
| Commit message and pull request title steps | `commitlint` component of `/setup-local-quality-loop` |
| Git history secret scan step | `secrets` component of `/setup-local-quality-loop` |
| Stack workflows such as `CI - Rails`, `CI - Rust`, `CI - Lean`, `CI - Kani`, `CI - TLA+`, `CI - Tamarin`, `CI - Assurance` | the stack skill's `ci` component, for example `/setup-rails-project components=ci` or `/setup-kani components=ci` |
| Workflow and job names, `permissions`, Action pinning, triggers, required checks, branch protection | this skill |
| Credential separation check (`scripts/workflow-credentials-check.py`, `.github/credential-contexts.json`) | this skill proposes; the user approves both as protected inputs |
| The `release` environment and the release tag ruleset that `/setup-release-provenance` relies on | this skill proposes; the user decides the reviewers and who may bypass |

When a step that another skill owns is missing or weaker than its template,
report it and name the command that fixes it. Do NOT write the step here.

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

## Profile References

Read the matching quality-profile reference before editing:

- `rails-monorepo`:
  [../setup-quality-profile/references/rails-monorepo.md](../setup-quality-profile/references/rails-monorepo.md)
- `tofu-infra`:
  [../setup-quality-profile/references/tofu-infra.md](../setup-quality-profile/references/tofu-infra.md)
- `polyglot-oss`:
  [../setup-quality-profile/references/polyglot-oss.md](../setup-quality-profile/references/polyglot-oss.md)
- `assured-rust-backend`: the `polyglot-oss` reference, then
  [../setup-quality-profile/references/assured-rust-backend.md](../setup-quality-profile/references/assured-rust-backend.md),
  which takes precedence where the two differ

Extract:

- workflow naming rules
- job display-name rules
- step naming rules
- stable required-check names
- profile-specific permission expectations

## Steps

### 1. Inspect the current GitHub surface

Inspect:

- `.github/workflows/*.yml`
- `.github/CODEOWNERS`
- pull-request templates
- `.github/dependabot.yml` or a Renovate configuration

Do NOT overwrite unrelated workflows wholesale. Normalize them incrementally.
Every change to an existing workflow goes through the Existing Configuration
Policy above.

### 2. Normalize workflow names

Use these patterns:

- `CI - <Purpose>` for validation workflows
- `Deploy - <Target>` for delivery workflows
- `Release - <Target>` for publication workflows

Avoid bare names such as `CI`, `Checks`, `Build`, or `Deploy`.

### 3. Normalize job and step names

For jobs that surface as required checks:

- add or keep a stable human-readable `name:`
- make the `name:` unique across all workflows of the repository. A required
  check is selected by the job name; the workflow name is not part of it. Two
  jobs named `Lint` in two workflows cannot be required separately. Qualify
  the stack job, for example `Rails Lint`, and keep `Lint` for the repo-wide
  lint workflow.
- avoid names that encode temporary implementation detail
- a job with a `strategy.matrix` reports one check per combination; require
  each combination by its full name, or add one job that `needs` the matrix
  and require that job

For steps:

- use `Verb + target`
- add path qualifiers in parentheses when the repo has multiple app surfaces
- prefer names that still make sense when viewed in the Actions UI without reading the YAML

### 4. Keep permissions minimal

Every workflow declares `permissions` at the top level. The default is:

```yaml
permissions:
  contents: read
```

- Once one permission is listed, every permission that is not listed is
  `none`. Without a `permissions` key the token gets the default of the
  repository or organization, which can be read and write.
- Grant a broader permission on the job that needs it, not on the workflow.
  Examples: `security-events: write` for a SARIF upload,
  `pull-requests: write` for a job that comments on the pull request.
  `id-token: write` (OIDC for cloud access, signing, attestations) goes only
  on a job in a release environment (Step 7).
- A workflow that needs no repository access at all uses `permissions: {}`.

Report every workflow without a `permissions` key and every write permission
at workflow level.

### 5. Limit what a job can do with the checkout

- Set `persist-credentials: false` on `actions/checkout` unless a later step
  of the same job pushes or fetches with the token. The lint workflow of
  `/setup-nix-flake components=ci-lint` and the Rails workflow need no token
  after the checkout.
- Give every job `timeout-minutes`. Without it a hung job runs until the
  runner limit.
- Give a validation workflow a `concurrency` group so that a newer run
  replaces an older one for the same pull request:

  ```yaml
  concurrency:
    group: ${{ github.workflow }}-${{ github.ref }}
    cancel-in-progress: ${{ github.event_name == 'pull_request' }}
  ```

  Do not cancel runs on the default branch, and do not cancel a deploy or
  release workflow in progress.
- Do not add `continue-on-error: true` or `|| true` to a step of a job that is
  a required check. Both turn a failure into a pass.

### 6. Check the triggers

- Validation workflows run on `pull_request` and on `push` to the default
  branch.
- Report every `pull_request_target` and `workflow_run` trigger, and every
  `issue_comment` trigger that acts on a pull request. They run with the
  secrets and the token of the base repository, also for a pull request from
  a fork. Such a workflow must not check out, build, or execute code or
  artifacts that come from the pull request. Propose `pull_request` when the
  workflow only validates code. Do not change such a trigger without approval.
- Report a `${{ ... }}` expression inside a `run:` script that reads a value
  an outsider controls, such as a pull request title, a branch name, or an
  issue body. Pass the value through `env:` and read the shell variable, as
  the commitlint steps do with `PR_TITLE`.
- A required check must run for every pull request. A workflow with `paths`,
  `paths-ignore`, or `branches` filters leaves its required check pending
  when the filter skips it, and the pull request cannot be merged. A job
  skipped by an `if:` reports success. Do not put path filters on a workflow
  whose job is required; filter inside the job if needed.

### 7. Separate credentials per execution context

The jobs that produce evidence (build, test, prove, scan; this includes pull
request code, automated workers, and AI agents), the jobs that evaluate
acceptance, and the job that releases must not share credentials. A
credential that can publish, deploy, or sign is reachable only from a release
environment. Read
[references/credential-contexts.md](references/credential-contexts.md) in
full before this step.

1. If `scripts/workflow-credentials-check.py` is missing, create it from
   [assets/workflow-credentials-check.py.template](assets/workflow-credentials-check.py.template),
   in a change of its own: a gate script is a protected input. It needs
   Python 3.15 and mikefarah `yq` v4 from the dev shell: in a Nix Flake
   project, check that `devShells.default` has `pkgs.python315` and
   `pkgs.yq-go`, and propose adding the missing ones to `flake.nix` in the
   same change. A `yq` taken from `nix shell` for one run is not pinned for
   the next.
2. If `.github/credential-contexts.json` is missing, propose it from
   [assets/credential-contexts.json.template](assets/credential-contexts.json.template)
   as a separate change, with the release environment names and the
   evidence and acceptance step patterns the user gives. It selects what the
   check accepts, so it is a protected input: never change it in the same
   change as a workflow it judges, and record its identity with
   `/setup-assurance-governance components=protected-inputs`.
3. Run `python3 scripts/workflow-credentials-check.py --repo OWNER/REPO`
   (this repository's name, so that calls to its own reusable workflows by
   full name are followed) and report every `ERROR` and `NOTE`. Exit 2
   means nothing was checked; say so and do not
   report a pass. Propose fixes to workflows through the Existing
   Configuration Policy; do not move or rename a secret or an environment.
4. Report, without changing anything, what the script cannot see: environment
   protection rules, secrets that are not environment-scoped, shared
   self-hosted runners, the credentials this session can reach, and whether
   signed commits are required. The reference gives the read-only `gh api`
   calls.

This session is an evidence context: never use a release credential, even
when it can reach one. GitHub cannot enforce who wrote a commit; a required
signature (`required_signatures`) shows possession of a registered key, not
authorship or authority. A pass of the script shows what the workflow files
say, not that the hosted settings keep the contexts apart, and it is not an
approval.

### 8. Pin reusable Actions for reproducibility

Every `uses:` reference to an action outside the repository is pinned to a
full commit SHA, with the release tag in a trailing comment:

```yaml
uses: <owner>/<repo>@<40-character commit SHA> # <tag>
```

Resolve the SHA of a tag with `gh api`, and take the tag from the releases of
the action's own repository, not of a fork:

```shell
gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha
```

The endpoint returns the commit that the tag points to, also for an annotated
tag. Do not copy a SHA from memory or from another repository's workflow, and
do not write a SHA that the command did not return. If `gh` is not available
or not authenticated, leave the reference unchanged and report it as unpinned.

On an upgrade, change the SHA and the version comment in the same edit. Keep
the pins current with a `github-actions` entry in `.github/dependabot.yml` or
the equivalent Renovate rule; report it when neither exists.

A tag or branch reference (`@v4`, `@main`, `@master`) is a finding. Accept it
only when the user explicitly trades reproducibility for unattended updates,
and record that decision in the summary.

Then read whether the repository requires full-SHA pins for every action:

```shell
gh api repos/{owner}/{repo}/actions/permissions --jq '{allowed_actions, sha_pinning_required}'
```

When `sha_pinning_required` is `false` and every `uses:` is already pinned,
propose enabling it, so that a later change cannot add an unpinned action:

```shell
gh api -X PUT repos/{owner}/{repo}/actions/permissions \
  -F enabled=true -f allowed_actions=<current value> -F sha_pinning_required=true
```

Keep `allowed_actions` at its current value. Ask before running it; it is a
hosted setting. When some reference is still unpinned, pin it first: with
the setting on, a workflow that uses it fails to start.

### 9. Verify the lint policy surface

Check that the repo-wide lint workflow (`CI - Lint`,
`.github/workflows/lint.yml`) has:

- a checkout with `fetch-depth: 0`
- the "Run pre-commit hooks" step
- when `flake.nix` enables the commitlint hooks: the commit message steps for
  `push` and `pull_request`, and the "Lint PR title" step
- when `flake.nix` enables the `gitleaks` hook: the "Scan git history for
  secrets" step
- the job name `Lint`

`/setup-nix-flake components=ci-lint` is the generator of this workflow. When
the workflow or one of these steps is missing, or a step is weaker than the
template of its owner (a `HEAD~1` range, a commitlint call without `--config`,
a title linted with `--edit`, a history scan on a shallow clone), report it
and tell the user to run `/setup-nix-flake components=ci-lint`. Do NOT add or
rewrite these steps from this skill.

### 10. Recommend or apply branch protection carefully

List the checks that should be required, by job name alone (`Lint`, not
`CI - Lint / Lint`), and state which workflow reports each one. Before
recommending a check, confirm that:

- its workflow runs on `pull_request` without path filters (Step 6)
- its job name is unique in the repository (Step 3)

If the user explicitly asks for hosted enforcement and `gh` is available and
authenticated, configure branch protection or a ruleset only after listing
the exact checks that will be required and getting approval.

Otherwise, summarize the recommended required checks and leave the hosted
settings unchanged. This skill cannot see the hosted settings without `gh`;
say so, and do not describe branch protection as configured.

### 11. Propose the release environment and tag ruleset

Only when the repository has a release workflow that uses a `release`
environment, such as the one of `/setup-release-provenance`. The workflow
relies on two hosted settings that no file in the repository can create:

1. **The `release` environment.** Read it with the call of step 7. If it is
   missing or weaker, propose:
   - required reviewers: the people or teams the user names. Who may
     approve a release is the user's decision; leave it `TODO(user)` until
     they answer.
   - a deployment policy limited to tags matching `v*` (or the release tag
     pattern of the project), so that no branch can reach its secrets
   - `prevent_self_review`: `true` keeps the person who pushed the tag from
     approving the run. With a single maintainer it must stay `false`, or
     no one can approve; say that the approval then is not independent.
   - `can_admins_bypass`: `true` by default, so a repository administrator
     can skip the approval. Ask the user whether to set it to `false`. When
     an administrator approves while it is `true`, GitHub may record the
     approval as a bypass of the protection rule (state `skipped`) rather
     than as an approved review; a release decision that cites the approval
     should say which it was.

   ```shell
   gh api -X PUT repos/{owner}/{repo}/environments/release --input - <<'JSON'
   {
     "reviewers": [{ "type": "User", "id": <user id> }],
     "prevent_self_review": <true or false>,
     "can_admins_bypass": <true or false>,
     "deployment_branch_policy": {
       "protected_branches": false,
       "custom_branch_policies": true
     }
   }
   JSON
   gh api -X POST repos/{owner}/{repo}/environments/release/deployment-branch-policies \
     -f name='v*' -f type=tag
   ```

2. **A tag ruleset.** A ruleset with target `tag` for `refs/tags/v*` that
   restricts creation, update, and deletion, so that only the people the
   user names (the bypass list) can create a release tag and no one can
   move one. Read existing ones with `gh api repos/{owner}/{repo}/rulesets`.
   Who is on the bypass list is the user's decision.

   ```shell
   gh api -X POST repos/{owner}/{repo}/rulesets --input - <<'JSON'
   {
     "name": "release tags",
     "target": "tag",
     "enforcement": "active",
     "conditions": { "ref_name": { "include": ["refs/tags/v*"], "exclude": [] } },
     "rules": [{ "type": "creation" }, { "type": "update" }, { "type": "deletion" }],
     "bypass_actors": [<the actors the user names>]
   }
   JSON
   ```

Present both as a change plan with the values filled from the user's
answers and run them only after approval, as for step 10. Check the hosting
prerequisites of the profile first: on some plans a private repository
cannot require reviewers on an environment; report the host's message and
do not change the visibility or plan. Create both before the first release
tag: the tag runs the workflow at once.

### 12. Finish cleanly

Summarize:

- which workflow names changed
- which job names changed
- permission, trigger, credential, timeout, and pinning findings, fixed or
  open
- the credential separation report: script findings, or that nothing was
  checked, and the hosted-settings checklist of Step 7 with each item read
  or not checked
- which lint-workflow steps are missing, with the command that adds them
- which checks should be required
- whether hosted branch-protection settings were only documented or also applied
- the release environment, the tag ruleset, and `sha_pinning_required`: read,
  proposed, applied, or not checked, with every value still `TODO(user)`

## Important Notes

- Workflow and job names are part of the repository contract. Changing them can break
  branch-protection rules and required-check configuration. After a rename,
  the old required check never reports and blocks every pull request until
  the hosted setting is updated; say so in the summary.
- Prefer a few stable workflows over many overlapping ones.
- This skill handles hosted GitHub policy. Use `/setup-local-quality-loop` for
  local hooks and `/setup-nix-flake components=ci-lint` for the lint workflow.
- The general CI policy is `ci-policy-common.md` and
  `ci-policy-github-actions.md`.

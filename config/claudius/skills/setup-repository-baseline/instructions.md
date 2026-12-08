# Setup Repository Baseline

Establish the source-of-truth repository policy surface for a modern
collaborative OSS repository before adding hosted enforcement or local hook
automation.

**The argument `$ARGUMENTS` is optional** and may provide
`<primary-owner>[,<security-contact>]`.

If `$ARGUMENTS` is omitted:

- infer the repository name from the current directory or git remote
- infer the default branch from `origin/HEAD` when possible, otherwise assume
  `main`
- infer the primary owner from the GitHub remote when possible
- ask the user only for values that cannot be inferred safely

Do NOT invent email addresses, team handles, or support URLs. If
`security-contact` cannot be inferred from existing repository metadata, ask the
user before creating `SECURITY.md`: "Which non-public reporting channel should
`SECURITY.md` name?" A private advisory channel of the host, an address, or a
form are all options; the choice is the user's.

If the user gives no contact (declines, does not know yet, or asked to apply
all changes without questions), create `SECURITY.md` anyway with the marker
`TODO(user): name a non-public reporting contact` in place of
`__SECURITY_CONTACT__` (the placeholder stands on a line of its own, so the
marker fits the line length of markdownlint), and list it in the summary as
an open item. Never fill
the contact with the owner handle, a guessed address, or a public channel.

## Goal

Create or fill gaps in the following baseline files:

- `CONTRIBUTING.md`
- `SECURITY.md`
- `CHANGELOG.md`
- `docs/runbooks/release.md`
- `.github/CODEOWNERS`
- `.github/pull_request_template.md`
- `.github/ISSUE_TEMPLATE/bug_report.yml`
- `.github/ISSUE_TEMPLATE/feature_request.yml`

## Principles

- Repository documents are the primary source of truth.
- Hosted enforcement belongs in `/setup-github-guardrails`, not here.
- Local hooks and developer feedback loops belong in `/setup-local-quality-loop`,
  not here.
- Use `/setup-quality-profile` when bootstrapping a repository to the shared
  house style end to end.
- Assurance-oriented pull-request fields, issue forms, the ADR directory, and
  the invariant register belong in `/setup-assurance-governance`, not here.
- Keep policy concise, contributor-readable, and stack-agnostic.
- Preserve existing project-specific content. Merge missing sections instead of
  overwriting files wholesale.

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

## Steps

### 1. Inspect repository state

Determine these values before editing:

- repository name
- default branch
- primary owner for `CODEOWNERS`
- security contact for `SECURITY.md`

Replace template placeholders with the inferred or confirmed values:

| Placeholder | Replacement |
|---|---|
| `__REPOSITORY_NAME__` | repository name |
| `__DEFAULT_BRANCH__` | default branch |
| `__PRIMARY_OWNER__` | GitHub user or team owner for fallback `CODEOWNERS` |
| `__SECURITY_CONTACT__` | non-public vulnerability reporting contact |
| `__AUTOMATED_CHECKS__` | the list of automated checks that exist today (Step 2) |

Do not leave any `__REPOSITORY_NAME__`, `__DEFAULT_BRANCH__`,
`__PRIMARY_OWNER__`, `__SECURITY_CONTACT__`, or `__AUTOMATED_CHECKS__`
placeholders in generated files.

Inspect existing files first. If any of the target files already exist, preserve
project-specific details and only fill gaps.

Prefer these inference paths:

1. existing repository files
2. git remote metadata
3. current directory name
4. user confirmation

A repository without commits has no `origin/HEAD`. Use the branch name the
user gives, otherwise `git config --get init.defaultBranch`, otherwise `main`,
and say which one was used.

For `CODEOWNERS`, a GitHub team handle is preferred for organization-owned
repositories. If only a single maintainer handle is known, use that as the
fallback owner.

### 2. Create or update `CONTRIBUTING.md`

If `CONTRIBUTING.md` does not exist, create it from
[CONTRIBUTING.md.template](assets/CONTRIBUTING.md.template).

If it already exists, inspect it, report missing baseline policy items, and ask
the user before changing it. When approved, merge only the missing baseline
coverage:

- how to propose changes and discuss larger changes early
- branch-from-default-branch workflow
- preference for small, reviewable pull requests
- expectation to update tests, docs, and changelog when behavior changes
- pull request title guidance as the canonical change summary
- which automated checks run on a pull request and where they are defined
- review etiquette and self-review expectations

Replace `__AUTOMATED_CHECKS__` with what the repository has today. Read
`.github/workflows/*.yml`; do not describe a check that no workflow runs.

- If the lint workflow exists (`.github/workflows/lint.yml`, named `CI - Lint`),
  list its checks, one bullet each, only for the steps the file contains:
  - the repository hooks run on all files (`Run pre-commit hooks`)
  - every commit message of the pull request is linted against
    `commitlint.config.cjs` (`Lint commit messages (pull_request)`)
  - the pull request title is linted with the same rules (`Lint PR title`)
  - the git history is scanned for secrets (`Scan git history for secrets`)
- For every other validation workflow, add one bullet with the workflow name
  and what it checks, for example `CI - Rails`: security scan, lint, and tests.
- If no workflow exists, replace the placeholder with the sentence
  `This repository has no automated checks yet.`

On a later run, `CONTRIBUTING.md` no longer has the placeholder. Find the
list this step wrote (the text after the paragraph about
`.github/workflows/`), compare it with the workflows that exist now, and
propose replacing only that list, under the Existing Configuration Policy.
`/setup-quality-profile` runs this step again as its last step for that
reason.

This skill only describes the checks. `/setup-nix-flake components=ci-lint`
generates the lint workflow, and `/setup-github-guardrails` verifies workflow
names, permissions, and required checks.

Do NOT hard-code language-specific commands or local tooling instructions here.
The file should remain valid whether the repository uses Nix, pre-commit,
lefthook, plain scripts, or no local automation.

### 3. Create or update `SECURITY.md`

If `SECURITY.md` does not exist, create it from
[SECURITY.md.template](assets/SECURITY.md.template).

If it already exists, inspect it, report missing baseline security policy items,
and ask the user before changing it. When approved, merge only the missing
baseline coverage:

- a clear non-public reporting path
- supported versions or branches
- requested report contents
- coordinated disclosure expectations

Default policy for a new repository:

- the default branch is supported
- older releases are unsupported unless the repository already maintains them

Do NOT leave placeholder contact values in the final file. The only allowed
stand-in is the `TODO(user)` marker of a contact the user has not given yet
(see the top of this skill); it is an open item, not a contact, and the
summary says so.

### 4. Create or update `CHANGELOG.md`

If `CHANGELOG.md` does not exist, create it from
[CHANGELOG.md.template](assets/CHANGELOG.md.template).

If it already exists, inspect it, report whether `Unreleased` or
contributor-facing release-note structure is missing, and ask the user before
changing it.

Prefer Keep a Changelog structure unless the repository already has another
clear changelog convention.

### 5. Create or update the release runbook

If `docs/runbooks/release.md` does not exist, create it from
[release.md.template](assets/release.md.template).

If it already exists, inspect it, report missing release-process items, and ask
the user before changing it. When approved, merge only the missing baseline
coverage:

- release preconditions
- changelog and version preparation
- signed annotated tag creation
- publishing a GitHub release
- post-release verification and rollback thinking

Keep the runbook process-oriented. Do NOT embed CI implementation details or
service-specific deployment steps unless the repository already requires them.

### 6. Create or update GitHub collaboration templates

#### `.github/CODEOWNERS`

If the file does not exist, create it from
[CODEOWNERS.template](assets/CODEOWNERS.template).

If it exists:

- inspect it and ask the user before changing it
- preserve granular path ownership rules
- ensure there is a fallback owner entry for `*`
- avoid removing stricter existing ownership patterns

#### `.github/pull_request_template.md`

If the file does not exist, create it from
[pull_request_template.md.template](assets/pull_request_template.md.template).

If it exists, inspect it, report missing PR-description fields, and ask the user
before changing it. When approved, merge only the missing fields:

- summary
- verification
- risk or rollout notes
- documentation or changelog updates
- a checklist item for the pull request title, because the title becomes the
  squash-merge subject and CI lints it where commitlint is set up

#### Issue templates

Create these only when equivalent files do not already exist:

- `.github/ISSUE_TEMPLATE/bug_report.yml` from
  [bug_report.yml.template](assets/bug_report.yml.template)
- `.github/ISSUE_TEMPLATE/feature_request.yml` from
  [feature_request.yml.template](assets/feature_request.yml.template)

If the repository already has issue forms, merge missing fields rather than
duplicating templates under different names.

Do NOT create `.github/ISSUE_TEMPLATE/config.yml` unless the repository already
uses one or the user provides the required contact links and issue-routing
policy.

### 7. Finish cleanly

Summarize:

- which files were created
- which files were updated
- which values were inferred
- which `TODO(user)` markers remain, such as a missing security contact
- which follow-up steps remain for hosted enforcement or local tooling

In a repository without commits, these files can form the first commit of the
default branch. A pull request needs that commit as its base, so later skills
that work through pull requests start after it. The first commit reaches the
default branch without review: ask the user before committing and pushing it.

If the repository still lacks CI, branch protection, PR-title lint, release
automation, or local hooks, recommend `/setup-quality-profile` for a one-shot
bootstrap. For finer control: `/setup-local-quality-loop` for the hooks,
`/setup-nix-flake components=ci-lint` for the lint workflow that checks commit
messages, the pull request title, and the git history, and
`/setup-github-guardrails` to verify names, permissions, and required checks.
After one of them changes the workflows, run this skill again so that
`CONTRIBUTING.md` lists the current checks.

## Important Notes

- This skill defines policy and contributor workflow, not enforcement.
- Prefer PR title policy and changelog discipline over heavy commit-local rules
  when the repository uses squash merge.
- Keep documents short and durable. Avoid stack-specific implementation details.
- This skill must be idempotent. Running it multiple times must not create
  duplicate templates or wipe existing repository-specific guidance.

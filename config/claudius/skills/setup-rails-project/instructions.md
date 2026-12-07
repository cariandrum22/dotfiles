# Setup Rails Project

Set up the quality gates of a Rails application from opt-in components:
RuboCop, ERB lint, i18n lint, Capybara lint, security scanning, database
safety, test coverage, and the Rails CI workflow.

`linter-policy-ruby.md` states what is required and why. The components below
implement that policy for Rails.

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

- A Rails application: `rails` in the `Gemfile` and `config/application.rb`.
  Run every step from the Rails root. In a monorepo that is the application
  directory, not the repository root.
- For a Ruby project that is not a Rails application, use `/setup-ruby-lint`.
- Do NOT run `bundle install` or any other installation command. Tell the user
  which commands to run.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `rubocop` | RuboCop with the Rails plugin set, `.rubocop.yml`, and the `ruby-lint` hook | [rubocop.md](references/rubocop.md) |
| `erb` | erb_lint with the ERB safety linter and `.erb_lint.yml` | [erb.md](references/erb.md) |
| `i18n` | i18n-tasks and rubocop-i18n | [i18n.md](references/i18n.md) |
| `capybara` | rubocop-capybara for system and feature tests | [capybara.md](references/capybara.md) |
| `security` | Brakeman and bundler-audit | [security.md](references/security.md) |
| `db-safety` | strong_migrations and database_consistency | [db-safety.md](references/db-safety.md) |
| `testing` | SimpleCov with line and branch coverage thresholds | [testing.md](references/testing.md) |
| `ci` | `.github/workflows/ci.yml` with one step per installed tool | [ci.md](references/ci.md) |

Templates live in `assets/<component>/`.

Type checking is not a component here. `/setup-ruby-lint components=sorbet`
owns Sorbet for Rails and non-Rails projects alike. The `ci` component adds the
Sorbet steps when the `Gemfile` contains `sorbet`.

## Steps

### 1. Check the shared baselines

The components set up Rails-specific gates only. Inspect the repository and
note which shared baselines are missing. Do NOT run these skills from here;
list the missing ones in the completion summary.

- Repository baseline (`CONTRIBUTING.md`, `SECURITY.md`, `CODEOWNERS`, PR and
  issue templates): `/setup-repository-baseline`
- Local quality loop (git hooks, commitlint, repo-wide lint CI):
  `/setup-local-quality-loop rails-monorepo`
- GitHub guardrails (workflow names, permissions, Action pinning):
  `/setup-github-guardrails rails-monorepo`

Skip this step when `/setup-quality-profile` invoked this skill. That skill
applies the shared baselines itself.

### 2. Select the components

Every component is opt-in. Read `$ARGUMENTS`.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask. If the
name is `sorbet`, do not guess: tell the user to run
`/setup-ruby-lint components=sorbet` and continue with the other names.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly.

- `rubocop`, `security`, `db-safety`, `testing`, `ci`: propose these by
  default. Propose `db-safety` only when the application uses Active Record.
- `erb`: propose when the project has ERB templates (for example under
  `app/views`) or already depends on `erb_lint`.
- `i18n`: propose when `config/locales` holds more than the generated
  `en.yml`, or the project already depends on `i18n-tasks` or `rubocop-i18n`.
- `capybara`: propose when the `Gemfile` contains `capybara`, or the project
  has `test/system`, `spec/system`, or `spec/features`.

When the project already uses Sorbet (`sorbet` in the `Gemfile` or a
`sorbet/` directory), also suggest `/setup-ruby-lint components=sorbet`. Do not
suggest it otherwise; the policy leaves static typing to the project.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

The `erb`, `i18n`, and `capybara` components need a RuboCop configuration. If
one of them is selected and neither the `rubocop` component is selected nor
`.rubocop.yml` exists, report it and ask whether to add `rubocop`.

### 3. Apply the selected components in order

Apply the selected components in the order of the table. For each one, read its
reference file and follow that procedure. Skip the components that were not
selected. When a gem or a setting is already present, do not add it again, but
still check that it matches the procedure.

Two ordering rules are not negotiable:

- `rubocop` runs before `erb`, `i18n`, and `capybara`, because they extend
  `.rubocop.yml`.
- `ci` must run last. It owns every step of the workflow and decides the steps
  from the `Gemfile` and the configuration files that the other components
  wrote. No other component edits the workflow. After adding a component
  later, run `components=ci` again.

## After Completion

Summarize which components were set up, which were skipped, and which shared
baselines from step 1 are missing. Tell the user to run `bundle install`, then
the validation command at the end of each applied reference. Report a
validation command that was not run as not run; do not report the gate as
passing.

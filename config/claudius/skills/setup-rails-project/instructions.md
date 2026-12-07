# Setup Rails Project

Set up the quality stack for a Rails project from opt-in components: RuboCop,
ERB lint, i18n lint, Capybara lint, Sorbet, security scanning, database safety,
test coverage, and a Rails CI workflow. This skill replaces `/setup-rails-api`
and the former single-purpose Rails skills. Each component keeps its former
procedure, generated file names, and CI step names, so repositories set up by
the former skills stay compatible.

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

- The project has a `Gemfile`. Every component except `sorbet` also expects a
  Rails application (`rails` in the `Gemfile`, `config/application.rb`). In a
  monorepo, run every step from the Rails root.
- `components=sorbet` may also be applied to a non-Rails Ruby project. RuboCop
  set up by `/setup-ruby-lint` satisfies its RuboCop requirement.
- The `i18n`, `capybara`, and `sorbet` components need RuboCop. Select the
  `rubocop` component in the same run unless `.rubocop.yml` already exists.
- Do NOT run `bundle install`, `tapioca`, or any other installation command
  automatically. Tell the user which commands to run.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `rubocop` | RuboCop with rubocop-rails, rubocop-performance, rubocop-rake, rubocop-minitest, rubocop-thread_safety, and a strict `.rubocop.yml` | [rubocop.md](references/rubocop.md) |
| `erb` | erb_lint, better_html, and htmlbeautifier for ERB templates | [erb.md](references/erb.md) |
| `i18n` | i18n-tasks and rubocop-i18n | [i18n.md](references/i18n.md) |
| `capybara` | rubocop-capybara for system tests | [capybara.md](references/capybara.md) |
| `sorbet` | Sorbet type checking with Tapioca and rubocop-sorbet | [sorbet.md](references/sorbet.md) |
| `security` | Brakeman and bundler-audit | [security.md](references/security.md) |
| `db-safety` | strong_migrations and database_consistency | [db-safety.md](references/db-safety.md) |
| `testing` | SimpleCov with branch coverage tracking | [testing.md](references/testing.md) |
| `ci` | `.github/workflows/ci.yml` generated from the `Gemfile` | [ci.md](references/ci.md) |

Templates live in `assets/<component>/`.

## Steps

### 1. Check the shared baselines

This skill sets up Rails-specific gates only. Inspect the repository and note
which shared baselines are missing. Do NOT run these skills from here; list the
missing ones in the completion summary.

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
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly.

- `rubocop`, `sorbet`, `security`, `db-safety`, `testing`, `ci`: propose these
  by default. They are the baseline that `/setup-rails-api` applied.
- `erb`: propose when the project has ERB templates (for example under
  `app/views`) or already depends on `erb_lint`.
- `i18n`: propose when `config/locales` holds more than the generated
  `en.yml`, or the project already depends on `i18n-tasks` or `rubocop-i18n`.
- `capybara`: propose when the `Gemfile` contains `capybara`, or the project
  has `test/system`, `spec/system`, or `spec/features`.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

If a selected component needs RuboCop and neither the `rubocop` component is
selected nor `.rubocop.yml` exists, report it and ask whether to add `rubocop`.

### 3. Apply the selected components in order

Apply the selected components in the order below. For each one, read its
reference file and follow that procedure. Skip the sections for components that
were not selected. If a component's prerequisites are already satisfied (e.g.
gems already exist), skip the redundant parts but still verify correctness.

#### 3.1 `rubocop`

Read [rubocop.md](references/rubocop.md). Add RuboCop with rubocop-rails,
rubocop-performance, rubocop-rake, rubocop-minitest, rubocop-thread_safety, and
strict `.rubocop.yml`.

#### 3.2 `erb`

Read [erb.md](references/erb.md). Add erb_lint, better_html, and htmlbeautifier
with `.erb-lint.yml` and `config/initializers/better_html.rb`.

#### 3.3 `i18n`

Read [i18n.md](references/i18n.md). Add i18n-tasks and rubocop-i18n with
`config/i18n-tasks.yml`.

#### 3.4 `capybara`

Read [capybara.md](references/capybara.md). Add rubocop-capybara and the strict
Capybara rules.

#### 3.5 `sorbet`

Read [sorbet.md](references/sorbet.md). Add Sorbet type checking with Tapioca
and rubocop-sorbet.

#### 3.6 `security`

Read [security.md](references/security.md). Add Brakeman and bundler-audit for
security scanning.

#### 3.7 `db-safety`

Read [db-safety.md](references/db-safety.md). Add strong_migrations and
database_consistency for database safety.

#### 3.8 `testing`

Read [testing.md](references/testing.md). Add SimpleCov with branch coverage
tracking.

#### 3.9 `ci`

Read [ci.md](references/ci.md). Generate `.github/workflows/ci.yml` from the
Gemfile.

The `erb` and `i18n` procedures each have an "Add to CI" step that applies only
when `.github/workflows/ci.yml` exists. When `ci` is selected in the same run,
apply those two steps after this component has created or updated the workflow.

## After Completion

Summarize which components were set up, which were skipped, and which shared
baselines from step 1 are missing. Remind the user to run:

```bash
bundle install
```

If the `sorbet` component was set up, also remind the user to run:

```bash
bundle exec tapioca init
bundle exec tapioca gems
bundle exec tapioca dsl
```

## Important Notes

- Each step is idempotent — if gems or config already exist, they are skipped, not duplicated.
- The execution order matters: `rubocop` must run before `i18n`, `capybara`, and `sorbet` (rubocop-i18n, rubocop-capybara, and rubocop-sorbet require RuboCop). `ci` must run last because it reads the Gemfile to determine which CI steps to generate.
- This skill focuses on Rails-specific tooling. For Nix infrastructure (git-hooks, nix lint, shell lint, secrets scan, commitlint, etc.), use the corresponding `/setup-*` skills separately.
- For the pre-commit `ruby-lint` hook in `flake.nix`, the user should configure it manually since it depends on the monorepo structure and Nix LD paths.
- For a Ruby project that is not a Rails application, use `/setup-ruby-lint` instead of the `rubocop` component.

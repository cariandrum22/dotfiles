# Rails CI Workflow

Generate `.github/workflows/ci.yml` with one step for every quality tool the
application has installed.

Component `ci` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

This component owns every step of the workflow. The other components install
tools and write their configuration; they do not edit the workflow. Run this
component again after adding one of them.

## Steps

### 1. Read the project's `Gemfile`

Determine which of the following tools are present:

- `brakeman`
- `bundler-audit`
- `rubocop`
- `erb_lint`
- `i18n-tasks`
- `sorbet`
- `database_consistency`
- `rspec-rails`
- `simplecov`

### 2. Determine the Ruby version

Before creating the workflow, infer the Ruby version from the first reliable source available:

1. `.ruby-version`
2. `.tool-versions`
3. `mise.toml`
4. `Gemfile` or `gems.rb` `ruby` declaration

Use `.ruby-version` as the workflow value only when that file exists. Otherwise use the inferred exact version string, for example `3.3.6`. If the version cannot be inferred confidently, ask the user before creating the workflow. Do not leave the `__RUBY_VERSION__` placeholder in `.github/workflows/ci.yml`.

### 3. Create or update the CI workflow

If `.github/workflows/ci.yml` does not exist, create it using
[ci.yml.template](../assets/ci/ci.yml.template) as the base.

If `.github/workflows/ci.yml` already exists, inspect the current workflow and
ask the user before changing it. Merge missing jobs, permissions, action pinning,
and tool steps into the existing structure. Do not replace the workflow
wholesale unless the user explicitly approves that replacement. Preserve
project-specific triggers, services, matrices, environment variables, path
filters, concurrency, and permissions unless they conflict with the requested CI
policy. Do NOT duplicate a step that already runs the same tool; compare its
command with the table in step 4 and propose only the difference.

The template has three jobs. The display name is the name of the check that
branch protection can require, so it is qualified: the repo-wide lint workflow
already has a job named `Lint`.

| Job id | Display name | Content |
|---|---|---|
| `scan_ruby` | `Ruby Scan` | security scanning |
| `lint` | `Rails Lint` | code style, template, translation, and type checks |
| `test` | `Rails Test` | autoloading and database checks, Rails tests, and the coverage gate |

The template also sets a `concurrency` group per workflow and ref (a newer run
cancels the older one for a pull request only), `persist-credentials: false`
on every checkout, and a timeout on every job.

Replace every `__RUBY_VERSION__` placeholder with the value from Step 2.
Keep the workflow-level `permissions: contents: read` unless the project adds a
step that demonstrably needs a broader permission.

The template pins `actions/checkout` and `ruby/setup-ruby` by full commit SHA,
with the release tag in a trailing comment. When upgrading either action,
resolve the release tag to its commit with
`gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha`, then update
both the SHA and the comment. Do not switch these actions back to mutable tag references.

### 4. Populate the jobs

Replace each placeholder line of the template with the steps below, in table
order. Add a step only when its tool is in the `Gemfile`. If a job ends up
with no step, remove the whole job. Do not leave a placeholder in the
workflow.

Give every step a `name` in `Verb + target` form, for example
`Scan application code with Brakeman`.

**`# __SCAN_STEPS__`**

| Tool | Command |
|---|---|
| `brakeman` | `bin/brakeman --no-pager --ensure-ignore-notes --ensure-no-obsolete-ignore-entries` when `bin/brakeman` exists; otherwise `bundle exec brakeman --no-pager --ensure-ignore-notes --ensure-no-obsolete-ignore-entries` |
| `bundler-audit` | `bin/bundler-audit check --update` when `bin/bundler-audit` exists; otherwise `bundle exec bundler-audit check --update` |

**`# __LINT_STEPS__`**

| Tool | Command |
|---|---|
| `rubocop` | `bin/rubocop -f github` when `bin/rubocop` exists; otherwise `bundle exec rubocop -f github` |
| `erb_lint` | `bundle exec erb_lint --config .erb_lint.yml --lint-all` |
| `i18n-tasks` | `bundle exec i18n-tasks health` |
| `sorbet` | `bundle exec srb tc` |

If `erb_lint` is in the `Gemfile` but `.erb_lint.yml` does not exist, or
`i18n-tasks` is present but `config/i18n-tasks.yml` does not exist, do not
invent the step. Report that the `erb` or `i18n` component has to be applied
first.

**`# __TEST_STEPS__`**

| Evidence | Command |
|---|---|
| always | `bin/rails zeitwerk:check` |
| the application uses Active Record | `bin/rails db:test:prepare` |
| `database_consistency` | `bundle exec database_consistency` |
| `rspec-rails` in `Gemfile` | `bundle exec rspec` |
| otherwise, and `test/system` holds tests | `bin/rails test:all` |
| otherwise | `bin/rails test` |

Set `RAILS_ENV: test` for the steps of this job. `bin/rails test` does not run
system tests; `bin/rails test:all` does. Always add exactly one test command.
`bin/rails zeitwerk:check` comes first: `database_consistency` and the tests
load the application too, and would report an autoloading error as their own
failure.

If `simplecov` is present, the test command is the coverage gate. Do not add a separate coverage-only command unless the project already has one.

### 5. Add the database service

Replace `# __TEST_SERVICES__` only when the test database is a server.
Determine the adapter from `config/database.yml`. For SQLite, remove the
placeholder line and add no service. Do not force PostgreSQL on a project that
does not use it.

Use the server version that the project already states. Take it from
`StrongMigrations.target_version` in
`config/initializers/strong_migrations.rb` when the `db-safety` component wrote
it; otherwise infer it the way [db-safety.md](db-safety.md) does. If it cannot
be inferred confidently, ask the user. Never use an image without a version
tag, and never `latest`.

For PostgreSQL:

```yaml
services:
  postgres:
    image: postgres:<major-version>
    env:
      POSTGRES_USER: postgres
      POSTGRES_PASSWORD: postgres
    ports:
      - 5432:5432
    options: >-
      --health-cmd pg_isready
      --health-interval 10s
      --health-timeout 5s
      --health-retries 5
```

Then set this on the `test` job:

```yaml
env:
  RAILS_ENV: test
  DATABASE_URL: postgres://postgres:postgres@localhost:5432
```

The URL has no database name on purpose. Rails merges it with
`config/database.yml` and takes the name of the test database from there. A
name in the URL replaces the configured one, and `bin/rails db:test:prepare`
then works on that database.

For MySQL or MariaDB, use the matching image, port `3306`, a
`mysqladmin ping` health check, and the `mysql2://` or `trilogy://` URL scheme
that matches the adapter gem. Keep the health check: without it the first step
can run before the server accepts connections.

## Important Notes

- If `.github/workflows/ci.yml` already exists, merge/update it in place; ask
  the user before any broad replacement or policy-changing rewrite.
- The template runs push CI for all branches. Do not narrow it to `main` unless the repository explicitly requires that policy.
- Every step is check-only. Do not add an autocorrect or write flag
  (`rubocop -a`, `erb_lint --autocorrect`, `i18n-tasks normalize`) to the
  workflow.
- Do not add `continue-on-error`, `|| true`, `--no-exit-on-warn`,
  `--allow-no-files`, or a `bundler-audit` call without `--update`. Each one
  lets a step pass without having checked anything.
- `bundle exec database_consistency` must run after `bin/rails db:test:prepare`.
  It compares the models with the schema of the running database.
- Every job has `timeout-minutes`. A hung step fails the job instead of
  waiting for the runner limit.
- The workflow uses SHA-pinned `ruby/setup-ruby` with `bundler-cache: true`, which installs
  the gems from `Gemfile.lock`. The Ruby version must match the project source
  of truth; `.ruby-version` is common but not mandatory.
- This workflow covers the Rails application. Repository-wide hooks run in the
  `lint.yml` workflow that `/setup-nix-flake components=ci-lint` generates.

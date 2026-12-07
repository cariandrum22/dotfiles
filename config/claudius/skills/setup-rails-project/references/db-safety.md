# Database Safety

Add strong_migrations (unsafe migration detection) and database_consistency
(model validations against database constraints).

Component `db-safety` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Steps

### 1. Add gems to `Gemfile`

Do NOT duplicate gems that already exist.

As a top-level (production) gem:
```ruby
gem 'strong_migrations'
```

In the `development, test` group:
```ruby
gem 'database_consistency', require: false
```

### 2. Create `config/initializers/strong_migrations.rb`

If `config/initializers/strong_migrations.rb` does not exist, create it using
[strong_migrations.rb.template](../assets/db-safety/strong_migrations.rb.template).

If the initializer already exists, inspect it and ask the user before changing
it. Preserve existing `start_after`, custom checks, safety overrides, and
database-version policy unless the user approves a change.

Replace the two placeholders. Do not leave a placeholder in Ruby code.

- `__START_AFTER__` — the version of the newest file in `db/migrate`, for
  example `20260401120000`. Use `0` when there is no migration yet.
- `__DB_VERSION__` — the version of the production database server: the major
  version for PostgreSQL (for example `17`), or major and minor for MySQL and
  MariaDB (for example `8.4`). Infer it from `config/database.yml`,
  Docker Compose service images, devcontainer settings, or deployment
  manifests. If it cannot be inferred confidently, ask the user before creating
  the initializer.

strong_migrations has adapters for PostgreSQL, MySQL, and MariaDB only. For
another database, such as SQLite, remove the `target_version` line and report
that the database-specific checks do not apply.

### 3. Create `.database_consistency.yml`

If `.database_consistency.yml` does not exist, create it in the Rails root
using
[database_consistency.yml.template](../assets/db-safety/database_consistency.yml.template).

If `.database_consistency.yml` already exists, inspect it and ask the user before
changing it. Do not remove project-specific ignore lists, severity settings, or
custom checks. A top-level `enabled: true` key has no effect; the switch for
every checker is `DatabaseConsistencyCheckers: All: enabled`.

### 4. Validate

Tell the user to run this after `bundle install`, against a database that has
the current schema loaded:

```bash
bundle exec database_consistency
```

## Important Notes

- `strong_migrations` is a production gem because it hooks into `ActiveRecord::Migration` at runtime to block unsafe migrations.
- `database_consistency` compares the models with the live schema, so it needs
  a database with the schema loaded. It runs in CI, not in a commit hook. It
  exits 1 when a check fails or raises.
- `StrongMigrations.target_version` works for every supported database.
  `target_postgresql_version` is the older PostgreSQL-only spelling; leave it
  alone when an existing initializer uses it.
- The CI step and its database service are owned by the `ci` component
  ([ci.md](ci.md)). The service image uses the server version written to
  `target_version`.

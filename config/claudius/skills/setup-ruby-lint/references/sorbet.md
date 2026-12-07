# Sorbet

Add Sorbet type checking with Tapioca RBI generation, rubocop-sorbet, and the
`ruby-typecheck` hook.

Component `sorbet` of `/setup-ruby-lint`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. The procedure is
the same for a Rails application; run it from the Rails root.

## Prerequisites

- A RuboCop configuration. If `.rubocop.yml` does not exist, tell the user to
  run the `rubocop` component first ([rubocop.md](rubocop.md)), or
  `/setup-rails-project components=rubocop` in a Rails application.
- No other type checker. If the project has a `Steepfile`, stop and ask; do
  not set up two type checkers.

## Steps

### 1. Add gems to `Gemfile`

Add the following gems. Do NOT duplicate gems that already exist.

In the `development, test` group:
```ruby
gem 'sorbet', require: false
gem 'tapioca', require: false
gem 'rubocop-sorbet', require: false
```

As a top-level (production) gem:
```ruby
gem 'sorbet-runtime'
```

### 2. Add `rubocop-sorbet` to `.rubocop.yml`

If `.rubocop.yml` exists, inspect it and ask the user before changing it. Add
`rubocop-sorbet` to the `plugins` list only if it is missing, and preserve the
existing plugin order and project-specific RuboCop settings.

Then ensure the following rule is present. If an equivalent rule already
exists, preserve the current values and ask the user before changing them.

```yaml
# ── Sorbet ───────────────────────────────────────────
Sorbet/TrueSigil:
  Enabled: true
  Exclude:
    - "spec/**/*"
    - "test/**/*"
```

This rule is what makes the type check a gate. `srb tc` reports no type error
in a `# typed: false` file, so a project in which every file is `typed: false`
passes without being checked. `Sorbet/TrueSigil` requires `# typed: true` or
stricter outside the test trees.

In an existing codebase, files that cannot reach `typed: true` yet go into the
`Exclude` list of this rule, one path each. Propose that list in the change
plan. Do not disable the cop and do not exclude a whole source directory.

### 3. Leave `sorbet/config` to Tapioca

Do not write `sorbet/config` or `sorbet/tapioca/config.yml`. `tapioca init`
creates both, and skips a file that already exists.

If `sorbet/config` already exists, check its syntax: one argument per line. A
line such as `--dir app` is rejected by `srb tc`; the option and its value go
on separate lines, or are joined with `=`. Propose the fix.

### 4. Add the `ruby-typecheck` hook

Use the same hook framework as the `ruby-lint` hook:

- git-hooks.nix: add the hook from
  [hooks.nix.template](../assets/sorbet/hooks.nix.template).
- pre-commit: add the hook from
  [pre-commit-hooks.yaml.template](../assets/sorbet/pre-commit-hooks.yaml.template).

Do NOT duplicate a `ruby-typecheck` hook that already exists. When the project
root is not the repository root, wrap the entry as
`bash -c 'cd <project-root> && bundle exec srb tc'`.

The hook fails until the user has run the commands of step 5, because
`srb tc` exits with an error when `sorbet/config` is missing. Say so in the
summary.

### 5. Tell the user how to initialize

```bash
bundle install
bundle exec tapioca init
bundle exec tapioca dsl   # Rails applications only
bundle exec srb tc
```

`tapioca init` writes the configuration, a `bin/tapioca` binstub, and the RBI
files for the gems. `tapioca dsl` writes the RBI files for Rails DSLs such as
Active Record models. Commit the `sorbet/` directory, including the generated
RBI files.

## Important Notes

- `sorbet-runtime` must be a production gem (not in `development, test` group) since `T::Struct`, `T.let`, etc. are used at runtime.
- The gate is `bundle exec srb tc`, in the `ruby-typecheck` hook and, for a
  Rails application, in the workflow that the `ci` component of
  `/setup-rails-project` generates.
- RBI files go stale when gems or models change. `bundle exec tapioca gem
  --verify` and `bundle exec tapioca dsl --verify` fail when they are out of
  date. `tapioca dsl` loads the application, so try the commands in the
  project's CI environment before making them required steps.
- The command for gem RBI files is `tapioca gem`. `tapioca gems` is an alias.

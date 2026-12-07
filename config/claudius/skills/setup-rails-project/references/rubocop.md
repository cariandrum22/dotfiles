# RuboCop for Rails

Add RuboCop with the Rails plugin set, a `.rubocop.yml`, and the `ruby-lint`
hook.

Component `rubocop` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

The part of the configuration that is not Rails-specific is owned by the
`rubocop` component of `/setup-ruby-lint`. Outside the Rails additions, this
template and
[its template](../../setup-ruby-lint/assets/rubocop/rubocop.yml.template) stay
identical.

## Steps

### 1. Detect the test framework

Use the same rule as the `testing` component: RSpec when `rspec-rails` is in
the `Gemfile` or the project has a `spec/` directory, otherwise Minitest.

| Evidence | Plugins |
|---|---|
| Minitest | `rubocop-minitest` |
| RSpec | `rubocop-rspec`, `rubocop-rspec_rails` |
| RSpec, and `factory_bot` or `factory_bot_rails` in the `Gemfile` | also `rubocop-factory_bot` |

Add the Minitest plugin and the RSpec plugins together only when the project
has both a `test/` and a `spec/` tree with tests in them.

### 2. Add gems to `Gemfile`

Add the following gems to the `development, test` group. Do NOT duplicate gems that already exist.

```ruby
gem 'rubocop', require: false
gem 'rubocop-performance', require: false
gem 'rubocop-rails', require: false
gem 'rubocop-rake', require: false
gem 'rubocop-thread_safety', require: false
```

Add the plugins from step 1 the same way.

### 3. Infer the Ruby target version

Before creating `.rubocop.yml`, infer the Ruby version from the first reliable source available:

1. `.ruby-version`
2. `.tool-versions`
3. `mise.toml`
4. `Gemfile` or `gems.rb` `ruby` declaration

Use the inferred major/minor version, for example `3.3` from `3.3.6`. If the version cannot be inferred confidently, ask the user before creating the file. Do not leave the `__RUBY_VERSION__` placeholder in `.rubocop.yml`.

### 4. Create `.rubocop.yml`

If `.rubocop.yml` does not exist, create it using
[rubocop.yml.template](../assets/rubocop/rubocop.yml.template). Replace
`__RUBY_VERSION__` with the inferred target version, and replace the full
`  # __OPTIONAL_PLUGINS__` line with one `  - <plugin>` line per plugin from
step 1. Do not leave `__OPTIONAL_PLUGINS__` in the generated `.rubocop.yml`.

If `.rubocop.yml` already exists, inspect it and ask the user before changing
it. Merge only missing compatible plugins and rules; Do NOT duplicate plugin
entries or rule blocks. Preserve existing plugin order, inheritance, excludes,
and project-specific settings unless the user approves changing them.

Report these two findings in the change plan when they apply:

- **`require:` instead of `plugins:`.** Every plugin named in this component
  registers through `plugins:` (RuboCop 1.72 and later). RuboCop still loads
  such a plugin from `require:`, but prints a migration warning on every run.
  Propose moving the entries to `plugins:`.
- **`inherit_gem: rubocop-rails-omakase`.** `rails new` generates this. The
  omakase configuration disables every cop department, including `Lint`,
  `Metrics`, `Security`, and `Rails`, and re-enables a short list of layout and
  style cops. It is a formatting preset, not this gate, and plugins merged
  under it stay disabled. Propose
  replacing the inheritance with the template. If the user keeps omakase,
  report that the `rubocop` gate is weaker than `linter-policy-ruby.md`
  requires.

### 5. Add the `ruby-lint` hook

Add the hook only when the repository already has a hook framework: a
`git-hooks` or `pre-commit-hooks` input in `flake.nix`, or a
`.pre-commit-config.yaml`. Otherwise report that
`/setup-local-quality-loop components=git-hooks` is missing and skip this step.

The hook is the one that the `rubocop` component of `/setup-ruby-lint` defines.
Use its template: [hooks.nix.template](../../setup-ruby-lint/assets/rubocop/hooks.nix.template)
for git-hooks.nix, or
[pre-commit-hooks.yaml.template](../../setup-ruby-lint/assets/rubocop/pre-commit-hooks.yaml.template)
for pre-commit. Do NOT duplicate a `ruby-lint` hook that already exists.

When the Rails root is not the repository root, the hook must change into it,
because Bundler and RuboCop resolve the `Gemfile` and `.rubocop.yml` from the
working directory. Replace the entry with:

```text
bash -c 'cd <rails-root> && bundle exec rubocop --format quiet'
```

In the pre-commit variant, also prefix the `files` pattern with the Rails root
so that changes elsewhere do not trigger the hook.

### 6. Validate

Run the following command, or tell the user to run it after `bundle install`:

```bash
bundle exec rubocop
```

Use `bin/rubocop` instead when the application has it; `rails new` generates
that wrapper. Do not create the wrapper.

## Important Notes

- The hook and CI are check-only. Do NOT add `-a`, `-A`, or `--autocorrect` to
  either. The developer runs autocorrection.
- RuboCop inspects the whole project in the hook and in CI. Do not pass file
  names to it: RuboCop ignores `AllCops: Exclude` for files named on the
  command line unless `--force-exclusion` is also given.
- The template sets only what differs from the RuboCop defaults. The `Metrics`
  cops and the Rails safety cops (`Rails/HasManyOrHasOneDependent`,
  `Rails/UniqueValidationWithoutIndex`, `Rails/NotNullColumn`,
  `Rails/BulkChangeTable`, `Rails/ReversibleMigration`,
  `Rails/SkipsModelValidations`) are enabled by default; do not disable them.
- `NewCops: enable` activates cops that a plugin release adds. A gem update can
  therefore fail the gate without a code change; fix the offenses in the same
  change as the update.
- `rubocop-capybara`, `rubocop-i18n`, and `rubocop-sorbet` belong to the
  `capybara` and `i18n` components and to `/setup-ruby-lint components=sorbet`.

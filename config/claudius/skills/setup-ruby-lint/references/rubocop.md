# RuboCop

Add RuboCop with the performance and thread-safety plugins, a `.rubocop.yml`,
and the `ruby-lint` hook.

Component `rubocop` of `/setup-ruby-lint`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

Do NOT add the Rails plugins here. They belong to the `rubocop` component of
`/setup-rails-project`, which extends this configuration.

## Steps

### 1. Detect optional plugin surfaces

Inspect the repository before editing:

| Evidence | Plugin |
|---|---|
| a `Rakefile` or `.rake` files | `rubocop-rake` |
| `minitest` as a dependency, or a `test/` tree with `*_test.rb` files | `rubocop-minitest` |
| `rspec` as a dependency, or a `spec/` tree with `*_spec.rb` files | `rubocop-rspec` |

### 2. Add gems to the development toolchain

Add these gems to the `development, test` group in `Gemfile` if they are not
already present. In a gem that declares development dependencies in its
gemspec, follow that convention instead.

```ruby
gem 'rubocop', require: false
gem 'rubocop-performance', require: false
gem 'rubocop-thread_safety', require: false
```

Add the plugins from step 1 the same way. Do NOT remove existing
project-specific RuboCop plugins.

### 3. Infer the Ruby target version

Infer the Ruby version from the first reliable source available:

1. `.ruby-version`
2. `.tool-versions`
3. `mise.toml`
4. `Gemfile` or `gems.rb` `ruby` declaration
5. `required_ruby_version` in the gemspec (use its lower bound)

Use the major/minor version, for example `3.3` from `3.3.6`. If the version
cannot be inferred confidently, ask the user before creating the file.

### 4. Create or update `.rubocop.yml`

Create `.rubocop.yml` from
[rubocop.yml.template](../assets/rubocop/rubocop.yml.template) if it does not
exist.

Replace:

- `__RUBY_VERSION__`
- the full `  # __OPTIONAL_PLUGINS__` line

Replace the placeholder line with one line per plugin from step 1, for
example:

```yaml
  - rubocop-rake
  - rubocop-rspec
```

If no optional surface is detected, remove the placeholder line entirely.

Do not leave `__OPTIONAL_PLUGINS__` or `__RUBY_VERSION__` in the generated
`.rubocop.yml`.

If `.rubocop.yml` already exists, inspect it and ask the user before changing
it. Merge only missing compatible baseline rules and plugins.

Do NOT duplicate plugin entries or rule blocks. Preserve existing plugin order,
inheritance, excludes, and project-specific configuration unless the user
approves changing them.

If the existing file lists these plugins under `require:`, report it in the
change plan. Every plugin named in this component registers through `plugins:`
(RuboCop 1.72 and later). RuboCop still loads such a plugin from `require:`,
but prints a migration warning on every run. Propose moving the entries to
`plugins:`.

### 5. Add the `ruby-lint` hook

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes, add the hook from
  [hooks.nix.template](../assets/rubocop/hooks.nix.template) into the
  `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.
- If no, add the hook from
  [pre-commit-hooks.yaml.template](../assets/rubocop/pre-commit-hooks.yaml.template)
  to the `repos` list of `.pre-commit-config.yaml`. Create that file if it
  does not exist.

Do NOT apply both. Do NOT duplicate a `ruby-lint` hook that already exists.

The hook runs `bundle exec rubocop --format quiet` on the whole project.

### 6. Validate

Run the following command, or tell the user to run it after `bundle install`:

```bash
bundle exec rubocop
```

## Important Notes

- Hooks and CI are check-only. Do NOT add `-a`, `-A`, or `--autocorrect` to
  either. The developer runs autocorrection.
- The hook does not pass file names. RuboCop ignores `AllCops: Exclude` for
  files named on the command line unless `--force-exclusion` is also given,
  and a whole-project run is what CI runs.
- The template sets only what differs from the RuboCop defaults. In
  particular it does not relax the `Metrics` cops.
- `NewCops: enable` activates cops that a RuboCop or plugin release adds. A
  gem update can therefore fail the gate without a code change; fix the
  offenses in the same change as the update.
- A plugin listed in `.rubocop.yml` whose gem is not installed makes RuboCop
  exit 2. Keep the `Gemfile` and the `plugins` list in step.

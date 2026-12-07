# Setup RuboCop

Add RuboCop with Rails-oriented plugins and a strict configuration to the project.

Component `rubocop` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Steps

### 1. Add gems to `Gemfile`

Add the following gems to the `development, test` group. Do NOT duplicate gems that already exist.

```ruby
gem 'rubocop', require: false
gem 'rubocop-minitest', require: false
gem 'rubocop-performance', require: false
gem 'rubocop-rails', require: false
gem 'rubocop-rake', require: false
gem 'rubocop-thread_safety', require: false
```

### 2. Infer the Ruby target version

Before creating `.rubocop.yml`, infer the Ruby version from the first reliable source available:

1. `.ruby-version`
2. `.tool-versions`
3. `mise.toml`
4. `Gemfile` or `gems.rb` `ruby` declaration

Use the inferred major/minor version, for example `3.3` from `3.3.6`. If the version cannot be inferred confidently, ask the user before creating the file. Do not leave the `__RUBY_VERSION__` placeholder in `.rubocop.yml`.

### 3. Create `.rubocop.yml`

If `.rubocop.yml` does not exist, create it using
[rubocop.yml.template](../assets/rubocop/rubocop.yml.template), replacing
`__RUBY_VERSION__` with the inferred target version.

If `.rubocop.yml` already exists, inspect it and ask the user before changing
it. Merge only missing compatible plugins and rules; Do NOT duplicate plugin
entries or rule blocks. Preserve existing plugin order, inheritance, excludes,
and project-specific settings unless the user approves changing them.

### 4. Create `bin/rubocop` wrapper (optional)

If `bin/rubocop` does not exist, create it:

```ruby
#!/usr/bin/env ruby
# frozen_string_literal: true

ARGV.unshift("--config", File.expand_path("../.rubocop.yml", __dir__))
load Gem.bin_path("rubocop", "rubocop")
```

Make it executable.

## Important Notes

- Do NOT include `rubocop-sorbet`. That belongs in the `sorbet` component ([sorbet.md](sorbet.md)).
- `NewCops: enable` ensures newly added cops are automatically active.
- The Rails cops explicitly listed are safety-critical rules that should always be enabled regardless of defaults.

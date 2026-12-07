# ERB Lint

Add erb_lint for ERB templates, with the ERB safety linter enabled.

Component `erb` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- A RuboCop configuration. The `Rubocop` linter in the template inherits
  `.rubocop.yml`. If it does not exist, tell the user to run
  `/setup-rails-project components=rubocop` first ([rubocop.md](rubocop.md)).

## Steps

### 1. Add gem to `Gemfile`

Add to the `development, test` group. Do NOT duplicate if already present.

```ruby
gem 'erb_lint', require: false
```

erb_lint depends on `better_html` and uses it as a parser. Do not add
`better_html` to the `Gemfile` for linting.

### 2. Create `.erb_lint.yml`

If neither `.erb_lint.yml` nor `.erb-lint.yml` exists, create `.erb_lint.yml`
in the Rails root using
[erb_lint.yml.template](../assets/erb/erb_lint.yml.template).

If `.erb_lint.yml` already exists, inspect it and ask the user before changing
it. Merge the missing linters from the template without removing
project-specific excludes, linters, or parser settings.

If only `.erb-lint.yml` exists, erb_lint still reads it but reports the name as
deprecated on every run. Propose renaming it to `.erb_lint.yml` in the change
plan, then merge as above. Do not keep both files.

Check an existing file for `SpaceIndentation: width:`. erb_lint rejects that
key and aborts; the valid key is `tab_width`. Propose the fix.

Disable `HardCodedString` only when the application is not localized, and say
so in the change plan.

### 3. Check for a `better_html` initializer

Do not create `config/initializers/better_html.rb`. The `ErbSafety` linter
runs the `better_html` safety checks statically.

If the initializer already exists, check how the `Gemfile` declares
`better_html`. When the gem is in the `development, test` group or carries
`require: false`, the `BetterHtml` constant is not loaded at boot and the
initializer raises `NameError`. Report this and ask the user to choose: remove
the initializer, or make `better_html` a default-group gem that validates
templates at runtime. Do not change it without that decision.

### 4. Add the `erb-lint` hook (optional)

Offer this only when the repository already has a hook framework. The hook
lints every template, so it is slower than `ruby-lint`.

For git-hooks.nix:

```nix
erb-lint = mkHook "erb-lint" "bundle exec erb_lint --config .erb_lint.yml --lint-all";
```

For pre-commit, add a `repo: local` hook with the same `entry`,
`language: system`, `pass_filenames: false`, and `files: '\.erb$'`.

When the Rails root is not the repository root, wrap the entry as
`bash -c 'cd <rails-root> && bundle exec erb_lint --config .erb_lint.yml --lint-all'`.

### 5. Validate

Run the following command, or tell the user to run it after `bundle install`:

```bash
bundle exec erb_lint --config .erb_lint.yml --lint-all
```

## Important Notes

- The executable is `erb_lint`. `erblint` still works but prints a deprecation
  warning.
- Always pass `--config .erb_lint.yml`. Without it, a missing configuration
  file makes erb_lint fall back to its defaults and pass. With it, a missing
  file is an error.
- Do NOT pass `--allow-no-files`. Without it, erb_lint fails when the glob
  matches no template, which is what a gate must do.
- Do NOT pass `--autocorrect` in a hook or in CI.
- The CI step is owned by the `ci` component ([ci.md](ci.md)). Do not edit the
  workflow from here.

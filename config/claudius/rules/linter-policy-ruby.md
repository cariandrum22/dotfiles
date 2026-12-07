## Linter and Formatter Configuration Policy - Ruby

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-ruby-lint` skill for a Ruby project, or the `/setup-rails-project` skill for a
> Rails application; this file states what is required and why.

### Required Tools

1. **RuboCop** (REQUIRED - Linter and Format Checker)
   - One tool for style, layout, lint, and metrics. Do NOT add a second formatter.
   - Check: `bundle exec rubocop` (exits 1 on an offense, 2 on a configuration error)
   - Fix, by the developer only: `bundle exec rubocop -a` (safe) or `-A` (all)
   - Installed through the `Gemfile` and run through Bundler, so that the hook, CI, and
     the editor use the versions in `Gemfile.lock`

2. **RuboCop plugins** (REQUIRED where the surface exists)

   | Surface | Plugins |
   |---|---|
   | every project | `rubocop-performance`, `rubocop-thread_safety` |
   | `Rakefile` or `.rake` files | `rubocop-rake` |
   | Minitest | `rubocop-minitest` |
   | RSpec | `rubocop-rspec` |
   | Rails | `rubocop-rails`; with RSpec also `rubocop-rspec_rails` |
   | factory_bot with RSpec | `rubocop-factory_bot` |
   | Capybara system or feature tests | `rubocop-capybara` |
   | localized Rails application | `rubocop-i18n` |
   | Sorbet | `rubocop-sorbet` |

   Add a plugin only for a surface the project has. A test-framework plugin for a
   framework the project does not use checks nothing.

3. **Brakeman** (REQUIRED for Rails applications - Security Scanner)
   - Static analysis of the application code
   - Check: `bundle exec brakeman --no-pager`

4. **bundler-audit** (REQUIRED for projects that commit `Gemfile.lock`)
   - Known vulnerabilities in the locked gem versions
   - Check: `bundle exec bundler-audit check --update`
   - `/setup-rails-project` sets it up for Rails. No skill sets it up for other Ruby
     projects; add the command to their CI by hand.

5. **Static type checker** (OPTIONAL - one per project)
   - Ruby has two maintained type systems: Sorbet (inline signatures) and RBS with Steep
     (separate signature files). This policy does not require either, and does not prefer
     one where a project already uses the other.
   - `/setup-ruby-lint components=sorbet` sets up Sorbet. No skill sets up Steep; a
     project that uses it keeps its own setup.
   - A project that adopts a type checker MUST gate on it. See [Type Checking](#type-checking).

Not part of this policy: the choice of language server (Ruby LSP, Solargraph) is left
to the developer, and no hook or CI job depends on one. Code-smell detectors such as
Reek are not required, and no skill sets them up.

### RuboCop Configuration

Create `.rubocop.yml` in the project root:

```yaml
plugins:
  - rubocop-performance
  - rubocop-thread_safety
  # plus the plugins for the surfaces the project has

AllCops:
  NewCops: enable
  TargetRubyVersion: 3.4 # the project's Ruby, major.minor
  SuggestExtensions: false
  Exclude:
    - "bin/*"
    - "vendor/**/*"
    - "node_modules/**/*"
    - "log/**/*"
    - "tmp/**/*"

# Stricter than the RuboCop default of 120.
Layout/LineLength:
  Max: 100

# Blocks that are DSL bodies, not methods.
Metrics/BlockLength:
  Exclude:
    - "*.gemspec"
    - "Rakefile"
    - "**/*.rake"
    - "spec/**/*"
```

Rules for this file:

- **Start from the defaults.** Every cop keeps its RuboCop default unless the file
  says otherwise. The `Metrics` defaults (`MethodLength` 10, `AbcSize` 17,
  `CyclomaticComplexity` 7, `PerceivedComplexity` 8) are the policy. Raise one only
  per project, with the reason in a comment.
- **`plugins:`, not `require:`.** Every plugin in the table registers through the plugin
  system of RuboCop 1.72 and later. Under `require:` it still loads, but RuboCop prints
  a migration warning on every run.
- **`NewCops: enable`.** New cops apply as soon as a gem update brings them. Fix the
  offenses in the change that updates the gem.
- **No preset that disables departments.** `rubocop-rails-omakase`, which `rails new`
  generates, disables every cop department and re-enables a short list of layout and
  style cops. It does not satisfy this policy on its own.
- **Disable with a reason.** An inline `# rubocop:disable` names the cop and carries a
  comment that says why. `.rubocop_todo.yml` is a temporary baseline for an existing
  codebase, not a place for new offenses.

A Rails application adds `rubocop-rails` and `rubocop-rake`, and excludes
`db/schema.rb`, `storage/**/*`, `config/routes.rb`, and `config/environments/*.rb`
where the template of `/setup-rails-project` does.

### Check-Only Gates

Hooks and CI only check. A formatter or an auto-fixer is run by the developer, never by
a hook or a CI job.

| Gate | Command | Fails closed because |
|---|---|---|
| Lint | `bundle exec rubocop` on the whole project | a missing plugin gem or an invalid configuration exits 2 |
| ERB templates (Rails) | `bundle exec erb_lint --config .erb_lint.yml --lint-all` | an explicit `--config` makes a missing file an error; no matching template is an error |
| Translations (Rails) | `bundle exec i18n-tasks health` | missing, unused, and non-normalized keys fail; finding no keys fails |
| Security | `bundle exec brakeman --no-pager` | warnings exit 3, parse errors exit 7 |
| Dependencies | `bundle exec bundler-audit check --update` | `--update` refreshes the advisory database and exits 1 when it cannot |
| Types (when adopted) | `bundle exec srb tc` | a missing `sorbet/config` is an error |
| Tests and coverage | `bin/rails test` or `bundle exec rspec` with SimpleCov | coverage below the threshold exits 2 |

Do NOT weaken a gate with any of these:

- `rubocop -a`, `rubocop -A`, `erb_lint --autocorrect`, or `i18n-tasks normalize` in a
  hook or in CI
- file names passed to `rubocop` by a hook: RuboCop then ignores `AllCops: Exclude`
  unless `--force-exclusion` is also given
- `brakeman --no-exit-on-warn` or `--no-exit-on-error`, or the same keys in
  `config/brakeman.yml`
- `bundler-audit check` without `--update`: an existing advisory database is used as it
  is, however old
- `erb_lint --allow-no-files`
- `continue-on-error` or `|| true` on a gate step

### Type Checking

Static typing is the project's decision. Once a project adopts a checker, these rules
apply:

- **One checker.** Do not run Sorbet and Steep on the same code.
- **The check is a gate.** `bundle exec srb tc`, or `bundle exec steep check`, runs in a
  hook or in CI and blocks on an error.
- **Files must opt in.** Sorbet reports no type error in a `# typed: false` file, so a
  project in which every file is `typed: false` passes without being checked. With
  Sorbet, enable `Sorbet/TrueSigil` from `rubocop-sorbet` so that source files outside
  the test trees are `# typed: true` or stricter:

  ```yaml
  Sorbet/TrueSigil:
    Enabled: true
    Exclude:
      - "spec/**/*"
      - "test/**/*"
  ```

  Files that cannot reach `typed: true` yet are listed in that `Exclude`, one path
  each. Do not disable the cop.
- **Generated signatures are committed and current.** With Sorbet, `sorbet/rbi` is
  generated by Tapioca and committed; regenerate it in the change that updates a gem or
  a model.

### Rails Additions

`/setup-rails-project` implements these as opt-in components:

- **ERB**: `erb_lint` with the `ErbSafety` linter, configured in `.erb_lint.yml`
- **Translations**: `i18n-tasks`, and `rubocop-i18n` with `I18n/RailsI18n` enabled
- **Migrations and schema**: `strong_migrations` with `target_version` set to the
  production database version, and `database_consistency` in CI
- **Autoloading**: `bin/rails zeitwerk:check` in CI

### Testing and Coverage

`code-coverage-policy.md` sets the thresholds. For Ruby the tool is SimpleCov, started
before any application code is loaded:

```ruby
require 'simplecov'
SimpleCov.start do
  enable_coverage :branch
  minimum_coverage line: 90, branch: 85
end
```

Use `SimpleCov.start 'rails'` in a Rails application. The test command is the coverage
gate; do not add a separate coverage job.

### Best Practices

1. **Run tools through Bundler**: `bundle exec <tool>`, or the `bin/` wrapper that
   `rails new` generates, so that every environment uses the locked versions
2. **Whole-project checks**: the hook and CI run the same command on the same files
3. **Security findings are reviewed, not skipped**: an entry in `config/brakeman.ignore`
   carries a `note`, and an ignored advisory carries a reason
4. **Update gems deliberately**: a RuboCop or plugin update can add cops; treat the new
   offenses as part of the update
5. **Immutability**: keep `# frozen_string_literal: true` in every file
   (`Style/FrozenStringLiteralComment` is enabled by default) and prefer transformations
   over mutation

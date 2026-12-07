# Capybara Lint

Add rubocop-capybara so that RuboCop checks system and feature tests.

Component `capybara` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- A RuboCop configuration. If `.rubocop.yml` does not exist, tell the user to
  run `/setup-rails-project components=rubocop` first ([rubocop.md](rubocop.md)).

## Steps

### 1. Add gem to `Gemfile`

Add to the `development, test` group. Do NOT duplicate if already present.

```ruby
gem 'rubocop-capybara', require: false
```

### 2. Add plugin to `.rubocop.yml`

If `.rubocop.yml` exists, inspect it and ask the user before changing it. Add
`rubocop-capybara` to the `plugins` list only if it is missing, and preserve the
existing plugin order and project-specific RuboCop settings.

Do not add a rule block. With `NewCops: enable` from the `rubocop` component,
every Capybara cop except `Capybara/AmbiguousClick` is active, and
`Capybara/RSpec/NegationMatcher` already defaults to `have_no`.

### 3. Migrate obsolete cop names

rubocop-capybara 3 moved the RSpec matcher cops into the `Capybara/RSpec`
department. If `.rubocop.yml` configures one of the old names, RuboCop prints a
`has the wrong namespace` warning on every run. Propose the rename in the
change plan:

| Old name | Current name |
|---|---|
| `Capybara/CurrentPathExpectation` | `Capybara/RSpec/CurrentPathExpectation` |
| `Capybara/MatchStyle` | `Capybara/RSpec/MatchStyle` |
| `Capybara/NegationMatcher` | `Capybara/RSpec/NegationMatcher` |
| `Capybara/SpecificMatcher` | `Capybara/RSpec/SpecificMatcher` |
| `Capybara/VisibilityMatcher` | `Capybara/RSpec/VisibilityMatcher` |

### 4. Validate

The `rubocop` gate runs these cops. Run `bundle exec rubocop`, or tell the user
to run it after `bundle install`.

## Important Notes

- The Capybara cops inspect only test paths: `spec/`, `test/`, `*_spec.rb`,
  `*_steps.rb`, and `features/step_definitions/`.
- `Capybara/RSpec/NegationMatcher` with `have_no` enforces `have_no_text` over
  `not_to have_text`. The negated matcher waits for the full Capybara timeout
  before it passes.

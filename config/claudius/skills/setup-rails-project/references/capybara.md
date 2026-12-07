# Setup Capybara Lint

Add rubocop-capybara to enforce best practices in system tests.

Component `capybara` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- RuboCop must be installed. If not, tell the user to run
  `/setup-rails-project components=rubocop` first ([rubocop.md](rubocop.md)).

## Steps

### 1. Add gem to `Gemfile`

Add to the `development, test` group. Do NOT duplicate if already present.

```ruby
gem 'rubocop-capybara', require: false
```

### 2. Add plugin to `.rubocop.yml`

If `.rubocop.yml` does not exist, tell the user to run
`/setup-rails-project components=rubocop` first ([rubocop.md](rubocop.md)).

If `.rubocop.yml` exists, inspect it and ask the user before changing it. Add
`rubocop-capybara` to the `plugins` list only if it is missing, and preserve the
existing plugin order and project-specific RuboCop settings.

### 3. Add strict Capybara rules

Ensure the following Capybara rules are present. If equivalent rules already
exist, preserve the current values and ask the user before changing them. Do not
append duplicate rule blocks.

```yaml
# ── Capybara ─────────────────────────────────────────
Capybara/CurrentPathExpectation:
  Enabled: true

Capybara/MatchStyle:
  Enabled: true

Capybara/NegationMatcher:
  EnforcedStyle: have_no

Capybara/SpecificActions:
  Enabled: true

Capybara/SpecificFinders:
  Enabled: true

Capybara/SpecificMatcher:
  Enabled: true

Capybara/VisibilityMatcher:
  Enabled: true
```

## Important Notes

- `SpecificFinders` enforces `find_by_id` over `find('#id')` for clarity.
- `SpecificMatcher` enforces specific matchers like `have_button` over generic `have_selector('button')`.
- `SpecificActions` enforces `click_button` over `find('button').click`.
- `NegationMatcher: have_no` enforces `have_no_text` over `not_to have_text` for faster test execution (no implicit wait on negation).

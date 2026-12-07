# Test Coverage

Add SimpleCov with line and branch coverage thresholds, so that the test
command is also the coverage gate.

Component `testing` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Steps

### 1. Detect the test framework

Use RSpec when `rspec-rails` is present in `Gemfile` or the project has a
`spec/` directory. Otherwise use Minitest.

### 2. Add gems to `Gemfile`

Add to the `test` group, or to `development, test` when the project has no
separate `test` group. Do NOT duplicate gems that already exist.

```ruby
gem 'simplecov', require: false
```

### 3. Install SimpleCov in the test boot path

First check whether SimpleCov is already configured in `test/test_helper.rb`,
`spec/spec_helper.rb`, `spec/rails_helper.rb`, or `.simplecov`. If it is
already configured, do not add a duplicate block; inspect the current
thresholds and ask the user before changing them.

If SimpleCov is not configured, add this block at the very top of the helper
file, before any other requires:

```ruby
require 'simplecov'
SimpleCov.start 'rails' do
  enable_coverage :branch
  minimum_coverage line: 90, branch: 85
end
```

For Minitest, the helper is `test/test_helper.rb`. If it does not exist, create
it using [test_helper.rb.template](../assets/testing/test_helper.rb.template).

For RSpec, the helper is `spec/spec_helper.rb` when it exists and the spec
files load it; otherwise `spec/rails_helper.rb`. If the selected RSpec helper
file does not exist, create the minimal helper needed by the project and place
the SimpleCov block before requiring Rails or RSpec support files. Do not add
SimpleCov only to `test/test_helper.rb` in an RSpec project.

### 4. Add `coverage/` to `.gitignore`

If `.gitignore` exists, check whether it already contains `coverage/`. If not,
show the proposed `coverage/` addition and ask the user before appending it.

If `.gitignore` does not exist, create it with `coverage/` as the sole entry.

### 5. Validate

Tell the user to run the full test command after `bundle install`:
`bin/rails test` for Minitest or `bundle exec rspec` for RSpec.

## Important Notes

- SimpleCov MUST start before `rails/test_help`, `rails_helper`, or any
  application code is loaded. Files loaded earlier are not measured. A
  preloader such as Spring keeps the application loaded and has the same
  effect; do not run the coverage gate through it.
- The thresholds are line 90% and branch 85%, the standard requirement of
  `code-coverage-policy.md`. Below a threshold SimpleCov makes the test
  command exit 2, in CI as long as SimpleCov is loaded by the relevant helper
  before application boot.
- The `rails` profile also counts files under `app/` and `lib/` that no test
  loaded, as uncovered. A run that executes no tests therefore fails the
  thresholds instead of passing.
- The thresholds apply to the whole suite. Running a single test file fails
  them; that is expected and is not a reason to lower them.
- The CI step is owned by the `ci` component ([ci.md](ci.md)).

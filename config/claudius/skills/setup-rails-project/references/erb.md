# Setup ERB Lint

Add ERB template linting, safe HTML parsing, and formatting to the project.

Component `erb` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Steps

### 1. Add gems to `Gemfile`

Add to the `development, test` group. Do NOT duplicate gems that already exist.

```ruby
gem 'erb_lint', require: false
gem 'better_html', require: false
gem 'htmlbeautifier', require: false
```

### 2. Create `.erb-lint.yml`

If `.erb-lint.yml` does not exist, create it in the Rails root using
[erb-lint.yml.template](../assets/erb/erb-lint.yml.template).

If `.erb-lint.yml` already exists, inspect it and ask the user before changing
it. Merge missing baseline linters without removing project-specific excludes,
linters, or parser settings.

### 3. Create `config/initializers/better_html.rb`

If `config/initializers/better_html.rb` does not exist, create it using
[better_html.rb.template](../assets/erb/better_html.rb.template). This enforces safe
HTML parsing rules that prevent XSS in ERB templates.

If the initializer already exists, inspect it and ask the user before changing
it. Preserve project-specific BetterHtml settings and only merge missing safety
settings when approved.

### 4. Add to CI

If `.github/workflows/ci.yml` exists, inspect it and ask the user before
changing it. Add the following step to the `lint` job only when there is no
equivalent ERB lint step already present. Do NOT duplicate an existing
`erblint`, `erb_lint`, or ERB template lint step. Preserve the existing workflow
configuration: triggers, jobs, dependency setup, Bundler setup, and job
structure unless the user approves changing them:

```yaml
- name: Lint ERB templates
  run: bundle exec erblint --lint-all
```

### 5. Optionally add pre-commit hook

If the project uses git-hooks.nix, suggest adding an erb-lint hook:

```nix
erb-lint = mkHook "erb-lint" "bash -c 'cd apps/<app-dir> && bundle exec erblint --lint-all'";
```

## Important Notes

- `better_html` enforces that ERB templates produce valid HTML and prevents unsafe interpolation patterns that could lead to XSS.
- `htmlbeautifier` provides consistent ERB formatting. erb_lint can auto-correct formatting issues using it.
- The configuration is strict: accessibility linting is enabled, self-closing tags are enforced, and unsafe HTML patterns are blocked.

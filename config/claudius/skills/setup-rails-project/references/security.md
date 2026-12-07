# Security Scanning

Add Brakeman (static analysis of the application) and bundler-audit (known
vulnerabilities in the locked gems).

Component `security` of `/setup-rails-project`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Steps

### 1. Add gems to `Gemfile`

Add the following gems to the `development, test` group. Do NOT duplicate gems that already exist.

```ruby
gem 'brakeman', require: false
gem 'bundler-audit', require: false
```

### 2. Check that the gates can fail

Both tools fail closed by default. Inspect the existing configuration for the
settings that turn that off, and report each one in the change plan:

- `config/brakeman.yml` with `:exit_on_warn: false` or `:exit_on_error: false`,
  or a command that passes `--no-exit-on-warn` or `--no-exit-on-error`.
- A bundler-audit command without `--update`. bundler-audit downloads the
  advisory database only when it has none; an existing copy is used as it is,
  however old.
- `Gemfile.lock` listed in `.gitignore`. bundler-audit reads the lock file and
  fails without it, so an application must commit it.

Do not create `bin/brakeman` or `bin/bundler-audit`. `rails new` generates
them; use them when they exist.

### 3. Review the ignore lists

If `config/brakeman.ignore` exists, every entry needs a `note` that says why
the warning is accepted. If `config/bundler-audit.yml` or `.bundler-audit.yml`
ignores an advisory, the reason belongs in a comment next to it. Report entries
without a reason; do not remove them.

### 4. Validate

Run the following commands, or tell the user to run them after
`bundle install`:

```bash
bundle exec brakeman --no-pager --ensure-ignore-notes --ensure-no-obsolete-ignore-entries
bundle exec bundler-audit check --update
```

## Important Notes

- Brakeman exits 3 when it reports a warning, 7 when it could not parse a file,
  and 4 when the directory is not a Rails application. All three fail the gate.
- `--ensure-ignore-notes` fails when an ignored warning has no note, and
  `--ensure-no-obsolete-ignore-entries` fails when an ignore entry no longer
  matches a warning.
- The `bin/brakeman` that `rails new` generates adds `--ensure-latest`, which
  fails the scan when a newer Brakeman release exists. The fix is
  `bundle update brakeman`, not removing the flag.
- bundler-audit needs `git` and network access to fetch the advisory
  database. With `--update`, a failed fetch exits 1.
- Both tools run in CI, not in a commit hook: Brakeman scans the whole
  application and bundler-audit needs the network.
- The CI steps are owned by the `ci` component ([ci.md](ci.md)). Do not edit
  the workflow from here.

# Setup Ruby Lint

Set up the quality gates of a Ruby project from opt-in components: RuboCop
with a check-only hook, and Sorbet type checking.

`linter-policy-ruby.md` states what is required and why. The components below
implement that policy for any Ruby project.

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

## Prerequisites

- The project has a root `Gemfile` or `gems.rb`, and `bundle exec` works for
  it.
- In a Nix flake project, the dev shell provides Ruby and Bundler. Preserve
  the existing Bundler workflow.
- Do NOT run `bundle install`, `tapioca`, or any other installation command.
  Tell the user which commands to run.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `rubocop` | RuboCop with the performance and thread-safety plugins, `.rubocop.yml`, and the `ruby-lint` hook | [rubocop.md](references/rubocop.md) |
| `sorbet` | Sorbet with Tapioca and rubocop-sorbet, and the `ruby-typecheck` hook | [sorbet.md](references/sorbet.md) |

Templates live in `assets/<component>/`.

For a Rails application, the `rubocop` component of `setup-rails-project`
replaces the `rubocop` component here. The `sorbet` component is the same for
Rails and non-Rails projects.

## Steps

### 1. Select the components

Every component is opt-in. Read the skill arguments.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly.

- `rubocop`: propose by default. In a Rails application (`rails` in the
  `Gemfile` and `config/application.rb`), do not apply it; tell the user to run
  `setup-rails-project components=rubocop` instead.
- `sorbet`: propose only when the project already uses Sorbet (`sorbet` in the
  `Gemfile` or a `sorbet/` directory) or the user asked for type checking. The
  policy leaves static typing to the project. If the project has a
  `Steepfile`, it already has a type checker; do not propose `sorbet`.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

The `sorbet` component needs a RuboCop configuration. If it is selected and
neither a `rubocop` component is selected nor `.rubocop.yml` exists, report it
and ask whether to add `rubocop`.

### 2. Apply the selected components in order

Apply `rubocop` first, then `sorbet`. For each one, read its reference file and
follow that procedure. When a gem or a setting is already present, do not add
it again, but still check that it matches the procedure.

## After Completion

Summarize which components were set up and which were skipped. Tell the user to
run `bundle install`, then the validation command at the end of each applied
reference. Report a validation command that was not run as not run; do not
report the gate as passing.

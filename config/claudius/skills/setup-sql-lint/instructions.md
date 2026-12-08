# Setup SQL Lint

Add a check-only SQLFluff gate for the tracked `.sql` files: `sqlfluff lint`
with an explicit dialect, run through a script that fails when a file was
skipped instead of linted. It implements the SQL linter policy rule
(`linter-policy-sql.md`).

Passing the gate means that each file parses in the configured dialect and
follows the enabled layout and convention rules. It says nothing about whether
a query is correct, fast, or safe to run as a migration.

**The argument `$ARGUMENTS` is an optional list of `key=value` pairs**:

- `dialect`: SQLFluff dialect (default: `postgres`)
- `templater`: SQLFluff templater (default: `raw`); see
  [templating.md](references/templating.md) before choosing another one
- `max_line_length`: Line length limit (default: `100`)

If no argument is given, use the defaults above.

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

- The project must be a git work tree. The check script takes its file list
  from `git ls-files`.
- `sqlfluff` and `python3` (Python 3.15 or newer) must be on `PATH` where
  hooks and CI run. In a Nix Flake project the hook calls
  `${pkgs.python315}/bin/python3` directly instead of the `python3` of
  `PATH`.
- One SQLFluff release for developers and CI. With the default `rules = all`,
  a release that adds a rule can fail files that did not change.
  - Nix Flake projects: `pkgs.sqlfluff` and `pkgs.python315` in
    `devShells.default.packages`; `flake.lock` is the pin. `git-hooks.nix`
    must be integrated in `flake.nix`. If the hooks wiring is missing, tell
    the user to run `/setup-local-quality-loop components=git-hooks` first.
  - Non-Nix projects: an exact version, for example `sqlfluff==4.5.0`, in the
    project's Python development dependencies, installed into the project's
    virtual environment. `pre-commit` must be installed, or the user handles
    hook integration manually.
- Do NOT run installation commands automatically. Tell the user which commands
  to run.

## Steps

### 1. Determine the hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: use Path A (Nix `git-hooks.nix`).
- If no: use Path B (pre-commit local hooks).

Do NOT apply both paths.

### 2. Create `.sqlfluff`

If `.sqlfluff` does not exist, create it in the project root using the template
in [sqlfluff.template](assets/sqlfluff.template). Replace `__DIALECT__`,
`__TEMPLATER__`, and `__MAX_LINE_LENGTH__` with the arguments, or with the
defaults when no argument was given.

If `.sqlfluff` already exists, inspect it and ask the user before changing it.
Merge only missing baseline values that are compatible with the current dialect,
templater, and project-specific rule choices. Do not replace the file wholesale.
If the SQLFluff settings live in `pyproject.toml`, `setup.cfg`, or `tox.ini`
instead, keep them there and propose the same values.

What the file must provide:

- `dialect`. SQLFluff has no default dialect and stops with an error without
  one. Do NOT guess it: if the repository does not show which database the SQL
  is for, ask.
- `templater`. SQLFluff's own default is `jinja`; the template sets `raw`
  unless the user chose another one.
- `large_file_skip_fail = True`. SQLFluff skips a file over
  `large_file_skip_byte_limit` (default 20000 bytes) with a warning and exits
  0; this setting makes the skip a failure.

Report these settings when an existing configuration has them, because each one
turns findings off: `ignore`, `warnings`, `exclude_rules`, a `rules` list
narrower than `all`, and `large_file_skip_byte_limit` together with
`large_file_skip_fail = False`. Ask the user for the reason for each; do NOT
remove them yourself.

The capitalisation rules default to `consistent`, which SQLFluff judges per
file. If the project has agreed on one style, propose an explicit policy, for
example `capitalisation_policy = upper` under
`[sqlfluff:rules:capitalisation.keywords]`. Do NOT choose a style for the
project.

### 3. Create `scripts/sqlfluff-check.py`

Create it from
[sqlfluff-check.py.template](assets/sqlfluff-check.py.template) and make it
executable. If the script already exists, inspect it and ask the user before
replacing it.

The script lints every tracked `.sql` file that `.sqlfluffignore` does not
exclude, and fails when:

- `sqlfluff` is missing, or no tracked SQL file is left to lint,
- SQLFluff reports a finding, a parse error, or a templating error,
- a file was passed to SQLFluff but is missing from its result (a skipped
  file),
- a finding was downgraded by `warnings = ...`,
- a file contains a `noqa` comment (`--`, `#`, or any line of a block
  `/* */`, any spacing or case) that does not name single rules: no rule
  code, an empty list after `noqa:`, `disable=all`, a rule group, a glob, or
  the `PRS`, `TMP`, or `LXR` category; or an in-file `sqlfluff:` directive
  other than `dialect` or `templater`. Comments are found by a left-to-right
  scan run once per string syntax (also ignoring strings) and line by line,
  so comment openers inside string literals count too,
- a file containing `{` does not render with `sqlfluff render`, or its
  rendered SQL contains such a comment (a template can write one).

It passes `--ignore none`, so an `ignore = ...` entry in a configuration file
does not hide parse or templating errors.

### 4. Add the hook

- Path A: add the hook from [hooks.nix.template](assets/hooks.nix.template) to
  the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`. It uses the
  `mkHook` helper from `/setup-local-quality-loop components=git-hooks`.
- Path B: add the hook from
  [pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to
  the `repos` list of `.pre-commit-config.yaml`. Create the file if it does not
  exist.

Do NOT duplicate a hook that already exists. The hook id is `sqlfluff-lint`. It
runs `./scripts/sqlfluff-check.py` when a `.sql` file, `.sqlfluff`, or
`.sqlfluffignore` is part of the commit, and always lints all tracked files.

If the repository has the earlier hook, whose entry was `sqlfluff lint`,
propose replacing the entry and tell the user what changes: all tracked SQL
files are linted instead of the staged ones, and skipped files, downgraded
findings, and blanket suppressions now fail.

### 5. Exclude files that are not the project's SQL

Generated dumps and vendored SQL belong in `.sqlfluffignore`, which uses the
`.gitignore` syntax. Which files to exclude is the user's decision: list the
candidates and ask. Do NOT add a file to make the gate pass.

### 6. Wire the gate into CI

The CI step is the same command, as a plain `run:` step on the pinned release:

```yaml
- name: SQLFluff check
  run: ./scripts/sqlfluff-check.py
```

If the project already has a CI workflow, propose the step and ask before
changing the workflow. If it has none, tell the user the command; do NOT invent
a workflow file.

### 7. Validate

Run `./scripts/sqlfluff-check.py`, or tell the user to run it. If it cannot be
run, say so; do NOT describe the gate as verified.

- Findings: tell the user to run `sqlfluff fix <paths>` and review the diff.
  Do NOT run it yourself as part of this setup.
- Parse errors in files that are valid SQL for the project's database: the
  dialect is wrong, or the files are templated. Report it; do NOT add
  `ignore = parsing`.
- "not linted" files: SQLFluff skipped the file, for example because it is
  over `large_file_skip_byte_limit`. Whether to raise the limit or to exclude
  the file is the user's decision.
- No tracked SQL file: the gate has nothing to check. Report it; do NOT add a
  placeholder file.

## Important Notes

- Keep hooks and CI check-only. Do NOT add `sqlfluff fix` or `sqlfluff format`
  to hooks or CI.
- Do NOT weaken the gate to make it pass: no `ignore`, `warnings`, or
  `exclude_rules` entries, no `--nofail`, no bare `-- noqa`, and no entries in
  `.sqlfluffignore` without the user's decision. Where one finding is accepted,
  use `-- noqa: <rule code>` on that line and ask the user for the reason.
- Keep one explicit dialect. A directory with SQL for another database gets
  its own `.sqlfluff` with that dialect; do NOT loosen the root configuration.
- The gate does not check whether a migration is safe to run. For a Rails
  application, the `db-safety` component of `/setup-rails-project` adds
  detection of unsafe migrations. For other stacks, tell the user that no gate
  from this skill covers it.
- Do NOT add a second SQL linter or formatter next to SQLFluff. One tool owns
  the SQL layout rules.

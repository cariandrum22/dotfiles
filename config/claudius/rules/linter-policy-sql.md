## Linter and Formatter Configuration Policy - SQL

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-sql-lint` skill; this file states what is required and why.

### Required Gate

The gate is check-only. `sqlfluff fix` and `sqlfluff format` are run by the developer, never
by a hook or a CI job.

| Gate | Command | Required |
| --- | --- | --- |
| Lint and layout (SQLFluff) | `./scripts/sqlfluff-check.py`, which runs `sqlfluff lint` on every tracked `.sql` file that `.sqlfluffignore` does not exclude | always |

The script comes from `/setup-sql-lint`.

### Required Tool

**SQLFluff** is the one tool for SQL: it parses each file in a named dialect, and its rules
cover layout, capitalisation, aliasing, references, and ambiguous constructs.

- Check: `sqlfluff lint`
- Fix (developer only): `sqlfluff fix`, or `sqlfluff format`, which applies a fixed subset
  of the rules

Do NOT add a second SQL linter or formatter next to it. Why SQLFluff and not an alternative:

- `sqruff` (0.40.0, as packaged in nixpkgs) offers the `raw` and `placeholder` templaters
  only, and 22 dialects where SQLFluff 4.5.0 has 28. Jinja-templated SQL cannot be linted
  with that package.
- `sqlfmt` is a formatter for dbt SQL. It does not replace the lint rules.

### Version Pinning

- Pin one SQLFluff release for developers and CI. With the default `rules = all`, a release
  that adds a rule can fail files that did not change.
- Nix Flake projects take `pkgs.sqlfluff` from the dev shell; `flake.lock` is the pin.
- Other projects pin an exact version (`sqlfluff==4.5.0`) in the project's Python
  development dependencies and install it into the project's virtual environment. Do not
  rely on a globally installed SQLFluff.
- Raise the pin as its own change and fix the new findings in that change.

### Configuration

`.sqlfluff` in the repository root:

```ini
[sqlfluff]
dialect = postgres
templater = raw
max_line_length = 100
# A file that sqlfluff skips, for example one over large_file_skip_byte_limit,
# fails the run instead of passing unchecked.
large_file_skip_fail = True
```

Rules for this file:

- **`dialect` is required and explicit.** SQLFluff has no default dialect and stops with an
  error without one. Use the dialect of the database the SQL runs on; `ansi` is not a
  substitute. A directory with SQL for another database gets its own `.sqlfluff` with that
  dialect.
- **`templater = raw` unless the files are templated.** SQLFluff's own default is `jinja`,
  which accepts Jinja syntax and dbt functions in every file. With `raw`, template syntax
  is a parse error. `/setup-sql-lint` describes the `jinja`, `placeholder`, and `dbt`
  templaters and what each one hides.
- **`rules` stays at its default, `all`.** Do NOT set a narrower list, and do NOT add
  `exclude_rules` without a stated reason for each rule.
- **No `ignore`, no `warnings`.** `ignore = parsing` makes a file that SQLFluff cannot parse
  pass, and `warnings = <rules>` turns findings into messages that do not fail the run.
- **`large_file_skip_fail = True`.** SQLFluff skips a file over
  `large_file_skip_byte_limit` (default 20000 bytes) with a warning and exits 0. Raise the
  limit for a large file that must be linted, or exclude the file in `.sqlfluffignore`.
- **Capitalisation.** The capitalisation rules default to `consistent`, which is judged per
  file: one file in upper case and another in lower case both pass. A project that has
  agreed on one style sets it explicitly, for example `capitalisation_policy = upper`
  under `[sqlfluff:rules:capitalisation.keywords]`.
- Keep the settings in `.sqlfluff`. SQLFluff also reads `pyproject.toml`, `setup.cfg`, and
  `tox.ini`; a project that already uses one of them keeps a single location.

Generated dumps and vendored SQL are excluded in `.sqlfluffignore`, which uses the
`.gitignore` syntax. Each entry is a decision of the project owner.

### Gates That Pass Without Checking

Each of these exits 0 with plain `sqlfluff lint`. The script fails on all of them.

| What happens with the plain tool | Why it is not a pass |
| --- | --- |
| the path contains no SQL file | nothing was linted |
| a file is over `large_file_skip_byte_limit` | it is skipped with a warning |
| a file is named explicitly but matches `.sqlfluffignore` | it is skipped with a warning |
| `ignore = parsing` or `ignore = templating` is configured | files that cannot be parsed or rendered report nothing |
| `warnings = <rules>` is configured | findings are printed as warnings |
| a line ends in a bare `-- noqa` | every finding on the line is hidden, parse errors included |
| `# noqa: disable=all`, a `noqa` on a later line of a block comment, or a Jinja expression that renders to a `noqa` comment | the same, in forms a search for `-- noqa` misses |
| a file starts with `-- sqlfluff:ignore:parsing` or `-- sqlfluff:rules:<list>` | the file switches its own checks off |

The script lints the tracked files that `.sqlfluffignore` does not exclude, so the third
case cannot occur there. It passes `--ignore none`, which overrides `ignore` from every
configuration file, and it compares the files it passed with the files in SQLFluff's result.

### Suppressions

- `-- noqa: <rule code>` on the line, with the reason in a comment. A bare `-- noqa` and
  `-- noqa: disable=all` are not allowed, in a `--`, `#`, or block comment alike.
- In-file `-- sqlfluff:` directives are allowed for `dialect` and `templater` only. Every
  other setting belongs in `.sqlfluff`, where a change to it is reviewed.

### Scope

The gate shows that each file parses in the configured dialect and follows the enabled
rules. It does not show that a query is correct or fast, and it does not check whether a
migration is safe to run. Migration safety belongs to the framework: for Rails, the
`db-safety` component of `/setup-rails-project`.

### CI/CD Integration

Run the gate as a plain `run:` step with the pinned release:

```yaml
- name: SQLFluff check
  run: ./scripts/sqlfluff-check.py
```

Locally the same script is a commit hook that runs when a `.sql` file, `.sqlfluff`, or
`.sqlfluffignore` is part of the commit. It always lints all tracked files.

### Editor Integration

Use an editor integration that runs the project's pinned SQLFluff, so that the editor shows
the findings of the gate. `sqlfluff lint --stdin-filename <path> -` lints a buffer with the
configuration of the file's location. Fixing on save is the developer running the fixer;
hooks and CI only check.

# Setup Python Lint

Add three check-only gates to a Python project: Ruff as linter, Ruff as
formatter, and mypy in strict mode as type checker. All three run in the
project's own environment through one script, so that mypy sees the project's
dependencies and Ruff is the version the project pins. The Ruff rule set
favors a functional style: immutability, comprehensions, explicit types, and
small functions. This implements the Python linter policy rule
(`linter-policy-python.md`).

**The argument `$ARGUMENTS` is optional**: the lowest Python version the
project supports (e.g. `3.12`). If it is not given, take the lower bound of
`requires-python` in `[project]` of `pyproject.toml`, then `.python-version`.
If none can be detected, ask the user.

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

- The project must have a `pyproject.toml` in the root. If not, tell the user
  to create one first (`uv init`, `poetry init`, or manually).
- Ruff and mypy must be development dependencies of the project, installed in
  the same environment as the project's own dependencies. A mypy that runs
  from another environment cannot see those dependencies.
- For Nix Flake projects: `git-hooks.nix` must be integrated in `flake.nix`.
  If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.
- For non-Nix projects: `pre-commit` must be installed, or the user handles
  hook integration manually.
- Do NOT run installation commands automatically. Tell the user which
  commands to run; the package manager is the project's choice.

## What it sets up

| File | Purpose |
| --- | --- |
| `pyproject.toml` | `[tool.ruff]`, `[tool.ruff.lint]`, `[tool.mypy]`; the only place for rule selection and type-checking options |
| `scripts/python-lint-check.sh` | runs one gate in the project environment and fails when a tool exits 0 without applying the configuration |
| hooks | `ruff-check`, `ruff-format-check`, `mypy-check` |

## Steps

### 1. Determine the hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: use Path A (Nix `git-hooks.nix`).
- If no: use Path B (pre-commit local hooks).

Do NOT apply both paths.

### 2. Detect how the project runs its tools

Detect the package manager; do NOT introduce one.

| Found | The script runs each tool as | Lock file check |
| --- | --- | --- |
| `uv.lock` | `uv run --locked --quiet -- <tool>` | built in: `--locked` fails when `uv.lock` is outdated |
| `poetry.lock` | `poetry run <tool>` | `poetry check --lock`, run by the script first |
| neither | `<tool>` from `PATH` | none |

In the last case the environment must be activated where hooks and CI run
(a virtual environment, or a Nix dev shell whose Python has the project's
dependencies and mypy in one environment). If the repository has both lock
files, or uses another manager, ask the user and set `PYTHON_LINT_RUNNER`
(`uv`, `poetry`, or `none`) in the hook and CI environment.

### 3. Make Ruff and mypy development dependencies

Check `pyproject.toml` for `ruff` and `mypy` in the development dependencies
(`[dependency-groups]`, `[tool.poetry.group.dev.dependencies]`, or
`[project.optional-dependencies]`). If one is absent, tell the user the
command for the detected manager:

- uv: `uv add --dev ruff mypy`
- Poetry: `poetry add --group dev ruff mypy`
- otherwise: add both to the project's development requirements and install
  them into the project environment

For Nix Flake projects, do NOT add the standalone `pkgs.mypy` to the dev
shell as the type checker: it runs on its own interpreter and reports every
third-party import as missing. `pkgs.ruff` in the dev shell is fine as long
as its version matches `required-version`.

### 4. Add the configuration to `pyproject.toml`

Inspect `pyproject.toml` for Ruff and mypy sections independently. Do not skip
mypy setup just because Ruff is already configured, and do not replace existing
project-specific Ruff or mypy settings wholesale.

If all relevant Ruff sections are missing, add the Ruff sections from
[pyproject.ruff.toml.template](assets/pyproject.ruff.toml.template). If
`[tool.ruff]` already exists, leave it in place and verify it in step 5.

If `[tool.mypy]` is missing, add the `[tool.mypy]` section from the same
template. If `[tool.mypy]` already exists, leave it in place and verify it in
step 5.

Replace the placeholders in the sections you add:

| Placeholder | Value | Source |
| --- | --- | --- |
| `__RUFF_VERSION__` | e.g. `0.17.6` | the Ruff version installed in the project environment (`ruff --version` through the runner) |
| `__MYPY_PYTHON_VERSION__` | e.g. `3.12` | the lowest supported Python version |
| `__TARGET_VERSION__` | e.g. `py312` | only when `[project]` has no `requires-python`; then uncomment the `target-version` line |

Use unquoted replacement values. The template already includes TOML quotes around
these placeholders.

Then adjust `files` in `[tool.mypy]` to the directories that hold the
project's Python code. The gate runs `mypy` without arguments, so this list is
exactly what is type-checked; a directory that does not exist makes mypy fail.

[configuration.md](references/configuration.md) explains each setting, the
handling of dependencies without type information, and frameworks that read
annotations at run time.

### 5. Verify the strict configuration

For configuration that already existed, compare it with the template and
report every setting that is missing or weaker. Do NOT overwrite. Let the user
decide.

Settings the policy requires:

| Setting | Required | Why |
| --- | --- | --- |
| `[tool.ruff]` `required-version` | an exact `==` pin | every run uses the same rule set; another version fails |
| `[tool.ruff.lint]` `select` | contains `F`, `E`, `I`, `B`, `UP`, `ANN`, `S`, `C4`, `SIM`, `RET`, `FBT`, `T20`, `ERA`, `PGH`, `RUF` | the core of the rule set |
| rule options | under `[tool.ruff.lint]`, not directly under `[tool.ruff]` | the top-level form is deprecated and Ruff warns about it |
| `[tool.mypy]` `strict` | `true` | the strict flag group |
| `[tool.mypy]` `warn_unreachable`, `warn_unused_configs` | `true` | not part of `strict` |
| `[tool.mypy]` `files` | lists every source directory | code outside it is not checked |
| `[tool.mypy]` `ignore_missing_imports` | absent at the top level | it turns every unresolved import into `Any` without a message |

Also report removed or renamed rule codes. Ruff rejects removed ones such as
`ANN101` and `ANN102`; `TCH` is the former name of `TC`.

### 6. Create `scripts/python-lint-check.sh`

If `scripts/python-lint-check.sh` does not exist, create it from
[python-lint-check.sh.template](assets/python-lint-check.sh.template) and make
it executable. If the script already exists, inspect it and ask the user
before changing it.

The script takes the gate name as its argument:

| Gate | Command | Also fails when |
| --- | --- | --- |
| `ruff-check` | `ruff check --no-fix` | Ruff selects no Python file; Ruff prints a `warning:` line |
| `ruff-format-check` | `ruff format --check` | same as above; the run reports no formatted file (`[tool.ruff.format]` excludes every file) |
| `mypy-check` | `mypy` | mypy reports an unrecognized option or an override section that matches no module, or no `Success: ... in N source file(s)` line with N > 0 |

### 7. Add the hooks

- Path A: add the hooks from [hooks.nix.template](assets/hooks.nix.template)
  to the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.
- Path B: add the hooks from
  [pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to
  the `repos` list of `.pre-commit-config.yaml`. Create the file if it does
  not exist.

Do NOT duplicate hooks that already exist. If the repository has hooks from
`astral-sh/ruff-pre-commit` or `pre-commit/mirrors-mypy`, follow "Replacing
mirror hooks" in [configuration.md](references/configuration.md).

### 8. Report conflicting tools

If the project has any of the following next to Ruff, list them and tell the
user to resolve the overlap. Do NOT remove anything automatically.

| Tool | Detection | Replaced by |
| --- | --- | --- |
| flake8, pyflakes, pycodestyle | `.flake8`, `[flake8]` in `setup.cfg`, entries in dependencies | Ruff `F`, `E`, `W` rules |
| Black, autopep8 | `[tool.black]`, entries in dependencies | `ruff format` |
| isort | `[tool.isort]`, entry in dependencies | Ruff `I` rules |
| pylint | `.pylintrc`, `[tool.pylint]`, entry in dependencies | Ruff `PL` rules cover a part of it |
| bandit | `.bandit`, entry in dependencies | Ruff `S` rules |

A second type checker (Pyright, basedpyright) is not a conflict. See the
policy rule: mypy stays the gate.

### 9. Wire the gates into CI

The steps are in [ci-steps.yml.template](assets/ci-steps.yml.template).

- If the project already has a CI workflow, propose adding the three steps
  and ask the user before changing the workflow. Do NOT duplicate steps that
  already run the same command.
- If the project has no CI, tell the user the commands and that the gates
  currently run only in hooks. Do NOT invent a workflow file.

### 10. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/python-lint-check.sh ruff-check`
2. `./scripts/python-lint-check.sh ruff-format-check`
3. `./scripts/python-lint-check.sh mypy-check`

If there are findings:

- Formatting: tell the user to run `ruff format` and review the diff.
- Lint: tell the user that `ruff check --fix` applies the safe fixes; list
  the rest. `ERA001`, `F841`, and `T20` are marked unfixable on purpose.
- Types: list them. Do NOT add `# type: ignore` comments, and do NOT add
  `ignore_missing_imports` or `ignore_errors` to get the gate green.

## Important Notes

- Keep hooks and CI check-only. Do NOT add `ruff check --fix` or `ruff format`
  without `--check` to hooks or CI.
- Rule selection and type-checking options have one home, `pyproject.toml`.
  Do NOT pass `--select`, `--ignore`, `--strict`, or paths in hook or CI
  commands.
- mypy MUST run in the environment that holds the project's dependencies. Do
  NOT use the `pre-commit/mirrors-mypy` hook: it runs mypy in an isolated
  environment with `--ignore-missing-imports`, so every third-party type
  becomes `Any` and the hook passes without checking those uses.
- Do NOT set `ignore_missing_imports = true` at the top level of
  `[tool.mypy]`. Handle one dependency at a time, as described in
  [configuration.md](references/configuration.md).
- Do NOT add `# noqa` without a rule code or `# type: ignore` without an
  error code. Ruff's `PGH` rules and mypy's `ignore-without-code` reject both.
- A new Ruff release adds and changes rules. Raise `required-version` and the
  locked Ruff version together, in their own change, and fix the new findings
  there.
- The gates cover the files that the configuration selects: for Ruff, the
  Python files that are not excluded; for mypy, the `files` list. Report
  Python code outside both to the user instead of assuming it is covered.
- Passing these gates means the code is formatted, has no finding of the
  selected rules, and type-checks under the given options. It says nothing
  about runtime behavior, and `Any` that enters through an explicit
  annotation or an accepted override is not checked.

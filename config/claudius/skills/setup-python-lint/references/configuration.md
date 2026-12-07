# Configuration: Ruff and mypy settings

Part of `/setup-python-lint`. The template is
[pyproject.ruff.toml.template](../assets/pyproject.ruff.toml.template). The
Existing Configuration Policy in the skill's `instructions.md` applies to
every change described here.

## Ruff

### Version and target

- `required-version = "==<version>"` is an exact pin. Ruff exits with status 2
  when another version runs, in `ruff check` and `ruff format` alike. The
  locked development dependency and this key must name the same version.
- There is no `target-version` when `[project]` has `requires-python`: Ruff
  takes the lowest supported version from it. Set `target-version` only for a
  project without `requires-python`.
- There is no `line-length` and no `[tool.ruff.format]` table. The formatter
  runs with its defaults (line length 88). Keep existing format settings of a
  project that has them; do NOT add new ones.
- `preview` stays off. Preview rules change between releases.

### Rule selection

The template selects rule groups by name instead of `ALL`. With `ALL`, every
Ruff upgrade enables new groups without a decision, and groups that
contradict each other have to be ignored one by one.

| Group | What it enforces |
| --- | --- |
| `B` | no mutable default arguments, and other likely bugs |
| `C4` | comprehensions instead of `list(map(...))` and similar |
| `SIM`, `RET`, `PIE` | simpler conditions and returns, no needless code |
| `FBT` | no boolean positional arguments |
| `PTH` | `pathlib.Path` instead of `os.path` |
| `ANN` | annotations on every function, in tests too |
| `TC`, `TID` | typing-only imports in `TYPE_CHECKING` blocks; absolute imports only |
| `C90`, `PL` | complexity at most 10; at most 5 arguments, 3 returns, 8 branches, 30 statements per function |
| `S` | security checks (the bandit rules) |
| `T20`, `ERA`, `FIX` | no `print`, no commented-out code, no `FIXME`/`XXX`/`HACK` markers |
| `PGH` | no `# noqa` or `# type: ignore` without a code |

Ignored on purpose:

- `COM812`: the formatter owns trailing commas, and Ruff prints a warning when
  the rule is active next to it. The gate fails on Ruff warnings.
- `TD003`, `FIX002`: a `TODO` is allowed and needs no issue link. The other
  `TD` rules still check its format.

`unfixable` lists `ERA001`, `F841`, and `T20`. It has no effect on the gates,
which never fix. It keeps a developer's `ruff check --fix` from deleting
commented-out code, unused variables, and `print` calls without a look.

### Tests

`tests/**/*.py` is exempt from `S101` (assert), `INP001` (no `__init__.py`),
`ARG`, `FBT`, `PLR2004`, and `SLF001`. Tests are not exempt from `ANN`: mypy
checks them in strict mode as well, so they need annotations anyway. If the
tests live elsewhere, change the glob; do NOT widen the list.

### `from __future__ import annotations`

`required-imports` makes Ruff require this import in every module
(rule `I002`). Annotations are then not evaluated at import time, which is
what allows the `TC` rules to move typing-only imports into `TYPE_CHECKING`
blocks.

Frameworks that read annotations at run time (Pydantic models, FastAPI
handlers, and similar) need those imports at run time. For such a project,
list the base classes and decorators in `[tool.ruff.lint.flake8-type-checking]`
under `runtime-evaluated-base-classes` and `runtime-evaluated-decorators`. Ask
the user which ones apply; do NOT drop the `TC` group instead.

Framework-specific settings are not in the template. A FastAPI project, for
example, adds its dependency markers to `extend-immutable-calls` under
`[tool.ruff.lint.flake8-bugbear]`.

## mypy

### What `strict` covers and what the template adds

`strict = true` enables the flag group that `mypy --help` lists under
`--strict` (untyped definitions and calls, `Any` generics, unused ignores,
implicit re-exports, and so on). The template adds what that group leaves
out:

| Setting | Effect |
| --- | --- |
| `warn_unreachable` | reports statements and operands that can never run |
| `warn_unused_configs` | reports an override section that matches no module |
| `disallow_any_unimported` | reports a signature whose type became `Any` because an import was not followed |
| `enable_error_code` | `ignore-without-code`, `possibly-undefined`, `redundant-expr`, `truthy-bool`, `exhaustive-match`, `unused-awaitable`, `deprecated` |

Do NOT repeat flags that `strict` already sets.

### Targets

`files` lists the directories mypy checks; the gate passes no path. Python
files outside the list (scripts, tools, a second package) are not checked.
Add their directories, or tell the user that they are not covered.

`python_version` is the lowest Python version the project supports. mypy does
not read `requires-python`, and without the key it assumes the version of the
interpreter it runs on.

### Dependencies without type information

mypy fails on an import it cannot resolve (`import-not-found`) and on an
installed package that ships no types (`import-untyped`). That is the wanted
behavior. Resolve each such dependency, in this order:

1. Add the stub package as a development dependency (for example
   `types-PyYAML`). mypy names it in the error message.
2. If there is none, add a per-module override, with the user's agreement:

   ```toml
   [[tool.mypy.overrides]]
   module = ["somelib.*"]
   ignore_missing_imports = true
   ```

   Everything imported from that module is then `Any`.
   `disallow_any_unimported` still reports signatures that use such a type.

Do NOT set `ignore_missing_imports = true` at the top level, and do NOT use a
wildcard module pattern that covers more than one dependency.

### Messages that the gate turns into failures

mypy exits 0 in two cases where part of `[tool.mypy]` was not applied. The
script fails on both:

- `Unrecognized option: ...`: a misspelled or removed key, which mypy skips.
- `unused section(s): ...`: an override whose module pattern matches nothing,
  for example `tests.*` when the test directory is not a package.

## Replacing mirror hooks

Earlier versions of this setup used `astral-sh/ruff-pre-commit` (hook ids
`ruff`, `ruff-format`) and a local `mypy` hook in `.pre-commit-config.yaml`.
Some repositories use `pre-commit/mirrors-mypy`. Present this plan and ask
before applying it:

1. Replace those hooks with the three local hooks `ruff-check`,
   `ruff-format-check`, and `mypy-check` from the template.
2. Remove the `rev:` pin of the mirror. The Ruff version is pinned by the
   lock file and `required-version`.

Tell the user what changes in behavior:

- Hooks check the whole project on every run, not only the staged files.
- A mirror runs its own copy of the tool in an isolated environment.
  `mirrors-mypy` also passes `--ignore-missing-imports`, so it accepted code
  that the new gate rejects.
- Settings that the earlier template wrote and the current one does not:
  `line-length = 100`, the `[tool.ruff.format]` table, `src`,
  `known-first-party`, `suppress-none-returning`, the FastAPI
  `extend-immutable-calls` list, the `F401` exemption for `__init__.py`, the
  `ANN` and `T20` exemptions for tests, and the mypy override for `tests.*`.
  Keep them in a project that has them unless the user wants the current
  defaults; removing `line-length` reformats the code base.

## Linter and Formatter Configuration Policy - Python

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-python-lint` skill; this file states what is required and why.

### Required Gates

Every gate is check-only. The formatter and the auto-fixer (`ruff format`,
`ruff check --fix`) are run by the developer, never by a hook or a CI job.

| Gate | Command | Required |
| --- | --- | --- |
| Lint (Ruff) | `./scripts/python-lint-check.sh ruff-check`, which runs `ruff check --no-fix` | always |
| Formatting (Ruff) | `./scripts/python-lint-check.sh ruff-format-check`, which runs `ruff format --check` | always |
| Types (mypy) | `./scripts/python-lint-check.sh mypy-check`, which runs `mypy` | always |

The script comes from `/setup-python-lint`. It runs each tool in the project's environment
and fails in the cases where the tool exits 0 without applying the configuration; see
"Fail-Closed Behavior".

### Do NOT Use (Replaced by Ruff)

- black, autopep8 (formatting): `ruff format`
- isort (import sorting): Ruff `I` rules
- flake8, pyflakes, pycodestyle (linting): Ruff `F`, `E`, `W` rules
- bandit (security linting): Ruff `S` rules
- pylint: Ruff `PL` rules cover a part of it; do not run both as gates

### Environment and Pinning

- Ruff and mypy are development dependencies of the project and are locked with it. Detect
  the project's package manager; do not impose one.

  | Project has | Gate runs each tool as | Lock file check |
  | --- | --- | --- |
  | `uv.lock` | `uv run --locked --quiet -- <tool>` | `--locked` fails when `uv.lock` does not match `pyproject.toml` |
  | `poetry.lock` | `poetry run <tool>` | `poetry check --lock` |
  | neither | `<tool>` from the activated environment | none |

- **mypy MUST run in the environment that holds the project's dependencies.** It resolves
  third-party imports through the interpreter it runs on. A mypy from another environment
  (a global install, a standalone Nix package, an isolated hook environment) does not see
  the dependencies.
- **Do NOT use the `pre-commit/mirrors-mypy` hook.** It runs mypy in an isolated
  environment and passes `--ignore-missing-imports`, so every third-party type becomes `Any`
  and the hook passes without checking those uses.
- **Pin Ruff exactly** with `required-version = "==<version>"`. Each Ruff release adds and
  changes rules. With the pin, a different version fails instead of reporting a different
  set of findings. Raise the pin and the locked version together, as their own change.
- Do NOT pin Ruff a second time through `astral-sh/ruff-pre-commit`. Its `rev` is a
  separate version that can disagree with the lock file.

### Configuration

All configuration lives in `pyproject.toml`. Hook and CI commands carry no rule selection,
no strictness flags, and no paths.

```toml
[tool.ruff]
required-version = "==0.17.6" # the locked version
force-exclude = true
# No target-version: Ruff reads `requires-python` from [project].

[tool.ruff.lint]
select = [
  "F", "E", "W", "I", "N", "UP", "YTT", "ANN", "ASYNC", "S", "BLE", "FBT", "B", "A", "COM",
  "C4", "DTZ", "T10", "EM", "EXE", "ISC", "ICN", "LOG", "G", "INP", "PIE", "T20", "PYI",
  "PT", "Q", "RSE", "RET", "SLF", "SLOT", "SIM", "TID", "TC", "INT", "ARG", "PTH", "TD",
  "FIX", "ERA", "PD", "PGH", "PL", "TRY", "FLY", "PERF", "FURB", "RUF", "C90",
]
ignore = [
  "COM812", # the formatter owns trailing commas
  "TD003",  # TODO without an issue link
  "FIX002", # TODO marker
]
unfixable = ["ERA001", "F841", "T20"]

[tool.ruff.lint.mccabe]
max-complexity = 10

[tool.ruff.lint.pylint]
max-args = 5
max-returns = 3
max-branches = 8
max-statements = 30
max-bool-expr = 3

[tool.ruff.lint.flake8-tidy-imports]
ban-relative-imports = "all"

[tool.ruff.lint.flake8-type-checking]
strict = true

[tool.ruff.lint.isort]
required-imports = ["from __future__ import annotations"]
combine-as-imports = true

[tool.ruff.lint.per-file-ignores]
"tests/**/*.py" = ["S101", "INP001", "ARG", "FBT", "PLR2004", "SLF001"]

[tool.mypy]
python_version = "3.12" # the lowest supported version
files = ["src", "tests"]
strict = true
warn_unreachable = true
warn_unused_configs = true
disallow_any_unimported = true
enable_error_code = [
  "deprecated",
  "exhaustive-match",
  "ignore-without-code",
  "possibly-undefined",
  "redundant-expr",
  "truthy-bool",
  "unused-awaitable",
]
```

Rules for the Ruff part:

- **Rule options live under `[tool.ruff.lint]`.** The same keys directly under
  `[tool.ruff]` are deprecated, and Ruff prints a warning for them.
- **Groups are selected by name, not with `ALL`.** With `ALL`, an upgrade enables new groups
  without a decision, and rules that contradict each other must be ignored one by one.
- **No removed or renamed codes.** Ruff rejects removed rules such as `ANN101` and
  `ANN102`. The flake8-type-checking group is `TC`; `TCH` is its former name.
- **`preview` stays off.** Preview rules change between releases.
- **The formatter runs with its defaults.** No `line-length` and no `[tool.ruff.format]`
  table, unless the project already has a documented reason for one.
- **The Python version has one source.** Ruff reads `requires-python` from `[project]`. Set
  `target-version` only when the project has no `requires-python`.
- **Tests keep their annotations.** The test exemptions cover what tests need (`assert`,
  fixtures as arguments, literal values); `ANN` stays on because mypy checks tests in strict
  mode as well.
- **`from __future__ import annotations` is required in every module**, so that the `TC`
  rules can move typing-only imports into `TYPE_CHECKING` blocks. A project whose framework
  reads annotations at run time (Pydantic, FastAPI) lists those base classes and decorators
  under `runtime-evaluated-base-classes` and `runtime-evaluated-decorators` in
  `[tool.ruff.lint.flake8-type-checking]`.
- Suppress one finding with `# noqa: <code>` and a reason. A `# noqa` without a code is a
  finding itself (`PGH004`). Relax a rule for a set of files in `per-file-ignores`; do not
  remove a group from `select` to get the gate green.

Rules for the mypy part:

- **`strict = true` is not everything.** `warn_unreachable`, `warn_unused_configs`,
  `disallow_any_unimported`, and the listed error codes are not part of `strict`. Do not
  repeat flags that `strict` already sets.
- **`files` is what gets checked.** The gate runs `mypy` without arguments. Python code in a
  directory that is not listed is not type-checked.
- **Never set `ignore_missing_imports = true` at the top level.** mypy fails on an import it
  cannot resolve and on an installed package without type information; that failure is the
  gate working. For a dependency without types, add its stub package (`types-...`). Only
  when none exists, add an override for that one module:

  ```toml
  [[tool.mypy.overrides]]
  module = ["somelib.*"]
  ignore_missing_imports = true
  ```

- Suppress one finding with `# type: ignore[<code>]` and a reason. An ignore without a code
  is a finding (`ignore-without-code`), and one that is no longer needed is a finding too
  (`warn_unused_ignores`, part of `strict`).
- **mypy is the type gate.** Pyright or basedpyright may serve as the language server in an
  editor, and a project may run one of them in addition. Neither replaces the mypy gate, and
  a type checker that runs only in the editor is not a gate.

### Fail-Closed Behavior

The three tools exit 0 in cases where the configured check did not happen. The gate script
turns each of them into a failure:

| Case | Tool behavior | Gate |
| --- | --- | --- |
| The configuration excludes every Python file | Ruff checks `pyproject.toml` alone and exits 0 | fails: `ruff check --show-files` lists no Python file |
| Ruff drops or reinterprets a setting (incompatible rules, deprecated keys, a rule that conflicts with the formatter) | Ruff prints `warning:` and exits 0 | fails on any `warning:` line |
| `[tool.mypy]` has a misspelled or removed key | mypy prints `Unrecognized option` and exits 0 | fails |
| A mypy override matches no module | mypy prints `unused section(s)` and exits 0 | fails |
| The lock file is outdated | `uv run --locked` fails; `poetry run` does not notice | fails; for Poetry through `poetry check --lock` |
| A tool is missing from the environment | n/a | fails |

Cases the tools already handle: Ruff exits 2 on an unknown or removed rule code, an unknown
key, or a version that does not match `required-version`; mypy exits 2 when `files` is
missing or names a path that does not exist. Both tools take configuration changes into
account in their caches, so a cached run does not hide findings of a newly enabled rule or
option.

### Package Structure Requirements

- Use the `src/` layout for packages
- Include a `py.typed` marker in typed packages
- Give every package an `__init__.py`; the `INP` rules report implicit namespace packages
- Keep tests in `tests/`, separate from the source

### CI/CD Integration

Run the three gates as plain `run:` steps in a job that has the project's Python and
package manager. If a workflow uses an action to install Python or the package manager, pin
the action to a full commit SHA.

```yaml
- name: Ruff lint
  run: ./scripts/python-lint-check.sh ruff-check

- name: Ruff format check
  run: ./scripts/python-lint-check.sh ruff-format-check

- name: mypy
  run: ./scripts/python-lint-check.sh mypy-check
```

Locally the same three gates run as commit hooks with the ids `ruff-check`,
`ruff-format-check`, and `mypy-check`.

### Editor Integration

**VSCode** (Ruff extension):
```json
{
  "[python]": {
    "editor.formatOnSave": true,
    "editor.defaultFormatter": "charliermarsh.ruff",
    "editor.codeActionsOnSave": {
      "source.fixAll": "explicit",
      "source.organizeImports": "explicit"
    }
  }
}
```

**Neovim**:
- Use Ruff's built-in language server (`ruff server`) through nvim-lspconfig
- Format on save with `ruff format`

Format-on-save and fix-on-save in the editor are the developer running the formatter; hooks
and CI only check.

### Functional Programming Approaches

Python has **moderate functional support**. Apply these patterns where appropriate:

1. **Immutable Data Patterns**:
   ```python
   from dataclasses import dataclass, replace
   from typing import NamedTuple

   # Good: Immutable data structures
   @dataclass(frozen=True)
   class User:
       name: str
       age: int

   # Good: Create new instances instead of mutation
   user = User("Alice", 30)
   updated_user = replace(user, age=31)

   # Good: Named tuple for immutable records
   class Point(NamedTuple):
       x: float
       y: float

   # Avoid: Mutable instance state
   class BadUser:
       def __init__(self, name: str) -> None:
           self.name = name  # Mutable
   ```

2. **Pure Functions and Comprehensions**:
   ```python
   # Good: List comprehensions (functional style)
   squared = [x**2 for x in numbers if x > 0]

   # Good: Generator expressions for lazy evaluation
   sum_of_squares = sum(x**2 for x in numbers if x > 0)

   # Good: Pure function with type hints
   def calculate_total(items: list[float]) -> float:
       """Return the sum without side effects."""
       return sum(items)

   # Avoid: Side effects in functions
   total = 0
   def bad_calculate(items: list[float]) -> None:
       global total  # Side effect
       for item in items:
           total += item
   ```

3. **Higher-Order Functions**:
   ```python
   from collections.abc import Callable
   from functools import partial, reduce
   from operator import add, mul

   # Good: Comprehensions instead of map/filter with a lambda (C417)
   doubled = [x * 2 for x in numbers]
   evens = [x for x in numbers if x % 2 == 0]
   product = reduce(mul, numbers, 1)

   # Good: Partial application
   add_five = partial(add, 5)
   result = add_five(10)  # Returns 15

   # Good: Functions returning functions
   def multiplier(factor: float) -> Callable[[float], float]:
       return lambda x: x * factor
   ```

4. **Functional Utilities**:
   ```python
   from functools import cache
   from itertools import chain, groupby

   # Good: Lazy evaluation with itertools
   chained = chain.from_iterable(nested_lists)
   grouped = groupby(sorted_data, key=lambda x: x.category)

   # Good: Memoization for pure functions
   @cache
   def fibonacci(n: int) -> int:
       if n < 2:
           return n
       return fibonacci(n - 1) + fibonacci(n - 2)
   ```

5. **Type-Safe Optional Values**:
   ```python
   # Good: Explicit optional handling
   def find_user(user_id: int) -> User | None:
       """Return None if the user is not found."""
       return users.get(user_id)

   # Good: Result type pattern
   @dataclass(frozen=True)
   class Ok[T]:
       value: T

   @dataclass(frozen=True)
   class Err[E]:
       error: E

   type Result[T, E] = Ok[T] | Err[E]
   ```

6. **Avoid Mutation**:
   ```python
   # Good: Create new collections
   original = [1, 2, 3]
   extended = [*original, 4]  # New list

   # Good: Dictionary merging
   base = {"a": 1, "b": 2}
   updated = base | {"c": 3}  # New dict

   # Avoid: In-place mutations
   original.append(4)  # Mutates original
   base["c"] = 3  # Mutates base
   ```

7. **Ruff Rules for Functional Style**:
   - The baseline already reports the common cases: `B006` (mutable default arguments),
     `C4` (comprehensions), `SIM` and `RET` (simpler conditions and returns), `FBT`
     (boolean positional arguments), and `PTH` (`pathlib` instead of `os.path`).
   - The complexity limits (`C90`, `PL`) keep functions small enough to compose.

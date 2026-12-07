# Choosing the templater

Part of `/setup-sql-lint`. SQLFluff renders each file with a templater before
it parses the result. The `templater` argument selects it. The default of this
skill is `raw`; SQLFluff's own default is `jinja`.

| Templater | Use when | What to know |
| --- | --- | --- |
| `raw` | the files are plain SQL | Jinja syntax in a file is a parse error, so a templated file cannot pass unnoticed |
| `jinja` | the files use Jinja, without a dbt project behind the gate | see "Jinja" below |
| `placeholder` | the files use bind parameters that the dialect does not parse, such as `%(name)s` | needs `param_style` (for example `pyformat` or `colon`) or `param_regex` in `[sqlfluff:templater:placeholder]`; without one SQLFluff stops with an error |
| `dbt` | the project is a dbt project and the gate may compile it | see "dbt" below; not available from `pkgs.sqlfluff` |

Do NOT choose `jinja` or `dbt` for a project whose files are plain SQL. A
templater that accepts more also hides more.

## Jinja

- An undefined variable is a templating error (`TMP`) and fails the gate.
  Define the variables the files need under
  `[sqlfluff:templater:jinja:context]` in `.sqlfluff`. Ask the user for the
  values; do NOT invent them.
- dbt functions such as `ref()` are accepted without a dbt project, because
  `apply_dbt_builtins` is on by default. `{{ ref("orders") }}` renders to
  `orders`, so the gate checks layout, not whether the referenced model
  exists.
- Do NOT set `ignore = templating`. SQLFluff then replaces each undefined
  variable with its own name and reports nothing. The check script overrides
  `ignore` from configuration files for this reason.
- SQLFluff renders several variants of a file to reach the branches of
  `{% if %}` blocks, at most `render_variant_limit` of them (default 5).

## dbt

The dbt templater compiles each model with dbt itself. It is a separate
package, `sqlfluff-templater-dbt`, and it needs the dbt adapter of the
project's warehouse.

- Install `sqlfluff`, `sqlfluff-templater-dbt`, and the adapter into the
  project's virtual environment at exact versions. The SQLFluff from a Nix dev
  shell does not contain the templater; with `templater = dbt` it stops with
  an error.
- Configure `[sqlfluff:templater:dbt]` with `project_dir`, `profiles_dir`,
  `profile`, and `target`.
- Models that query the database at compile time make the gate need a
  database connection. Point it at a test database, not at production.
- `dbt_skip_compilation_error` is on by default: a model that fails to compile
  is skipped. Whether the check script reports such a model as not linted has
  not been tried; do NOT tell the user that it does. Propose setting the
  option to `False` and ask.
- Every `.sql` file under the dbt project directory must belong to the
  project. Add `target/`, `dbt_packages/`, and `macros/` to `.sqlfluffignore`,
  and any SQL that is not a model.
- It is slower than the other templaters; tell the user before adding the
  hook.

Sources: the SQLFluff documentation pages "dbt templater" and "Jinja
templater" under <https://docs.sqlfluff.com/en/stable/configuration/templating/>.

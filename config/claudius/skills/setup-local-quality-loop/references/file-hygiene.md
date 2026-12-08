# `file-hygiene` component

Add repository-wide file checks to the project's `flake.nix`: whitespace,
line endings, large files, file modes, data formats, Markdown, and spelling.

Component `file-hygiene` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`, with the `mkHook` helper. If
  not, tell the user to run `/setup-local-quality-loop components=git-hooks`
  first.

## Steps

### 1. Decide the large-file limit

`check-added-large-files` runs with `--enforce-all`, so it checks every
tracked file in CI and not only the files a commit adds. Git LFS files are
exempt.

Use 500 KB, the default of the hook, unless the user names another limit.
List the tracked files above the limit before adding the hook:

```shell
git ls-files -z | xargs -0 du -k 2>/dev/null | awk '$1 > 500'
```

For each one, ask the user whether to add an `excludes` pattern (lock files
and generated files are the usual cases) or to raise the limit. Do not pick
a limit that silently exempts everything.

### 2. Add the hooks

Add the hooks from
[hooks.nix.template](../assets/file-hygiene/hooks.nix.template) to the
`hooks = { ... }` block of `git-hooks.lib.${system}.run`. Replace
`__MAX_KB__` with the limit from Step 1. Skip a hook that already exists; if
its definition differs, report the difference and ask.

| Hook | Checks |
|---|---|
| `editorconfig-checker` | Files follow `.editorconfig` |
| `final-newline-check` | All tracked non-empty text files end with a newline |
| `trailing-whitespace-check` | Tracked text files have no trailing whitespace |
| `mixed-line-endings` | No file mixes LF and CRLF |
| `check-added-large-files` | No tracked file exceeds the limit |
| `check-case-conflicts` | No two paths differ only by case |
| `check-executables-have-shebangs` | Executable text files start with a shebang |
| `check-shebang-scripts-are-executable` | Files with a shebang are executable |
| `check-symlinks` | No symlink is broken |
| `forbid-new-submodules` | No git submodule is added |
| `check-merge-conflicts` | No conflict marker is left |
| `check-json`, `check-toml`, `check-yaml` | The files parse |
| `markdownlint` | Markdown style |
| `typos` | Spelling |

### 3. Make sure `.editorconfig` exists

`editorconfig-checker` passes without checking anything when the repository
has no `.editorconfig`. If the file is missing, create it from
[editorconfig.template](../assets/file-hygiene/editorconfig.template). The
template sets only the charset, LF line endings, the final newline, and
trailing whitespace; it sets no indentation, so it does not reject existing
code. If the file exists, leave it.

### 4. Check the tool configuration files

The hooks read the project configuration by themselves. Do NOT create these
files; defaults are used when missing. Report which ones exist:

- markdownlint: `.markdownlint.jsonc`, `.markdownlint.json`,
  `.markdownlint.yaml`, or `.markdownlint.yml` in the repository root.
- typos: `.typos.toml`, `typos.toml`, or `_typos.toml`. The hook passes
  `--force-exclude`, so `extend-exclude` entries also apply to the files that
  the hook names.

Files generated later from the templates of other skills are written to pass
the default rules. When one fails them, report it as a defect of that
template with the hook output; do not create a configuration file or disable
a rule to make it pass unless the user asks for that.

One known exception: the assurance and governance records keep each table
row on one line, because their checkers read one row per line, and filled
rows exceed 80 columns. They also hold complete tool output in code blocks,
which is pasted as it is. This covers the records of
`/setup-assurance-governance` (assumptions, effect boundaries,
specification examples, the invariant register), which are the first to
fail, and the claims, decisions, trials, and release bindings of the other
assurance skills. When a project uses those records, propose a
`.markdownlint.*` file with only `MD013: { tables: false, code_blocks: false }`
and ask the user; never disable MD013 entirely. Prose and fields still wrap
at 80 columns; a field whose value is one long word, such as a digest, passes
without wrapping.

The `markdownlint` hook runs `markdownlint-cli`, which does not read
`.markdownlint-cli2.*` files. If the project has only such a file, stop and
ask: either move the rules into a `.markdownlint.*` file, or replace the
hook with a custom `markdownlint` hook that runs `markdownlint-cli2` from
`pkgs.markdownlint-cli2`. Do not leave the hook running with defaults while
the project believes its configuration applies.

## Important Notes

- Do NOT remove or change other hooks.
- Keep file hygiene hooks check-only. Do NOT enable mutating hooks such as
  `end-of-file-fixer` or `trim-trailing-whitespace` unless the user
  explicitly accepts auto-fix behavior.
- Keep `mixed-line-endings` configured with `--fix=no`. Its default rewrites
  files.
- `check-vcs-permalinks` is not part of the set: it flags every link to a
  branch in documentation and produces mostly noise. If the project already
  enables it, leave it.
- `check-yaml` rejects templated YAML such as Helm charts. Add `excludes`
  for those paths instead of disabling the hook.
- The two custom hooks scan the files that `git ls-files` lists and fail
  outside a git work tree instead of passing on an empty list.

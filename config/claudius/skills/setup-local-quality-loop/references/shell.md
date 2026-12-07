# `shell` component

Add `shellcheck` and a check-only `shfmt` hook to the project's `flake.nix`.

Component `shell` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`. If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.

## Steps

### 1. Add the hooks

Add the hooks from [hooks.nix.template](../assets/shell/hooks.nix.template)
to the `hooks = { ... }` block of `git-hooks.lib.${system}.run`. Skip a hook
that already exists; if its definition differs, report the difference and ask.

| Hook | Command | Files |
|---|---|---|
| `shellcheck` | `shellcheck` | every file pre-commit identifies as shell, by extension or shebang |
| `shfmt` | `shfmt -d -i 2` | the same files |

### 2. Keep `shfmt` check-only

The `shfmt` hook built into git-hooks.nix runs `shfmt -w -l`, which rewrites
files. The template replaces its `entry` with `shfmt -d`, which prints a diff
and exits non-zero. Never put `-w` into a hook or a CI step. The developer
formats with `shfmt -w -i 2 <files>`.

If the project already enables `shfmt` with a writing entry, report it and
ask before replacing the entry.

### 3. Settle the indentation

The canonical style is two spaces: `-i 2`. The hook entry is the only place
that defines it, because `shfmt` ignores EditorConfig files as soon as a
formatting flag is on the command line.

If the existing scripts use another width, ask the user whether to reformat
them or to change the number in the entry. Do not add further style flags
unless the user asks. If the project has an `.editorconfig`, keep its
`[*.sh]` indentation equal to the entry so that editors and
`editorconfig-checker` agree with the hook.

### 4. Check `.shellcheckrc`

`shellcheck` runs with its defaults: every default check at every severity.
The optional checks stay off.

Do NOT create a `.shellcheckrc`. If one exists, leave it and list its
`disable=` lines in the summary, because each one weakens the gate.

## Important Notes

- Do NOT remove or change other hooks.
- A script without a `.sh` extension and without a shebang is not checked.
  Report such files when you find them.

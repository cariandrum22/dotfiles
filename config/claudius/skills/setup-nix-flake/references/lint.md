# `lint` component

Add check-only Nix lint hooks and the `nix fmt` formatter output to the
project's `flake.nix`.

Component `lint` of `/setup-nix-flake`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

The policy behind these hooks is the Nix linter policy rule
(`linter-policy-nix.md`).

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`. If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.

## Steps

### 1. Add the hooks

Add the hooks from [hooks.nix.template](../assets/lint/hooks.nix.template) to
the `hooks = { ... }` block of `git-hooks.lib.${system}.run`. Skip a hook
that already exists; if its definition differs, report the difference and ask.

| Hook | Command | Fails when |
|---|---|---|
| `nixfmt` | `nixfmt --check <files>` | a `.nix` file is not formatted |
| `statix` | `statix check` | a lint of the default set matches |
| `deadnix` | `deadnix --fail <files>` | a binding, lambda argument, or pattern name is unused |

Details that matter:

- `nixfmt` is the RFC 166 formatter. In current nixpkgs the attribute is
  `pkgs.nixfmt`; `nixfmt-rfc-style` is a deprecated alias of it and
  `nixfmt-classic` is gone.
- The `nixfmt` hook of git-hooks.nix runs without `--check` and rewrites
  files. The template adds `--check`. Do not remove it.
- `deadnix` runs with its defaults, which report everything. The settings
  `noLambdaArg`, `noLambdaPatternNames`, and `noUnderscore` each switch a
  check off. If the project sets one, report it as a relaxation and ask
  before changing it.
- `statix` reads `statix.toml` from the repository root when it exists. Do
  not create one.

### 2. Add the `formatter` output

Add the output from
[formatter.nix.template](../assets/lint/formatter.nix.template) to the
per-system outputs, next to `devShells`. Skip it if a `formatter` output
already exists.

`nix fmt` is how the developer formats. The hook and CI never do. The wrapper
formats the git-tracked `.nix` files under the given paths, or all of them
without arguments, and never passes a directory to `nixfmt`, which
deprecates directory arguments.

### 3. Verify

Run the three hooks:

```shell
nix develop -c pre-commit run nixfmt --all-files
nix develop -c pre-commit run statix --all-files
nix develop -c pre-commit run deadnix --all-files
```

Report findings in existing Nix files to the user; do not fix them unasked.
`deadnix` reports an unused `mkHook` or `mkHookWithStages` helper: remove
the unused helper as the `git-hooks` component describes. If the commands
cannot run, say that the hooks were not executed.

## Important Notes

- Do NOT remove or change other hooks.
- These hooks cover Nix files only. Shell, file hygiene, and secret hooks
  belong to `/setup-local-quality-loop`.

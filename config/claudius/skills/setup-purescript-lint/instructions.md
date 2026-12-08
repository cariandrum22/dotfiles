# Setup PureScript Lint

Add purs-tidy and a strict compile check for a PureScript project. PureScript
has no separate linter: the `purs` compiler warnings are the lint surface. This
skill standardizes on check-only formatting and a build step that treats
compiler warnings as errors.

**The argument `$ARGUMENTS` is optional** and may provide `build_tool=spago`
(a `spago.yaml` project), `build_tool=spago-legacy` (a `spago.dhall` project),
or `build_tool=auto` (default).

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

- The project must have Spago package metadata: `spago.yaml`, or `spago.dhall`
  with `packages.dhall`.
- `purs-tidy`, `purs`, and `spago` must be available. A `spago.dhall` project
  also needs `psa` (`purescript-psa`), because legacy Spago has no
  warnings-as-errors option of its own.
- For Nix Flake projects: ensure the dev shell exposes `purs-tidy`, `purs`,
  `spago`, and `psa` when it is needed.
- Pin every tool (see `linter-policy-purescript.md`): the Nix dev shell, or
  `devDependencies` with exact versions and a committed `package-lock.json`.
  Never a global or unpinned npm install.
- For non-Nix projects: tell the user to add the missing tools, for example
  `npm install --save-dev --save-exact purescript@<version> spago@<version>
  purs-tidy@<version>`, and to commit `package-lock.json`; CI runs `npm ci`.
  The scripts use the tool on `PATH`, else `node_modules/.bin`. The npm `spago`
  package is Spago 1.x, which reads `spago.yaml`. A `spago.dhall` project
  needs the legacy tool instead (`spago-legacy`) plus `purescript-psa`. Do NOT
  run installation commands automatically.
- For Nix projects: the nixpkgs `spago` attribute is the legacy 0.21 tool, not
  Spago 1.x. Check which one the dev shell provides before relying on
  `spago.yaml` behavior.

## Steps

### 1. Determine hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: follow Path A (Nix `git-hooks.nix`).
- If no: follow Path B (pre-commit local hooks).

Do NOT apply both paths.

---

### Path A: Nix git-hooks.nix

#### A-1. Add hooks to `flake.nix`

Add the hooks from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
hooks that already exist.

Hooks added:

- `purs-tidy-check` - runs the format check script
- `purescript-strict-check` - runs the strict build script

#### A-2. Ensure tooling is in the dev shell

Verify `purs-tidy`, `purs`, `spago`, and `psa` (for `spago.dhall` projects) are
available in the dev shell. Preserve existing package-management patterns if
the project already has one, such as an overlay or npm-managed binaries.

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hooks from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate hooks that already exist.

Hooks added:

- `purs-tidy-check` - runs the format check script
- `purescript-strict-check` - runs the strict build script

### 2. Create `scripts/purs-tidy-check.sh`

Create it from [purs-tidy-check.sh.template](assets/purs-tidy-check.sh.template)
and make it executable; if it exists, inspect it and ask before changing it.
`purs-tidy check '<glob>'` exits 0 when the glob matches nothing, so the
script lists tracked and untracked, non-ignored `*.purs` files with git
(skipping `.spago/` and `output/`), fails when there is none or `git` fails,
runs `purs-tidy check` on them, and fails unless it reports
`All files are formatted.`. It works for any layout, including multi-package
workspaces.

### 3. Create or update `.tidyrc.json`

If `.tidyrc.json` does not exist, create it from
[.tidyrc.json.template](assets/.tidyrc.json.template).

If the file already exists, preserve it. Report any keys that differ from the
template and ask the user before changing them. Do NOT replace a non-null
`operatorsFile`; the project relies on it to format its custom operators.

When `.tidyrc.json` is present, `purs-tidy` uses it in place of CLI formatting
options, so do NOT add formatting flags to the hook entries.

### 4. Create `scripts/purescript-strict-check.sh`

If `scripts/purescript-strict-check.sh` does not exist, create it from
[purescript-strict-check.sh.template](assets/purescript-strict-check.sh.template)
and make it executable.

If the script already exists, inspect it and ask the user before changing it.
Merge missing strict-check behavior without replacing project-specific build-tool
selection or flags unless approved.

The script:

- auto-detects `spago.yaml` (`spago`) or `spago.dhall` (`spago-legacy`) unless
  overridden with `PURESCRIPT_BUILD_TOOL`
- builds into a fresh temporary output directory and removes it on exit. The
  compiler reports warnings only for the modules it compiles in that run, so a
  strict build over a warm `output/` passes with the warnings still in the
  source
- for `spago.yaml`, runs `spago build --strict --pedantic-packages --output <dir>`
- for `spago.dhall`, requires `psa` and runs
  `spago build --purs-args "--strict --censor-lib --output <dir>"`; legacy Spago
  compiles through `psa` when it is on `PATH` and forwards `--purs-args` to it.
  It splits `--purs-args` on whitespace, so the script builds under `/tmp`
  when `TMPDIR` contains whitespace
- treats project warnings as errors at hook and CI time, and censors only
  warnings from dependencies

### 5. Inspect persistent warning policy

Inspect `spago.yaml` or `spago.dhall`.

For `spago.yaml`: if the file already sets `package.build.strict`,
`package.build.pedanticPackages`, or the matching `package.test` keys, preserve
them. If it does not, recommend persisting the policy so plain `spago build`
and `spago test` match the hook, and apply it only after the user approves the
change to this existing file:

```yaml
package:
  build:
    strict: true
    pedanticPackages: true
```

Propose `strict: true` and `pedanticPackages: true` under `package.test` as
well. `--strict` on the command line covers both `src` and `test`, but in
`spago.yaml` `package.build.strict` covers `src` only, so plain `spago test`
stays lenient without `package.test.strict`.

If the file already contains `censorProjectWarnings` or `censorTestWarnings`
entries, do NOT remove them silently. Report them and ask whether the user
wants to fix the code and drop the censor entries.

For `spago.dhall`: do NOT add a `build`, `strict`, or `censor_warnings` field.
Legacy Spago does not define them. Strictness for these projects lives in the
script. Inform the user that local `spago build` stays lenient unless they pass
the same `--purs-args`.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/purs-tidy-check.sh`
2. `./scripts/purescript-strict-check.sh`

If formatting fails, tell the user to run
`purs-tidy format-in-place 'src/**/*.purs' 'test/**/*.purs'` manually and review
the diff.

If the strict build fails, fix the code: add the missing type signatures, make
imports explicit, remove unused names and imports, and correct the dependency
list reported by the pedantic package check. Do NOT add censor codes or drop
`--strict` just to make the gate pass.

## Important Notes

- Do NOT use `purs-tidy format-in-place` inside hooks or CI.
- Do NOT cache or reuse `output/` for the strict build in CI, and do not
  change the script to build into the project's own `output/`. A cached module
  is not recompiled, so its warnings are never reported.
- `.tidyrc.json` sets `importSort` to `ide`, the only setting under which
  `purs-tidy check` enforces import order.
- The baseline censors no project warning codes. If the repository has a
  documented reason to censor a specific code, keep that exception narrow and
  explicit: `censorProjectWarnings` in `spago.yaml`, or
  `PURESCRIPT_STRICT_PSA_ARGS` with an added `--censor-codes=...` for
  `spago.dhall` projects. Never use `--censor-warnings` or `--censor-src`.
- If the project defines custom operators and `purs-tidy` misformats them, the
  user can generate an operators file with
  `spago sources | xargs purs-tidy generate-operators > .tidyoperators` and
  point `operatorsFile` at it. Ask before making that change.
- The strict build script is meant to expose warning debt. If a generated or
  vendored subtree is noisy, narrow the scope of the build rather than
  weakening the global warning policy.
- In a multi-package `spago.yaml` workspace, confirm with the user how
  `spago build --strict` should be scoped (for example per package with
  `-p <package>`), or rely on `strict: true` persisted in each package config.

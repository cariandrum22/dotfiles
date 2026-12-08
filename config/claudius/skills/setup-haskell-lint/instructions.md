# Setup Haskell Lint

Add three check-only gates to a Haskell project: an Ormolu formatting check,
HLint, and a strict build that turns GHC warnings into errors for every
component of the local packages. The warning set lives in the project file
(`cabal.project` or `stack.yaml`); the gate adds only `-Werror`. This
implements the Haskell linter policy rule (`linter-policy-haskell.md`).

**The argument `$ARGUMENTS` is optional** and may provide `build_tool=cabal`,
`build_tool=stack`, or `build_tool=auto` (default).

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

- The project must have Haskell package metadata: a `.cabal` file or
  `package.yaml`, with `cabal.project` or `stack.yaml` where one exists.
- `ormolu`, `hlint`, `git`, and the build tool (`cabal` or `stack`) with the
  project's GHC must be available where hooks and CI run.
- For Nix Flake projects: `git-hooks.nix` must be integrated in `flake.nix`,
  and `devShells.default.packages` must expose `ormolu`, `hlint`, GHC, and the
  build tool. If the hooks wiring is missing, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.
- For non-Nix projects: `pre-commit` must be installed, or the user handles
  hook integration manually.
- GHC, Ormolu, and HLint should be pinned (flake lock, `with-compiler` in
  `cabal.project`, or the Stack snapshot). A new GHC release adds warnings to
  `-Wall` and `-Wcompat`, and a new Ormolu release can change the style. If a
  tool is not pinned, report it; do NOT pin it without the user's decision.
- Do NOT run installation commands automatically. Tell the user what is
  missing.

## What it sets up

| File | Purpose |
| --- | --- |
| `cabal.project` or `stack.yaml` | the warning set for all local packages, the only place for it |
| `scripts/haskell-format-check.sh` | `ormolu --mode check` on every tracked Haskell source; fails when there is none |
| `scripts/haskell-strict-check.sh` | builds all local components, tests and benchmarks included, with `-Werror` and forced recompilation |
| `.hlint.yaml` | extra hint groups and two restricted functions |
| hooks | `ormolu-check`, `hlint-check`, `haskell-strict-check` |

## Steps

### 1. Determine the hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: use Path A (Nix `git-hooks.nix`).
- If no: use Path B (pre-commit local hooks).

Do NOT apply both paths.

### 2. Determine the build tool

Use `build_tool` from `$ARGUMENTS` when given. Otherwise: `stack.yaml` means
Stack, `cabal.project` or a `.cabal` file without `stack.yaml` means Cabal. If
both `stack.yaml` and `cabal.project` exist, ask the user which tool the gate
uses; the script then needs `HASKELL_BUILD_TOOL=cabal` or
`HASKELL_BUILD_TOOL=stack` in the hook and CI environment.

### 3. Put the warning set into the project file

The warning set has one home, and it is the project file, not the `.cabal`
file: a project-level setting reaches every component of every local package,
while a `common` stanza only reaches the components that import it.

- Cabal: add the `program-options` stanza from
  [cabal.project.template](assets/cabal.project.template) to `cabal.project`.
  If `cabal.project` does not exist, create it from the template; adjust
  `packages:` when the packages are not in the root directory.
- Stack: add the `ghc-options` entry from
  [stack-ghc-options.yaml.template](assets/stack-ghc-options.yaml.template) to
  `stack.yaml`.

Rules for this step:

- Use `program-options`, not `package *`, and `$locals`, not `$everything`.
  The wider forms apply the flags to dependencies as well, and the gate's
  `-Werror` then fails on warnings in code the project does not own.
- Do NOT put `-Werror` into the project file, the `.cabal` file, or
  `package.yaml`. Plain builds stay usable during work; only the gate adds it.
- If the project already sets warning flags (a `common` stanza, `ghc-options`
  in `package.yaml`, or project-level options), show the user the difference
  and ask before changing anything. Keep stricter existing flags. An existing
  `common` stanza may stay; the project-level set is still required.
- With Cabal, project-level flags come after the package's own flags on the
  GHC command line, so `-Wall` in `cabal.project` re-enables a warning that a
  `.cabal` file turned off with `-Wno-...`. Report such flags to the user;
  the build will now fail on them.
- Do NOT add `-Wno-...` flags to make the gate pass. Where one finding is
  accepted, use `{-# OPTIONS_GHC -Wno-<warning> #-}` in that module, with a
  comment that gives the reason, and ask the user for the reason.

### 4. Create the check scripts

Create both scripts from the templates and make them executable:

- `scripts/haskell-format-check.sh` from
  [haskell-format-check.sh.template](assets/haskell-format-check.sh.template)
- `scripts/haskell-strict-check.sh` from
  [haskell-strict-check.sh.template](assets/haskell-strict-check.sh.template)

If the script already exists, inspect it and ask the user before changing it.
Merge missing strict-check behavior (the separate build directory,
`-fforce-recomp`, the test and benchmark targets, the `-Wall` check) without
replacing project-specific build-tool selection or flags unless approved.

What the scripts do, and why:

- **Format check.** Ormolu takes files, not directories, and reads standard
  input when it gets no file. The script lists `*.hs`, `*.hs-boot`, and
  `*.hsig` files that git tracks or does not ignore, fails when the list is
  empty, and fails on a formatting difference (Ormolu exit status 100) and on
  any other Ormolu error, such as a file that does not parse.
- **Strict build.** GHC reports warnings only for the modules it compiles in
  the current run, and a change of warning flags does not make it recompile.
  A build directory filled by an ordinary build therefore lets
  `cabal build --ghc-options=-Werror` and `stack build --pedantic` exit 0
  with warnings in the source. The script builds into its own directory
  (`dist-newstyle/strict-check`, or `.stack-work-strict`) with
  `-Werror -fforce-recomp`, includes test suites and benchmarks, and fails
  when the project file does not name `-Wall` outside a comment (full-line or
  trailing).

### 5. Create or update `.hlint.yaml`

If `.hlint.yaml` does not exist, create it from
[.hlint.yaml.template](assets/.hlint.yaml.template).

If the file already exists, preserve the current project-specific hints and
propose only what is missing: the groups `future`, `generalise`, and
`generalise-for-conciseness`, and the restricted functions `unsafePerformIO`
and `unsafeCoerce`. Do NOT overwrite existing ignores or project-specific
restrictions.

HLint accepts an unknown group name without a message and enables nothing for
it. Check group names against `hlint --default` or the HLint data file
instead of guessing.

### 6. Add the hooks

- Path A: add the hooks from [hooks.nix.template](assets/hooks.nix.template)
  to the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`.
- Path B: add the hooks from
  [pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to
  the `repos` list of `.pre-commit-config.yaml`. Create the file if it does
  not exist.

Do NOT duplicate hooks that already exist.

| Hook id | Command |
| --- | --- |
| `ormolu-check` | `./scripts/haskell-format-check.sh` |
| `hlint-check` | `hlint .` |
| `haskell-strict-check` | `./scripts/haskell-strict-check.sh` |

If the strict build takes too long for a commit hook, ask the user whether to
move `haskell-strict-check` to the `pre-push` stage. Do NOT drop it from CI.

### 7. Ignore the gate's build directory

- Cabal: `dist-newstyle/` is normally ignored already; check that it is.
- Stack: propose adding `.stack-work-strict/` to `.gitignore`.

### 8. Wire the gates into CI

The steps are in [ci-steps.yml.template](assets/ci-steps.yml.template).

- If the project already has a CI workflow, propose adding the three steps
  and ask the user before changing the workflow. Do NOT duplicate steps that
  already run the same command. The job must provide the same GHC, Ormolu,
  and HLint versions as the dev shell.
- If the project has no CI, tell the user the commands and that the gates
  currently run only in hooks. Do NOT invent a workflow file.

### 9. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/haskell-format-check.sh`
2. `hlint .`
3. `./scripts/haskell-strict-check.sh`

If the formatting check reports drift, tell the user to run
`ormolu --mode inplace` on the reported files and review the diff.

If HLint or the strict build fails, keep the configuration intact and fix the
code. Do NOT add broad `ignore` entries to `.hlint.yaml` or remove flags from
the warning set to make a gate pass.

## Migrating from the earlier setup

A repository that still has the hook id `fourmolu-check`, or a
`scripts/haskell-strict-check.sh` that carries the warning flags itself, was
set up by an earlier version. Follow [migration.md](references/migration.md).

## Important Notes

- Keep hooks and CI check-only. Do NOT add `ormolu --mode inplace`,
  `hlint --refactor`, or `cabal format` to hooks or CI.
- The warning set has one home, the project file. Do NOT pass warning flags
  in hook or CI commands; the only flags the gate adds are `-Werror` and
  `-fforce-recomp`.
- Do NOT run the strict build in the default build directory, and do NOT
  remove `-fforce-recomp`, to make the gate faster. Both are what keeps a
  warm build from passing with warnings in the source.
- `hlint .` fails on any hint, on a file that does not parse, and when it
  finds no Haskell file. It skips `dist-newstyle` and directories whose name
  starts with a dot, but it does lint vendored sources elsewhere in the tree.
  Do NOT use `hlint --git` in the gate: it exits 0 when there is no Haskell
  file.
- In a module that uses CPP, HLint and GHC see only the branch that is
  active for the current configuration. Code in the other branch is checked
  by none of the gates.
- The format check covers `*.hs`, `*.hs-boot`, and `*.hsig`. Literate
  Haskell (`*.lhs`) is not formatted by Ormolu and is not checked. Report
  such files to the user instead of assuming they are covered.
- A component with `buildable: False`, or one behind a Cabal flag that is
  off, is not built and so not checked.
- Passing these gates means the code is formatted, has no HLint finding, and
  compiles without the selected warnings. It says nothing about runtime
  behavior; the gate builds the test suites but does not run them.

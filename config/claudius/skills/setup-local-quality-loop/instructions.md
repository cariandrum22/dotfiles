# Setup Local Quality Loop

Set up check-only local hooks for a Nix flake repository with
[git-hooks.nix](https://github.com/cachix/git-hooks.nix), and the commit
message policy that goes with them. A profile run also adds the hook packs of
the profile and the repo-wide `CI - Lint` workflow.

Hooks and CI only check. Formatters and auto-fixers are run by the developer,
never by a hook or a CI job.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `git-hooks` | The `git-hooks` flake input, the `mkHook` and `mkHookWithStages` helpers, the `pre-commit-check` binding, and the dev shell wiring | [git-hooks.md](references/git-hooks.md) |
| `shell` | `shellcheck` and a check-only `shfmt` hook | [shell.md](references/shell.md) |
| `file-hygiene` | Whitespace, line ending, large file, file mode, data format, Markdown, and spelling hooks | [file-hygiene.md](references/file-hygiene.md) |
| `secrets` | The `gitleaks` hook for staged changes, and the CI step that scans the full history | [secrets.md](references/secrets.md) |
| `commitlint` | `commitlint.config.cjs`, `scripts/commitlint-pre-push.sh`, the `commitlint` and `commitlint-pre-push` hooks, and the CI steps for commit messages and the pull request title | [commitlint.md](references/commitlint.md) |

Templates live in `assets/<component>/`. The `git-hooks` component has no
templates. The `commitlint` component has a supporting reference in
`references/commitlint/`.

## Backend

This skill is the git-hooks.nix path. It has no other backend.

- A repository without a root `flake.nix`: run `/setup-nix-flake` first. If
  the repository will not use Nix, stop. The language skills carry a
  "Path B: pre-commit local hooks" procedure for such repositories; the five
  components here are not available there.
- A repository that already has another hook manager: see Preflight.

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

## Preflight

Run these checks before any step, in every kind of run. Change nothing until
they pass.

1. The repository has a root `flake.nix`. If not, stop as described under
   Backend.
2. No other hook manager owns the git hooks. Look for a `.pre-commit-config.yaml`
   that is a regular file, `lefthook.yml`, `.husky/`, and a value from
   `git config --get core.hooksPath`. If one exists, report it and ask the user
   to choose: keep the existing hooks (stop without changes), move them into
   `flake.nix` (the old configuration is removed in the same change), or skip
   this skill. Do not run two hook managers side by side: the git-hooks.nix
   shell hook refuses to install over a regular `.pre-commit-config.yaml` and
   clears a local `core.hooksPath`.
3. In a component-only run without `git-hooks`, `flake.nix` already has the
   git-hooks.nix wiring (the `git-hooks` input and a
   `git-hooks.lib.${system}.run` call). If not, ask the user to add
   `git-hooks` to the component list.

## Arguments

`$ARGUMENTS` takes one of two forms:

- `<profile>`: `rails-monorepo`, `tofu-infra`, `polyglot-oss`, or
  `assured-rust-backend`. This is a profile run: all Steps below.
  `assured-rust-backend` runs as `polyglot-oss` with the scopes and names of
  its own reference.
- `components=<list> [scopes]`: a component-only run. `<list>` is a
  comma-separated list of the component names above. `[scopes]` is an optional
  comma-separated list of commitlint scopes, such as
  `api,web,ci,deps,docs,nix,scripts,tooling`, and is valid only when
  `commitlint` is in the list.

Examples:

- `/setup-local-quality-loop tofu-infra`
- `/setup-local-quality-loop components=git-hooks`
- `/setup-local-quality-loop components=commitlint api,web,ci,deps,docs`

A bare word that equals one of the four profile names is the profile. Any
other bare comma-separated list is a commitlint scope list, never a
component list.

Stop and ask when the arguments fit neither form: no profile and no
`components=...`, both a profile and `components=...`, a scope list in a
profile run (the profile reference supplies the scopes), or a scope list
without the `commitlint` component. A profile takes its scopes from its
reference; to use other scopes, run `components=commitlint <scopes>` instead.

## Component Selection

Every component is opt-in. Do NOT apply all components blindly.

- Component-only run: accept only the names in the table above. If a name is
  unknown, report it and ask. Set up only the components in the list.
- Profile run: propose all five components, because every profile builds on
  them. Show the list with the change plan before editing and apply the
  components the user confirms. `git-hooks` cannot be dropped. If the user
  drops another one, record it in the summary, because the profile then has a
  gap.

Apply components in the order of the table, not in the order given:
`git-hooks` runs first because every other component adds hooks to the block
it creates. For each component, read its reference file and follow that
procedure.

## Profile References

In a profile run, read the matching quality-profile reference before editing:

- `rails-monorepo`:
  [../setup-quality-profile/references/rails-monorepo.md](../setup-quality-profile/references/rails-monorepo.md)
- `tofu-infra`:
  [../setup-quality-profile/references/tofu-infra.md](../setup-quality-profile/references/tofu-infra.md)
- `polyglot-oss`:
  [../setup-quality-profile/references/polyglot-oss.md](../setup-quality-profile/references/polyglot-oss.md)
- `assured-rust-backend`: the `polyglot-oss` reference, then
  [../setup-quality-profile/references/assured-rust-backend.md](../setup-quality-profile/references/assured-rust-backend.md),
  which takes precedence where the two differ

Extract the allowed commitlint scopes, the workflow, job, and step names, the
preferred hook names, and any profile-specific CI rules.

## Steps

These steps are the profile run. A component-only run applies the selected
components and then goes to Step 6.

### 1. Establish the shared hook foundation

Apply in this order:

1. `git-hooks` component: [git-hooks.md](references/git-hooks.md)
2. `/setup-nix-flake components=lint`
3. `shell` component: [shell.md](references/shell.md)
4. `file-hygiene` component: [file-hygiene.md](references/file-hygiene.md)
5. `secrets` component: [secrets.md](references/secrets.md)

### 2. Add the profile hook packs

#### `rails-monorepo`

Do NOT force `/setup-typescript-quality components=biome`. Frontend or
extension surfaces that need Vue, GraphQL, browser-extension, security, or
functional linting belong to `/setup-typescript-quality components=eslint` and
keep the domain-oriented root hook names of the profile reference.

#### `tofu-infra`

1. `/setup-tofu-project components=lint`
2. `/setup-tofu-project components=security`

#### `polyglot-oss` and `assured-rust-backend`

Do NOT add language hook packs here. `/setup-quality-profile` applies the
language and model skills after it has scanned the repository: the list in
its step 4 for `polyglot-oss` (Rust, Kani, Haskell, Lean, Python, Ruby, Go,
PureScript, TLA+, Tamarin, C, SQL, TypeScript), and the composition order of
the `assured-rust-backend` reference.

### 3. Add commitlint with the profile scopes

Apply the `commitlint` component: [commitlint.md](references/commitlint.md).

- `rails-monorepo` and `tofu-infra`: use the exact scope list of the profile
  reference.
- `polyglot-oss`: apply it without explicit scopes so that it infers the
  taxonomy, then keep the shared baseline scopes of the profile reference and
  drop every scope that maps to no durable domain of the repository.
- `assured-rust-backend`: use the shared baseline and assurance scopes of its
  reference, and add a code domain such as `core` or `adapters` only when it
  matches the workspace layout.

### 4. Generate the repo-wide lint workflow

Run `/setup-nix-flake components=ci-lint` after all hooks are in place. It is
the only writer of the lint workflow. It reads the final hook configuration
and inserts the CI steps that the `commitlint` and `secrets` components
define.

In a `rails-monorepo`, `polyglot-oss`, or `assured-rust-backend` run, the
stack skills add hooks after this skill. When `/setup-quality-profile` runs
this skill, skip this step and report it as deferred; `/setup-quality-profile`
runs `/setup-nix-flake components=ci-lint` after the last stack skill, and
first checks that the hook IDs its reference expects exist (the
`assured-rust-backend` reference lists them). In a
standalone run, generate the workflow now and tell the user to run
`/setup-nix-flake components=ci-lint` again after adding stack hooks.

### 5. Check the naming surface

Confirm that the result matches the profile reference. Report a mismatch and
ask before changing a name; `/setup-github-guardrails` owns renames of
workflows and jobs. When Step 4 was deferred, report the workflow items below
as not checked yet.

- the repo-wide lint workflow is named `CI - Lint` and its job `Lint`
- dependency installation runs before the hooks
- the commit message and pull request title steps run after the hooks
- `fetch-depth: 0` is kept
- CI does not skip local hooks by default; a `SKIP` entry is a last resort
  and carries an inline reason

### 6. Verify and summarize

Run the hooks once:

```shell
nix develop -c pre-commit run --all-files
```

A failing hook that reports an existing violation in the repository is a
finding for the user, not a setup error: list it and do not auto-fix it. If
Nix is not available or the user declines the run, say that the hooks were not
executed. Never report a check as passed that did not run.

Summarize:

- the components applied, skipped, and dropped
- the hooks added and the commit scopes used
- existing violations the hooks reported
- new files that must be tracked by git before the flake can see them
- CI steps that still need repository-specific commands

## Important Notes

- Stack-specific hooks are layered on top of this skill by
  `/setup-quality-profile`.
- Hook ids are part of the repository contract. Keep them stable even when
  the command behind them changes.
- One owner per responsibility: this skill owns the hooks and the content of
  the commit message, pull request title, and secret scan CI steps;
  `/setup-nix-flake components=ci-lint` owns the lint workflow file;
  `/setup-github-guardrails` owns workflow and job names, permissions, and
  branch protection.
- After a component-only run, summarize only what the applied components
  changed. Step 5 belongs to a profile run.

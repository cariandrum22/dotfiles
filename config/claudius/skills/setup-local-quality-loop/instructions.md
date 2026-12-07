# Setup Local Quality Loop

Establish a fast local-and-CI feedback loop for a Nix-based repository without inventing a new
project-specific policy surface.

It also carries the shared hook building blocks as components: `git-hooks`,
`shell`, `file-hygiene`, `secrets`, and `commitlint`. This skill replaces
`/setup-git-hooks`, `/setup-shell-lint`, `/setup-file-hygiene`,
`/setup-secrets-scan`, and `/setup-commitlint`. Each component keeps its former
procedure, hook ids, script names, and generated file names, so repositories
set up by the former skills stay compatible.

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

- A profile run expects a Nix-flake project with a root `flake.nix`. Step 1
  adds the `git-hooks.nix` infrastructure that every later step depends on.
- The `shell`, `file-hygiene`, `secrets`, and `commitlint` components add hooks
  to `flake.nix`. `git-hooks.nix` must be integrated in `flake.nix`. In a
  component-only run, if it is not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first, or to add `git-hooks`
  to the component list.
- The `commitlint` component needs the `mkHook`/`mkHookWithStages` helpers that
  the `git-hooks` component adds, and the `commitlint` package in the dev
  shell.
- Each reference lists the full prerequisites of its component. Check them
  before applying that component.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `git-hooks` | git-hooks.nix (cachix/git-hooks.nix) infrastructure in `flake.nix`: the `git-hooks` input, the `mkHook`/`mkHookWithStages` helpers, the `pre-commit-check` binding, and devShell wiring | [git-hooks.md](references/git-hooks.md) |
| `shell` | Shell script lint hooks (shellcheck, shfmt) | [shell.md](references/shell.md) |
| `file-hygiene` | File hygiene hooks (editorconfig, whitespace, line endings, large files, data format validation, markdownlint, typos) | [file-hygiene.md](references/file-hygiene.md) |
| `secrets` | Secret detection hooks (gitleaks, ripsecrets, detect-aws-credentials, detect-private-keys) | [secrets.md](references/secrets.md) |
| `commitlint` | commitlint with Conventional Commits rules, `commitlint.config.cjs`, `scripts/commitlint-pre-push.sh`, the `commitlint` and `commitlint-pre-push` hooks (commit-msg + pre-push), and GitHub Actions CI steps | [commitlint.md](references/commitlint.md) |

Templates live in `assets/<component>/`. The `git-hooks` component has no
templates. The `commitlint` component has a supporting reference in
`references/commitlint/`.

## Arguments

`$ARGUMENTS` may provide:

- a profile name: `rails-monorepo`, `tofu-infra`, or `polyglot-oss`.
- `components=...`: a comma-separated list of the component names above.
- a comma-separated list of commitlint scopes for the `commitlint` component,
  such as `api,web,ci,deps,docs,nix,scripts,tooling`.

Examples:

- `/setup-local-quality-loop tofu-infra`
- `/setup-local-quality-loop components=git-hooks`
- `/setup-local-quality-loop components=commitlint api,web,ci,deps,docs`

`components=...` selects the kind of run:

- Without `components=...`: profile run. The profile name is required and must
  be one of the three names above. Run every step of the Steps below. This is
  what `/setup-local-quality-loop` always did.
- With `components=...`: component-only run. Apply only the listed components
  and skip the profile references and the steps that run other skills. No
  profile name is needed. This is what `/setup-git-hooks`,
  `/setup-shell-lint`, `/setup-file-hygiene`, `/setup-secrets-scan`, and
  `/setup-commitlint` did on their own.

A bare word that equals one of the three profile names is the profile. Any
other bare comma-separated list is a commitlint scope list, never a
component list.

The scope list keeps the meaning it had in `/setup-commitlint`. Pass it to the
`commitlint` component unchanged; [commitlint.md](references/commitlint.md)
defines how to read it and what to infer when it is omitted. The other
components take no arguments.

If neither a profile name nor `components=...` is given, stop and ask which
profile or which components to use. If a profile name is given in a
component-only run, report that the profile steps are not part of that run and
ask. If a commitlint scope list is given in a profile run, report that Step 3
takes the scopes from the profile reference and ask. If a commitlint scope list
is given and the `commitlint` component is not selected, report it and ask.

## Component Selection

Read `$ARGUMENTS`.

With `components=...`: Every component is opt-in. Use that comma-separated
list. Accept only the names in the table above. If a name is unknown, report it
and ask. Set up only the components in the list.
Do NOT apply all components blindly.

Apply the listed components in the order of the table above, not in the order
given: `git-hooks` runs first because every other component adds hooks to the
block it creates. For each component, read its reference file and follow that
procedure.

Without `components=...` (profile run): all five components are the shared
foundation of every profile, as they were when this skill ran the former
skills. Steps 1 and 3 below apply them; do not ask which ones to set up.

## Profile References

In a profile run, read the matching quality-profile reference before editing:

- `rails-monorepo`:
  [../setup-quality-profile/references/rails-monorepo.md](../setup-quality-profile/references/rails-monorepo.md)
- `tofu-infra`:
  [../setup-quality-profile/references/tofu-infra.md](../setup-quality-profile/references/tofu-infra.md)
- `polyglot-oss`:
  [../setup-quality-profile/references/polyglot-oss.md](../setup-quality-profile/references/polyglot-oss.md)

Extract:

- the allowed commitlint scopes
- the expected `CI - Lint` naming surface
- the preferred hook names
- any profile-specific CI initialization rules and local/CI parity requirements

## Steps

These steps are the profile run. A component-only run applies only the
components selected under Component Selection and then finishes with Step 6.

For each component step, read its reference file and follow that procedure.
For each skill step, follow the instructions defined in that skill.

### 1. Establish the shared Nix hook foundation

Apply these components and skills in order:

1. `git-hooks` component: [git-hooks.md](references/git-hooks.md)
2. `/setup-nix-flake components=lint`
3. `shell` component: [shell.md](references/shell.md)
4. `file-hygiene` component: [file-hygiene.md](references/file-hygiene.md)
5. `secrets` component: [secrets.md](references/secrets.md)

If the repository does not contain a root `flake.nix`, stop and tell the user that this skill
expects a Nix-flake project.

### 2. Add profile-specific local hook packs

#### `rails-monorepo`

The shared foundation is the mandatory baseline.

Do NOT force `/setup-typescript-quality components=biome` automatically. Frontend or extension surfaces that need
Vue, GraphQL, browser-extension, security, or functional linting should be handled by
`/setup-typescript-quality components=eslint` and should keep domain-oriented root hook names as described in the
profile reference.

#### `tofu-infra`

Add these component skills before generating CI:

1. `/setup-tofu-project components=lint`
2. `/setup-tofu-project components=security`

#### `polyglot-oss`

The shared foundation is the mandatory baseline.

Do NOT force language-specific hook packs from this skill. For polyglot
repositories, apply the language skills later from `/setup-quality-profile`
after scanning the repository surface:

- `/setup-rust-lint`
- `/setup-haskell-lint`
- `/setup-lean-lint`
- `/setup-python-lint`
- `/setup-ruby-lint`
- `/setup-typescript-quality components=typecheck`
- `/setup-typescript-quality components=biome`
- `/setup-typescript-quality components=eslint`

When normalizing hook names, prefer the stable language-surface names from the
profile reference unless the repository already has a stronger domain-oriented
surface.

### 3. Add commitlint with the profile scopes

Apply the `commitlint` component: read
[commitlint.md](references/commitlint.md).

For `rails-monorepo` and `tofu-infra`, apply it with the exact scope list from
the profile reference.

For `polyglot-oss`, apply it without explicit scopes so it can
infer the repository taxonomy, then preserve the shared baseline scopes from
the profile reference and trim anything that does not map to a real durable
domain in the target repository.

### 4. Generate the repo-wide lint workflow

Run `/setup-nix-flake components=ci-lint` after all hooks are in place.

### 5. Normalize the naming surface

After generation, ensure the local and CI surface matches the profile:

- repo-wide lint workflow name is `CI - Lint`
- required jobs have stable human-readable `name:` values
- commitlint and PR-title lint run after `pre-commit`
- dependency installation happens before `pre-commit`
- `fetch-depth: 0` is preserved
- CI does not skip local hooks by default; any `SKIP` entry is a last resort with an inline reason

### 6. Finish cleanly

Summarize:

- which components were applied and which were skipped
- which hooks were added
- which commit scopes were used
- whether any hook names were normalized
- which CI steps still need repository-specific commands

## Important Notes

- This skill establishes the shared feedback loop. Stack-specific application or platform skills
  should be layered on top by `/setup-quality-profile`.
- Keep root hook names stable even if the underlying command changes.
- The `git-hooks` component must run first: every other component and every
  hook-adding skill depends on the `git-hooks.nix` wiring and the `mkHook`
  helpers it adds.
- `/setup-nix-flake components=ci-lint` must run after all hooks are in place
  because it reads the final hook configuration to generate CI.
- After a component-only run, summarize only what the applied components
  changed. The naming-surface checks in Step 5 belong to a profile run.
- Do NOT silently drop commitlint or PR-title lint from the lint workflow.

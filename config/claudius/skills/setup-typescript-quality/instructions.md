# Setup TypeScript Quality

Set up the quality stack for a JavaScript or TypeScript frontend from opt-in
components: typed ESLint, TypeScript type checking, Biome, stylelint, and
PandaCSS. This skill replaces `/setup-biome`, `/setup-ts-typecheck`,
`/setup-typed-eslint-monorepo`, `/setup-stylelint`, and `/setup-pandacss`. Each
component keeps its former procedure, hook ids, script names, and generated
file names, so repositories set up by the former skills stay compatible.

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

- The project has a `package.json`. In a monorepo, apply each component to the
  surface it was selected for.
- The `typecheck` component needs a `tsconfig.json` and `tsc` in the
  environment. Do NOT generate `tsconfig.json`.
- The `biome`, `typecheck`, and `pandacss` components add hooks. For Nix Flake
  projects, `git-hooks.nix` must be integrated in `flake.nix`. If not, tell the
  user to run `/setup-local-quality-loop components=git-hooks` first. For non-Nix projects, `pre-commit` must
  be installed, or the user must handle hook integration manually.
- The `pandacss` component needs `node` where hooks run.
- Each reference lists the full prerequisites of its component. Check them
  before applying that component.
- Do NOT run package installation commands automatically. Tell the user which
  commands to run. Do not switch package managers.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `eslint` | Typed ESLint for monorepo app or package surfaces that need more than Biome, such as Vue apps, browser add-ons, GraphQL-aware packages, and surfaces that require security or functional lint plugins | [eslint.md](references/eslint.md) |
| `typecheck` | `tsc --noEmit` type checking hook (`tsc-noEmit`) and `typecheck` script | [typecheck.md](references/typecheck.md) |
| `biome` | Biome linting and formatting for JavaScript/TypeScript/JSX/TSX with strict rules, `biome.json`, and the `biome-ci` hook | [biome.md](references/biome.md) |
| `stylelint` | stylelint for CSS/SCSS with a strict `.stylelintrc.yml` | [stylelint.md](references/stylelint.md) |
| `pandacss` | PandaCSS setup or hardening for React, React Router 7, Vite, and Storybook projects, with the `pandacss-practices` check | [pandacss.md](references/pandacss.md) |

Templates live in `assets/<component>/`. The `eslint` component has no
templates; its supporting references live in `references/eslint/`.

## Arguments

`$ARGUMENTS` is optional and may provide:

- `components=...`: a comma-separated list of the component names above.
- `profile=<rails-monorepo|polyglot-oss>`: the quality profile for the `eslint`
  component.
- a comma-separated list of target surfaces for the `eslint` component, such as
  `web,addon` or `apps/web,packages/graphql-types`.

Example: `/setup-typescript-quality components=eslint profile=polyglot-oss apps/web,packages/graphql-types`

`profile=...` and the surface list keep the meaning they had in
`/setup-typed-eslint-monorepo`. Pass them to the `eslint` component unchanged;
[eslint.md](references/eslint.md) defines how to read them and what to infer
when they are omitted. A bare comma-separated list is always a surface list,
never a component list. The other components take no arguments.

If `profile=...` or a surface list is given and the `eslint` component is not
selected, report it and ask.

## Steps

### 1. Select the components

Every component is opt-in. Read `$ARGUMENTS`.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect the repository, tell the user which components look
applicable and why, and ask which ones to set up. Set up only the components
the user confirms. Do NOT apply all components blindly. No component is
proposed without evidence from the repository or the request.

- `eslint`: propose for surfaces that need one or more of Vue single-file
  component support, browser extension or mixed browser and Node runtime
  linting, GraphQL-aware lint scripts, `eslint-plugin-security`,
  `eslint-plugin-functional`, or narrow file-pattern overrides. The full
  criteria are in
  [eslint/surface-selection.md](references/eslint/surface-selection.md).
- `typecheck`: propose when the project has a `tsconfig.json`.
- `biome`: propose for plain JavaScript or TypeScript surfaces that do not need
  the `eslint` criteria above.
- `stylelint`: propose when the project has CSS/SCSS stylesheets (the lint
  scripts target `app/assets/stylesheets`) or already has a Stylelint config
  (`.stylelintrc*` or `stylelint.config.*`).
- `pandacss`: propose when the project already has `panda.config.*` or depends
  on `@pandacss/dev`, or when the user asked to add PandaCSS to a React, React
  Router, Vite, or Storybook frontend.

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components proposed by the rules
above.

### 2. Check overlaps and conflicts

Report these before editing, and ask when the selection is ambiguous:

- `biome` and `eslint` on the same surface: Biome replaces both ESLint and
  Prettier, so do not set up both for one surface. Choose per surface. It is
  normal for one repository to use typed ESLint on some surfaces and Biome on
  simpler shared packages; do not force uniformity. Keep ESLint-managed
  surfaces separate from plain Biome-managed surfaces in hooks and CI when they
  have different dependency or framework needs.
- `biome` with an existing ESLint or Prettier setup: the `biome` procedure
  lists the conflicting tools and warns the user. Do NOT remove anything
  automatically.
- `biome` on Vue, Svelte, or Astro: Biome's support for these frameworks is
  experimental. Warn the user and suggest framework-specific lint plugins as
  supplements if needed. Vue surfaces match the `eslint` criteria.
- `biome` and `typecheck` are complementary: `biome` covers syntax rules,
  style, and formatting without type information; `typecheck` covers full type
  system validation. Neither replaces the other.
- `typecheck` and `eslint`: both use a `typecheck` script. Do NOT replace an
  existing stronger or more specific typecheck command. On Vue surfaces prefer
  `vue-tsc`; do not use plain `tsc` where a custom type checker such as
  `vue-tsc` or `astro check` is in use.
- `biome` and `eslint` both use the `lint` and `format:check` script names.
  Do NOT overwrite existing scripts with the same names.
- `pandacss` composes with `biome` and `typecheck` when the project needs JS/TS
  linting or type checking. If `styled-system/` is ignored, `panda:codegen`
  must run before type checking.

### 3. Apply the selected components in order

Apply the selected components in the order below. For each one, read its
reference file and follow that procedure. Skip the sections for components that
were not selected. If a component's prerequisites are already satisfied (e.g.
packages or config already exist), skip the redundant parts but still verify
correctness.

#### 3.1 `eslint`

Read [eslint.md](references/eslint.md). Set up or normalize typed ESLint for
the surfaces that need more than Biome, using `profile=...` and the surface
list from `$ARGUMENTS` when given.

#### 3.2 `typecheck`

Read [typecheck.md](references/typecheck.md). Add the `tsc --noEmit` hook and
the `typecheck` script.

#### 3.3 `biome`

Read [biome.md](references/biome.md). Add Biome with a strict `biome.json`, the
`package.json` scripts, and the `biome-ci` hook.

#### 3.4 `stylelint`

Read [stylelint.md](references/stylelint.md). Add stylelint with
`.stylelintrc.yml` and the `lint:css` scripts.

#### 3.5 `pandacss`

Read [pandacss.md](references/pandacss.md). Set up or harden PandaCSS and add
the `pandacss-practices` check.

## After Completion

Summarize which components were set up on which surfaces, which were skipped,
and which overlaps or conflicts from step 2 remain for the user to resolve.
Remind the user to run the package installation commands that the applied
components listed.

## Important Notes

- Each step is idempotent — if packages, scripts, hooks, or config already exist, they are skipped, not duplicated.
- The execution order matters: `eslint` runs first because it decides which surfaces keep typed ESLint and which should use Biome instead. `typecheck` and `biome` then cover the simpler surfaces. `pandacss` must run last because its validation uses the `typecheck` script.
- Hooks stay check-only. Do NOT use `biome check --write` in pre-commit hooks.
- This skill focuses on JavaScript, TypeScript, and stylesheet tooling. For Nix infrastructure (git-hooks, nix lint, shell lint, secrets scan, commitlint, etc.), use the corresponding `/setup-*` skills separately.

# Setup TypeScript Quality

Set up check-only quality gates for a JavaScript or TypeScript frontend from
opt-in components: TypeScript type checking, typed ESLint, Biome, stylelint,
and PandaCSS. The policy these components implement is
`rules/linter-policy-javascript-typescript.md`.

This skill replaces five removed skills (setup-biome, setup-ts-typecheck,
setup-typed-eslint-monorepo, setup-stylelint, and setup-pandacss); do not
invoke them. Hook ids, script names, and generated file names are the same as
in those skills.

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

- The surface has a `package.json`. A surface is one directory with its own
  `package.json`: the repository root, or an app or package in a monorepo.
  Every component is applied per surface.
- The package manager is detected, not chosen. Do NOT run package installation
  commands and do NOT switch package managers; tell the user which commands to
  run. [gates.md](references/gates.md) defines the detection.
- Hooks need a hook backend. For Nix Flake projects, `git-hooks.nix` must be
  integrated in `flake.nix`; if it is not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.
- Do NOT generate `tsconfig.json`. The `typecheck` component verifies an
  existing one.
- Each reference lists the further prerequisites of its component.

## Components

| Component | Sets up | Procedure |
|---|---|---|
| `typecheck` | The `typecheck` script (`tsc --noEmit`, or `tsc -b --noEmit` with project references), the `tsc-noEmit` hook, and the strict `tsconfig.json` baseline check | [typecheck.md](references/typecheck.md) |
| `eslint` | Typed ESLint (flat config, `typescript-eslint` strict type-checked presets) for surfaces that need what Biome cannot do | [eslint.md](references/eslint.md) |
| `biome` | Biome as linter and formatter with a strict `biome.json`, the `lint` script (`biome ci`), and the `biome-ci` hook | [biome.md](references/biome.md) |
| `stylelint` | stylelint for CSS/SCSS with a strict `.stylelintrc.yml`, the `lint:css` script, and the `stylelint` hook | [stylelint.md](references/stylelint.md) |
| `pandacss` | PandaCSS setup or hardening for React, React Router 7, Vite, and Storybook projects, with the `pandacss-practices` check | [pandacss.md](references/pandacss.md) |

Every component follows the shared conventions in
[gates.md](references/gates.md): package-manager detection, package scripts as
the gates, hook wiring, CI, and the proof that a gate can fail. Read it before
applying the first component.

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

Pass `profile=...` and the surface list to the `eslint` component unchanged;
[eslint.md](references/eslint.md) defines how to read them and what to infer
when they are omitted. A bare comma-separated list is always a surface list,
never a component list. The other components take no arguments.

If `profile=...` or a surface list is given and the `eslint` component is not
selected, report it and ask.

## Steps

### 1. Select the components

Every component is opt-in. There is no default set.

If the user passed `components=...`, use that comma-separated list. Accept only
the names in the table above. If a name is unknown, report it and ask.

Otherwise inspect each surface, tell the user which components the table below
proposes and on what evidence, and ask which ones to set up.
Set up only the components the user confirms.
Do NOT apply all components blindly. Propose a component only when its
evidence is present.

| Component | Propose when |
|---|---|
| `typecheck` | The surface has a `tsconfig.json`. |
| `eslint` | The surface needs at least one thing Biome cannot do: Vue, Svelte, or Astro files; type-aware lint rules; `eslint-plugin-security` or `eslint-plugin-functional`; GraphQL-aware linting. Full criteria: [eslint/surface-selection.md](references/eslint/surface-selection.md). |
| `biome` | The surface has JavaScript or TypeScript sources and does not meet the `eslint` criteria. |
| `stylelint` | The surface has hand-written `.css` or `.scss` files and needs property order, design-token, specificity, or SCSS rules; or it already has a stylelint config (`.stylelintrc*`, `stylelint.config.*`). |
| `pandacss` | The surface has `panda.config.*` or depends on `@pandacss/dev`; or the user asked to add PandaCSS. |

If the user explicitly requested applying all changes without confirmation, do
not wait for the confirmation. Apply the components that the table proposes.

### 2. Assign one owner per responsibility

Decide this per surface before editing, report it, and ask when the evidence is
ambiguous. Each responsibility has exactly one owner.

| Responsibility | Owner |
|---|---|
| Types | `typecheck`. Neither linter replaces it. |
| JS/TS lint | `biome` or `eslint`, never both; do not set up both for one surface. A repository may use ESLint on some surfaces and Biome on others. |
| Formatting | Biome, on every surface where Biome fully supports the files. Prettier only on surfaces with Vue, Svelte, or Astro files, or where the project already uses Prettier and keeps it. ESLint never formats. |
| CSS/SCSS lint | `stylelint` when it is selected; then turn off Biome's CSS linter (`css.linter.enabled: false`). Otherwise Biome's CSS linter. |
| CSS/SCSS formatting | The surface's formatter (Biome or Prettier). stylelint never formats. |
| Unused code | The linter. Do not also enable `noUnusedLocals` or `noUnusedParameters` in `tsconfig.json`. |
| Design tokens in PandaCSS code | `typecheck` (through `strictTokens`) plus the `pandacss-practices` check. |

Conflicts to report:

- An existing tool that loses its responsibility under this table (for
  example ESLint or Prettier on a surface that moves to Biome). List it and
  the files that configure it. Do NOT remove anything automatically.
- An existing script named `lint`, `format:check`, `typecheck`, or `lint:css`
  that does something different from the gate. Do NOT overwrite it.
- `pandacss` selected without a `typecheck` gate on the same surface:
  `strictTokens` violations are type errors, so nothing would report them.

### 3. Apply the selected components in order

Apply the selected components in this fixed order, whatever order the user
listed them in. For each one, read its reference file and follow that
procedure. Skip parts that are already satisfied, but still verify them.

1. `typecheck`: [typecheck.md](references/typecheck.md)
2. `eslint`: [eslint.md](references/eslint.md)
3. `biome`: [biome.md](references/biome.md)
4. `stylelint`: [stylelint.md](references/stylelint.md)
5. `pandacss`: [pandacss.md](references/pandacss.md)

Why this order: `typecheck` runs first because it owns the `typecheck` script
and the TypeScript version that typed ESLint and PandaCSS depend on. `eslint`
runs before `biome` because an ESLint surface may still use Biome as its
formatter. `stylelint` runs after `biome` because it turns off Biome's CSS
linter. `pandacss` must run last because its validation runs code generation
and then the `typecheck` script.

### 4. Prove each gate and report

For every gate that was added, do the two checks in
[gates.md](references/gates.md) section 5: the gate reports the real source
files, and it fails on a deliberate violation.

Then summarize: the components set up on each surface, the owner table from
step 2, the gates and hooks added, the result of the gate proof, anything
skipped, conflicts left for the user, and the package installation commands
the user still has to run.

## Important Notes

- Hooks and CI stay check-only. Fixers are developer commands.
- Every step is idempotent: existing packages, scripts, hooks, and config are
  verified, not duplicated.
- This skill covers JavaScript, TypeScript, and stylesheet tooling. Hook
  infrastructure, CI workflow structure, and other languages belong to
  `/setup-local-quality-loop`, `/setup-github-guardrails`, and the other
  `/setup-*` skills.

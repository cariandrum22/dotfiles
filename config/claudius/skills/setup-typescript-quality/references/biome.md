# Biome (`biome` component)

Add Biome as the linter and formatter of a surface, with a strict `biome.json`,
the `lint` gate (`biome ci`), and the `biome-ci` hook. On a surface that Biome
manages it replaces both ESLint and Prettier.

Component `biome` of `/setup-typescript-quality`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. Package-manager
detection, hook wiring, and CI follow [gates.md](gates.md).

## What Biome covers

Checked against Biome 2.6:

| Files | Status |
|---|---|
| JavaScript, TypeScript, JSX, TSX, JSON, JSONC, CSS, SCSS, GraphQL | Parsing, formatting, and linting supported |
| HTML | Linting supported; the formatter is experimental and off by default |
| Vue, Svelte, Astro | Experimental (parsing, formatting, and linting). Do not make Biome the only linter or the formatter of such a surface; that is an `eslint` surface |

Biome has no stable type-aware lint rules (its `types` domain rules such as
`noFloatingPromises` are in `nursery`). A surface that needs them is an
`eslint` surface. Type checking itself is the `typecheck` component.

## Prerequisites

- The surface has a `package.json` and a `.gitignore` (see step 2).
- Exactly one source of the Biome binary per repository:
  - default: the `@biomejs/biome` devDependency, pinned to an exact version;
  - Nix Flake projects: `pkgs.biome` in `devShells.default.packages`, and no
    `@biomejs/biome` devDependency.

  Never both. Package scripts prefer `node_modules/.bin`, so two sources mean
  two versions, and the `$schema` version matches only one of them.

## Steps

### 1. Install Biome

Check which source the repository already uses.

- devDependency: if `@biomejs/biome` is absent, tell the user to run the
  "add an exact dev dependency" command from [gates.md](gates.md) for
  `@biomejs/biome`. The exact pin is required: Biome adds and changes lint
  rules and configuration keys in minor releases.
- Nix dev shell: verify that `pkgs.biome` is in `devShells.default.packages`.
  If not, add it.

The template needs Biome 2.5.0 or newer (it uses `linter.rules.preset`). If
the installed version is older, report it and ask before continuing.

### 2. Create `biome.json`

If `biome.json` or `biome.jsonc` already exists, go to step 3.

Create `biome.json` in the surface root from
[biome.json.template](../assets/biome/biome.json.template). Replace
`__BIOME_VERSION__` with the installed version: the exact version in
`devDependencies`, or `biome --version` in the Nix dev shell. If the version
cannot be determined, omit the `$schema` field rather than guessing.

The template enables `vcs.useIgnoreFile`, so the repository must have a `.gitignore`.
If `.gitignore` is missing, create an empty `.gitignore` before running Biome, or
set `vcs.useIgnoreFile` to `false` and report that this weakens the baseline.
Prefer creating `.gitignore`; without it `biome ci` stops with a configuration
error before checking any source file.

If the `stylelint` component is also selected for this surface, add this
block, so that stylelint is the only stylesheet linter and Biome only formats
CSS and SCSS:

```json
{
  "css": {
    "linter": { "enabled": false }
  }
}
```

### 3. Verify an existing configuration

If `biome.json` already existed, run `biome migrate` (without `--write`) and
compare the file with the table. If the migration reports changes or a setting
is missing or weaker, do NOT overwrite it: report the discrepancies and ask.

- `biome migrate --write` rewrites deprecated keys, for example
  `"recommended": true` to `"preset": "recommended"`. Read the diff afterwards
  and confirm that no `preset` became `"none"`; Biome versions before 2.6.10
  could produce that.
- A `$schema` version that differs from the installed version is only an
  informational diagnostic; it does not fail `biome ci`. Update it whenever
  Biome is upgraded.

Required settings:

| Setting | Required Value | Rationale |
|---|---|---|
| `linter.enabled` | `true` | Must not be disabled |
| `formatter.enabled` | `true` | Must not be disabled |
| `linter.rules.preset` | `"recommended"` or `"all"` | Baseline rule coverage. `linter.rules.recommended` is the deprecated spelling |
| `assist.actions.source.organizeImports` | `"on"` | Import order is enforced by `biome ci` |
| `formatter.lineEnding` | `"lf"` | Unix line endings only |
| `vcs.enabled` | `true` | Enable VCS integration |
| `vcs.useIgnoreFile` | `true` when `.gitignore` exists | Respect `.gitignore`; requires the file to exist |
| `correctness.noUnusedImports` | `"error"` | Dead imports must not pass |
| `correctness.noUnusedVariables` | `"error"` | Dead variables must not pass |

The template sets every customized rule to `"error"`. The gate runs with
`--error-on-warnings`, so `"warn"` is not a softer level: it also fails. To
relax a rule, turn it off for a narrow `overrides` entry, with the reason in
the commit message.

### 4. Add `package.json` scripts

Add the scripts that are absent. Do NOT overwrite existing scripts with the
same names; report the difference and ask.

```json
{
  "scripts": {
    "lint": "biome ci --error-on-warnings",
    "format:check": "biome format",
    "lint:fix": "biome check --write",
    "format": "biome format --write"
  }
}
```

- `lint` is the gate. `biome ci` checks lint rules, formatting, and import
  order, never writes, and has no `--write` or `--staged` option.
  `--error-on-warnings` makes warnings fail.
- `format:check` checks formatting only. `lint` already includes it; the
  script exists so that every surface offers the same script names.
- `lint:fix` and `format` are developer commands. `biome check --write`
  applies formatting and safe fixes.
- Do not add `--no-errors-on-unmatched`. Do not pass paths unless the surface
  needs them; without paths Biome checks the current directory and honors
  `.gitignore`.

On an `eslint` surface that uses Biome only as its formatter, do not add the
`lint` script from this component. Set `linter.enabled` to `false` and the
`organizeImports` action to `"off"` in that surface's `biome.json`, and add
only `format:check` and `format`.

### 5. Add the hook

Wire the hook as described in [gates.md](gates.md) section 3:

- Nix git-hooks.nix: [hooks.nix.template](../assets/biome/hooks.nix.template)
- pre-commit: [pre-commit-hooks.yaml.template](../assets/biome/pre-commit-hooks.yaml.template)

Hook added:

- **biome-ci**: runs `<pm-run> lint` (lint, format, and import-order check; no
  auto-fix).

### 6. Report tools that Biome replaces

If the surface also has any of the following, report it. Do NOT remove
anything automatically.

| Tool | Detection | Recommendation |
|---|---|---|
| ESLint | `eslint.config.*`, `.eslintrc*`, `eslint` in `devDependencies` | Remove after `biome migrate eslint`, unless the surface is an `eslint` surface |
| Prettier | `.prettierrc*`, `prettier.config.*`, `prettier` in `devDependencies` | Remove after `biome migrate prettier`; two formatters on one file set conflict |
| `eslint-plugin-prettier`, `eslint-config-prettier` | In `devDependencies` | Remove together with Prettier |

`biome migrate eslint` and `biome migrate prettier` import settings from those
tools into `biome.json`; add `--write` to apply. Migration guide:
`https://biomejs.dev/guides/migrate-eslint-prettier/`

### 7. Validate

Run `<pm-run> lint` and do the gate proof in [gates.md](gates.md) section 5.
Run `biome ci --verbose` once to see the list of processed files: with no
source files, `biome ci` still checks `biome.json` itself and exits 0, so a
clean exit code alone proves nothing.

If there are violations:

- Formatting and import order: tell the user to run `<pm-run> lint:fix`.
- Lint: list them and let the user decide how to resolve them.

## Test File Overrides

The template has one `overrides` block that turns off `noExplicitAny` and
`noNonNullAssertion` for `*.test.ts(x)` and `*.spec.ts(x)` files. Production
code is unaffected.

## Important Notes

- Do NOT enable `nursery` rules in the gate. They change between Biome
  releases.
- Commit `biome.json`.
- Biome does not type-check and does not configure coverage.

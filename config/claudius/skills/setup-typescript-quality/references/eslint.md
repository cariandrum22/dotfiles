# Typed ESLint (`eslint` component)

Set up or normalize typed ESLint on the surfaces where Biome would lose
framework, type-aware, security, or domain-specific checks. On every other
surface use the `biome` component ([biome.md](biome.md)).

Component `eslint` of `/setup-typescript-quality`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. Package-manager
detection, hook wiring, and CI follow [gates.md](gates.md).

## Arguments

In this file, `$ARGUMENTS` means the skill arguments without the
`components=...` token.

`$ARGUMENTS` is optional and may provide
`profile=<rails-monorepo|polyglot-oss>` plus a comma-separated list of target
surfaces such as:

- `web,addon`
- `apps/web,packages/graphql-types`
- `profile=polyglot-oss apps/web,packages/graphql-types`

If a surface list is given, restrict changes to those surfaces. If it is
omitted, inspect the repository and infer the candidate surfaces.

If the profile is omitted, use `rails-monorepo` only when the repository
clearly has a Rails API plus frontend or package surfaces under a shared root.
Use `polyglot-oss` otherwise, and report that assumption.

## References

Read the quality-profile reference that matches the selected profile before
editing:

- [../../setup-quality-profile/references/rails-monorepo.md](../../setup-quality-profile/references/rails-monorepo.md)
- [../../setup-quality-profile/references/polyglot-oss.md](../../setup-quality-profile/references/polyglot-oss.md)

Do not read or apply the `rails-monorepo` profile when the profile is
`polyglot-oss` or when the repository lacks a Rails API surface.

Then read these local references:

- [eslint/surface-selection.md](eslint/surface-selection.md)
- [eslint/rule-patterns.md](eslint/rule-patterns.md)

Use the selected profile reference for hook naming and CI policy. Use the local
references for ESLint-vs-Biome selection and surface-specific rule patterns.

## Version facts

Checked against ESLint 10 and `typescript-eslint` 8:

- ESLint 10 reads only flat config (`eslint.config.js`, `.mjs`, `.cjs`, `.ts`,
  `.mts`, `.cts`). A `.eslintrc*` file is ignored, and ESLint exits with
  "couldn't find an eslint.config.* file". Migrate it; do not keep it.
- `defineConfig` and `globalIgnores` come from `eslint/config`. The
  `tseslint.config()` helper is deprecated in favor of them.
- `typescript-eslint` declares a `typescript` peer range. The installed
  TypeScript must be inside it (`npm view typescript-eslint peerDependencies`).
- Typed linting needs every linted file to belong to a `tsconfig`. A file that
  does not is a parsing error, which is the correct outcome.

## Steps

### 1. Identify the JS and TS surfaces

Inspect the workspace directories (`apps/*`, `packages/*`, and whatever
`pnpm-workspace.yaml` or the `workspaces` field of `package.json` lists). For
each candidate surface, inspect `package.json`, `eslint.config.*` or
`.eslintrc*`, `tsconfig*.json`, and framework markers.

### 2. Decide which surfaces use ESLint

Apply [eslint/surface-selection.md](eslint/surface-selection.md). If a surface
does not meet the criteria, do NOT set up ESLint there; recommend the `biome`
component or keep the existing simpler stack.

### 3. Install packages

For each ESLint surface, check `devDependencies` for `eslint`, `@eslint/js`,
and `typescript-eslint`, plus the plugins that
[eslint/rule-patterns.md](eslint/rule-patterns.md) lists for that surface type.
Tell the user to add the missing ones with the "add an exact dev dependency"
command from [gates.md](gates.md). Do NOT run it yourself.

### 4. Write or normalize the flat config

Create `eslint.config.mjs` in the surface root when the surface has no ESLint
config. When it has one, merge the missing pieces; do not rewrite a stronger
config.

Baseline:

```js
import js from '@eslint/js';
import { defineConfig, globalIgnores } from 'eslint/config';
import tseslint from 'typescript-eslint';

export default defineConfig(
  globalIgnores(['dist/', 'coverage/']),
  {
    files: ['**/*.{ts,tsx,mts,cts}'],
    extends: [
      js.configs.recommended,
      tseslint.configs.strictTypeChecked,
      tseslint.configs.stylisticTypeChecked,
    ],
    languageOptions: {
      parserOptions: {
        projectService: true,
        tsconfigRootDir: import.meta.dirname,
      },
    },
    linterOptions: {
      reportUnusedDisableDirectives: 'error',
      reportUnusedInlineConfigs: 'error',
    },
  },
  {
    files: ['**/*.{js,mjs,cjs}'],
    extends: [js.configs.recommended, tseslint.configs.disableTypeChecked],
  },
);
```

Requirements:

- `strictTypeChecked` and `stylisticTypeChecked` are the baseline. Do not
  downgrade to `recommended`.
- `projectService: true` with `tsconfigRootDir` set to the surface. Do not use
  `parserOptions.project` for new work.
- Every file extension the surface contains must appear in some `files`
  pattern. ESLint lints only `.js`, `.mjs`, and `.cjs` by default; a `.vue` or
  `.ts` file that no `files` pattern matches is skipped without a message.
- `globalIgnores` lists only build output and generated code of the surface.
- Add framework and domain plugins from
  [eslint/rule-patterns.md](eslint/rule-patterns.md) only where the surface
  needs them. Do NOT copy one ruleset to every surface.
- No formatting rules and no `eslint-plugin-prettier`. If the surface formats
  with Prettier and a plugin's preset contains formatting rules (for example
  the Vue presets), put `eslint-config-prettier` last.

When a rule is too strict for a subset of files, narrow it by `files` pattern
instead of turning it off globally. Typical targets: `**/*.vue`,
`**/*.test.*`, `**/*.spec.*`, `**/*.stories.*`, `**/stores/**/*.ts`,
`scripts/**/*.mjs`, and e2e directories.

### 5. Add the scripts

Add the scripts that are absent. Do NOT overwrite existing scripts with the
same names; report the difference and ask.

```json
{
  "scripts": {
    "lint": "eslint . --max-warnings 0",
    "lint:fix": "eslint . --fix"
  }
}
```

- `lint` is the gate. `--max-warnings 0` makes warnings fail; without it
  ESLint exits 0 on warnings.
- Do not add `--cache`, `--no-error-on-unmatched-pattern`,
  `--pass-on-no-patterns`, `--no-warn-ignored`, or `--quiet` to the gate.
- `format:check` and `format` come from the surface's formatter, as assigned in
  the owner table of the skill's `instructions.md`: Biome in formatter-only
  mode ([biome.md](biome.md) step 4), or `prettier --check .` and
  `prettier --write .` on a Prettier surface.
- The `typecheck` script belongs to the `typecheck` component
  ([typecheck.md](typecheck.md)). Typed linting is not a type check. If the
  surface has no `typecheck` gate, report that and recommend the component.
- Keep auxiliary scripts the surface already has, such as `lint:graphql`.

### 6. Add the hooks

Wire one hook per ESLint surface as described in [gates.md](gates.md)
section 3. Name the hook after the surface, as the profile reference
prescribes (`web-lint`, `addon-lint`, `packages-lint`), and run every gate of
that surface from it:

```nix
web-lint = mkHook "web-lint" "bash -c 'cd apps/web && <pm-run> lint && <pm-run> typecheck && <pm-run> format:check'";
```

In CI, follow [gates.md](gates.md) section 4, use step names with a path
qualifier, and keep ESLint surfaces separate from Biome surfaces when their
dependencies differ.

### 7. Validate and report

Run `<pm-run> lint` per surface and do the gate proof in
[gates.md](gates.md) section 5. Use a type-aware violation for the proof (for
example a promise that is not awaited), so that it also proves that type
information reaches the rules.

Summarize:

- which surfaces use typed ESLint and which should use Biome instead
- which scripts, hooks, and CI steps were added or normalized
- which `.eslintrc*` files still need migration
- any surface that still needs a framework-specific lint command

## Important Notes

- When a surface already has a stronger typed ESLint setup, merge missing
  pieces rather than rewriting the config.
- Do not disable type-aware linting to make ESLint faster. Narrow the surface
  or its `files` patterns instead.

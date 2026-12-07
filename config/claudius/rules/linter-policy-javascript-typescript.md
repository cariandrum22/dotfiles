## Linter and Formatter Configuration Policy - JavaScript/TypeScript

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-typescript-quality` skill; this file states what is required and why.

A *surface* is one directory with its own `package.json`: the repository root, or an app or
package in a monorepo. Every requirement below applies per surface.

### Required Tools

1. **TypeScript compiler** (REQUIRED for TypeScript surfaces - Type Check)
   - Gate: `tsc --noEmit`, or `tsc -b --noEmit` when the root `tsconfig.json` has `references`
   - Surfaces with their own checker use it instead (`vue-tsc`, `astro check`)
   - No linter replaces the type check

2. **Biome** (REQUIRED by default - Linter and Formatter)
   - One Rust binary that lints, formats and sorts imports for JavaScript, TypeScript, JSX,
     TSX, JSON, CSS and SCSS
   - Gate: `biome ci --error-on-warnings` (lint, format and import-order check; never writes)
   - Fix: `biome check --write` (developer command)

3. **ESLint with typescript-eslint** (REQUIRED instead of Biome's linter on surfaces that
   need it)
   - Use it on a surface that needs what Biome cannot do: Vue, Svelte or Astro files (Biome's
     support is experimental), type-aware lint rules, `eslint-plugin-security`,
     `eslint-plugin-functional`, or a custom parser
   - Gate: `eslint . --max-warnings 0`
   - Fix: `eslint . --fix` (developer command)

4. **stylelint** (OPTIONAL - Stylesheet Linter)
   - Only for surfaces with hand-written CSS or SCSS that need property order, design-token,
     specificity or SCSS rules
   - Gate: `stylelint "<glob>" --max-warnings=0`

5. **Prettier** (ONLY where Biome cannot format)
   - Surfaces with Vue, Svelte or Astro files, or surfaces that already use Prettier and keep it
   - Gate: `prettier --check .`

### Ownership

Each responsibility has exactly one owner per surface. Two tools on one responsibility produce
duplicate or contradictory reports.

| Responsibility | Owner |
|---|---|
| Types | TypeScript compiler |
| JS/TS lint | Biome, or ESLint on an ESLint surface. Never both |
| JS/TS/JSON formatting | Biome wherever it fully supports the files; otherwise Prettier. ESLint never formats (no formatting rules, no `eslint-plugin-prettier`) |
| Import order | Biome (`assist.actions.source.organizeImports`) on Biome surfaces |
| Unused code | The linter. Do not also set `noUnusedLocals` or `noUnusedParameters` |
| CSS/SCSS lint | stylelint when it is used, with Biome's CSS linter turned off (`css.linter.enabled: false`); otherwise Biome |
| CSS/SCSS formatting | The surface's formatter. stylelint never formats |

One repository may use ESLint on some surfaces and Biome on others. Do not force one linter on
every surface when that removes checks.

### Package Manager and Versions

- Detect the package manager from the `packageManager` field of `package.json`, then from the
  lockfile: `package-lock.json` (npm), `pnpm-lock.yaml` (pnpm), `yarn.lock` (Yarn), `bun.lock`
  or `bun.lockb` (Bun). Never switch package managers, and never hard-code one in a shared
  example.
- Every tool is a `devDependency` pinned to an exact version and recorded in the lockfile.
  Biome changes lint rules and configuration keys in minor releases, and TypeScript changes
  type-checking behavior in minor releases.
- One source per tool. If a Nix dev shell provides Biome (`pkgs.biome`), do not also add the
  `@biomejs/biome` devDependency. TypeScript always comes from `devDependencies`, so the gate,
  the editor and typed ESLint use the same version.
- The TypeScript version must be inside the `typescript` peer range of `typescript-eslint` on
  surfaces that use it.
- The `$schema` version in `biome.json` equals the installed Biome version. After an upgrade
  run `biome migrate`, review the diff, and update `$schema`.
- CI installs with the frozen-lockfile command of the package manager (`npm ci`,
  `pnpm install --frozen-lockfile`, `yarn install --immutable`,
  `bun install --frozen-lockfile`).

### Gates

Each gate is one `package.json` script. Developers, hooks and CI run that script, so all three
check the same thing with the same tool version.

```json
{
  "scripts": {
    "typecheck": "tsc --noEmit",
    "lint": "biome ci --error-on-warnings",
    "format:check": "biome format",
    "lint:fix": "biome check --write",
    "format": "biome format --write"
  }
}
```

On an ESLint surface, `lint` is `eslint . --max-warnings 0` and `lint:fix` is `eslint . --fix`.
With stylelint, `lint:css` is the stylesheet gate.

Gates MUST be check-only and MUST fail closed:

- Hooks and CI never write files. `biome check --write`, `eslint --fix`, `stylelint --fix` and
  `prettier --write` are developer commands. No hook stages files on the developer's behalf.
- Warnings fail (`--error-on-warnings`, `--max-warnings 0`).
- "Nothing was checked" is a failure. Do NOT use `--no-errors-on-unmatched` (Biome),
  `--no-error-on-unmatched-pattern` or `--pass-on-no-patterns` (ESLint), `--allow-empty-input`
  (stylelint), `--noCheck` (tsc), or `|| true`.
- No result caches in a gate (`eslint --cache`, `stylelint --cache`). A type-aware result for
  one file depends on other files.
- Hooks run on the whole surface and take no file names. A staged-files type check is not the
  project's type check: with file arguments `tsc` does not load `tsconfig.json`.
- Known vacuous passes to rule out:
  - `tsc --noEmit` on a solution-style `tsconfig.json` (`"files": []` with `references`)
    checks nothing and exits 0. Use `tsc -b --noEmit`.
  - `biome ci` with no source files still checks `biome.json` and exits 0.
  - ESLint skips, without a message, any file that no `files` pattern of the config matches.
  - A partial `include` in `tsconfig.json` leaves tests, scripts or tool configs unchecked.

### Configuration - Biome

`biome.json` in the surface root (Biome 2.5 or newer). The full strict template is the
`biome.json.template` asset of `/setup-typescript-quality`; these settings are required:

```json
{
  "$schema": "https://biomejs.dev/schemas/<installed-version>/schema.json",
  "vcs": { "enabled": true, "clientKind": "git", "useIgnoreFile": true },
  "assist": { "actions": { "source": { "organizeImports": "on" } } },
  "formatter": { "enabled": true, "lineEnding": "lf" },
  "linter": {
    "enabled": true,
    "rules": {
      "preset": "recommended",
      "correctness": {
        "noUnusedImports": "error",
        "noUnusedVariables": "error"
      }
    }
  }
}
```

- `linter.rules.preset` replaces the deprecated `linter.rules.recommended`.
- Configure rules as `"error"`. The gate fails on warnings, so `"warn"` is not a softer level.
- Do not enable `nursery` rules in the gate.
- `vcs.useIgnoreFile` needs a `.gitignore`; without one Biome stops with a configuration error.
- Relax a rule only in a narrow `overrides` entry (for example `noExplicitAny` in test files).

### Configuration - ESLint

Flat config only (`eslint.config.mjs`). ESLint 10 ignores `.eslintrc*` files.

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

- Required packages: `eslint`, `@eslint/js`, `typescript-eslint`. Use `defineConfig` from
  `eslint/config`; `tseslint.config()` is deprecated.
- `strictTypeChecked` and `stylisticTypeChecked` are the baseline, with `projectService: true`.
- Add plugins only where the surface needs them: `eslint-plugin-vue` with `vue-eslint-parser`,
  `eslint-plugin-security`, `eslint-plugin-functional`. Every file extension of the surface
  must appear in a `files` pattern.
- With Prettier on the surface, put `eslint-config-prettier` last when a plugin preset
  contains formatting rules.
- Narrow a rule by `files` pattern instead of turning it off globally.

### Configuration - TypeScript

`tsconfig.json` is project-specific (module, JSX and path settings), so there is no template.
The effective `compilerOptions` must satisfy this baseline.

Required:

| Option | Value | Why |
|---|---|---|
| `strict` | `true`, set explicitly | The default depends on the TypeScript version |
| `noUncheckedIndexedAccess` | `true` | Index access returns `T \| undefined` |
| `exactOptionalPropertyTypes` | `true` | A missing property is not `undefined` |
| `noImplicitOverride` | `true` | Overrides are marked with `override` |
| `noFallthroughCasesInSwitch` | `true` | No silent fallthrough |
| `noImplicitReturns` | `true` | Every code path returns |
| `noCheck` | absent or `false` | `true` disables type checking |
| `forceConsistentCasingInFileNames` | absent or `true` | Must not be turned off |
| `baseUrl` | absent | Deprecated in TypeScript 6.0, removed in 7.0; `paths` are relative to the `tsconfig.json` |

Recommended:

| Option | Value | Why |
|---|---|---|
| `verbatimModuleSyntax` | `true` | Imports are emitted as written; type-only imports say `type`. Not usable for sources compiled to CommonJS but written with `import`/`export` |
| `isolatedModules` | `true` | Every file can be transpiled alone |
| `noUncheckedSideEffectImports` | `true` | An unresolved side-effect import is an error |
| `noPropertyAccessFromIndexSignature` | `true` | Index-signature keys use bracket access |
| `moduleDetection` | `"force"` | Every file is a module |
| `skipLibCheck` | `true` | Faster; skips errors inside dependencies' `.d.ts` files |

Do not suppress type errors with `// @ts-ignore`, `// @ts-nocheck` or `any`. Use
`// @ts-expect-error` with a reason when a suppression is unavoidable.

### Configuration - stylelint

`.stylelintrc.yml` from the `stylelintrc.yml.template` asset of `/setup-typescript-quality`:
`stylelint-config-standard-scss`, `stylelint-order` and `stylelint-declaration-strict-value`,
with `reportNeedlessDisables`, `reportInvalidScopeDisables` and
`reportDescriptionlessDisables` enabled. The gate glob names the real stylesheet directory of
the surface; a glob that matches no file fails, and that failure is correct.

### Hooks

- Hooks call the gate scripts through the detected package manager (`<pm-run> lint`,
  `<pm-run> typecheck`). They do not call fixers.
- Hook backend: git-hooks.nix in Nix Flake projects, otherwise pre-commit. Do not add husky or
  lint-staged; lint-staged passes staged file names, which the gates must not receive.
- If the type check is too slow for `pre-commit`, move it to `pre-push`. Do not remove it.

### CI/CD Integration

CI runs the same gate scripts after a frozen install. If CI already runs the repository hooks,
add only the install step. Substitute the commands of the detected package manager:

```yaml
- name: Check out
  uses: actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1
  with:
    persist-credentials: false

- name: Set up Node.js
  uses: actions/setup-node@8fccf151e3ba8038c300f83b40c8fd1e94f9c5ce # v7.2.0
  with:
    node-version-file: package.json

- name: Install dependencies
  run: npm ci

- name: Type check
  run: npm run typecheck

- name: Lint and format check
  run: npm run lint
```

`node-version-file: package.json` reads `engines.node` (or a `volta`/`devEngines` entry);
point it at `.node-version` or `.nvmrc` if the project uses one of those instead.

### Editor Integration

**VSCode**, on a Biome surface:

```json
{
  "editor.defaultFormatter": "biomejs.biome",
  "editor.formatOnSave": true,
  "editor.codeActionsOnSave": {
    "source.organizeImports.biome": "explicit"
  }
}
```

Format-on-save in the editor is a developer convenience. It does not replace the gate.

### Framework-Specific Notes

- **React**: Biome covers hooks rules (`useHookAtTopLevel`, `useExhaustiveDependencies`).
- **Vue, Svelte, Astro**: ESLint surface with the framework's plugin and parser; Prettier
  formats; the type check uses the framework's checker.
- **PandaCSS**: set `strictTokens: true` and keep the type-check gate; a raw value is then a
  type error. Generated `styled-system/` output is not linted or formatted.

### Migration

- From ESLint or Prettier to Biome: `biome migrate eslint --write` and
  `biome migrate prettier --write`, review the result, then remove the old tools from that
  surface. Do not remove them before the Biome gate passes.
- From `.eslintrc*` to flat config: required before ESLint 10.
- After a Biome upgrade: `biome migrate --write`, then read the diff.
- Do not use unsafe fixes (`biome check --write --unsafe`) across a code base in one change;
  apply them in reviewable steps.

### Functional Programming Patterns

JavaScript/TypeScript has **strong functional support**. Enforce these patterns:

1. **Immutability**:
   ```typescript
   // Good: const by default, new values instead of mutation
   const user = { name: 'Alice', age: 30 };
   const updated = { ...user, age: 31 };
   const doubled = numbers.map((n) => n * 2);

   // Avoid: mutation
   user.age = 31;
   numbers.push(4);
   ```

2. **Pure Functions**:
   ```typescript
   // Good: pure function
   const calculateTotal = (items: readonly Item[]): number =>
     items.reduce((sum, item) => sum + item.price, 0);

   // Avoid: side effects in computation
   let total = 0;
   const addToTotal = (items: Item[]): void => {
     items.forEach((item) => {
       total += item.price;
     });
   };
   ```

3. **Function Composition and Higher-Order Functions**:
   ```typescript
   const pipe =
     <T>(...fns: ReadonlyArray<(arg: T) => T>) =>
     (value: T): T =>
       fns.reduce((acc, fn) => fn(acc), value);

   const processData = pipe(normalize, validate, transform);

   const multiply = (factor: number) => (value: number) => value * factor;
   const double = multiply(2);
   ```

4. **Type-Safe Functional Patterns**:
   ```typescript
   type Result<T, E> = { tag: 'Ok'; value: T } | { tag: 'Err'; error: E };

   // Exhaustive matching: adding a variant is a type error here
   const describe = <T, E>(result: Result<T, E>): string => {
     switch (result.tag) {
       case 'Ok':
         return 'ok';
       case 'Err':
         return 'error';
     }
   };
   ```

5. **Biome Rules for Functional Style**:
   ```json
   {
     "linter": {
       "rules": {
         "complexity": {
           "noForEach": "error",
           "useLiteralKeys": "error"
         },
         "style": {
           "useConst": "error",
           "noParameterAssign": "error"
         },
         "suspicious": {
           "noVar": "error"
         }
       }
     }
   }
   ```

6. **Avoid Imperative Patterns**:
   - Replace `for` loops and `forEach` with `map`, `filter`, `reduce`
   - Prefer functions and composition over class hierarchies
   - Use `readonly` arrays and properties in types
   - For enforced immutability beyond these rules, use `eslint-plugin-functional` on an
     ESLint surface

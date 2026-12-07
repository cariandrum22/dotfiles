# PandaCSS (`pandacss` component)

Set up or harden PandaCSS for a React/TypeScript frontend, especially a React
Router 7 + Vite app, and add the check-only `pandacss-practices` gate.

The component enforces these practices:

- `styled-system/` is generated output, never hand-written code.
- Values come from tokens: `strictTokens: true` turns a raw value into a type
  error.
- Reusable visuals live in recipes, slot recipes, and `styled-system/jsx`
  components; route-level `css()` stays static and local to page layout.
- CSS cascade layers are explicit, and the stylesheet is loaded the way the
  router mode expects.
- No inline styles, raw colors, or stray CSS variables in application code.

Component `pandacss` of `/setup-typescript-quality`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. Package-manager
detection, hook wiring, and CI follow [gates.md](gates.md).

## Prerequisites

- The surface has a `package.json` and is a React, React Router, Vite, or
  Storybook frontend.
- The surface has the `typecheck` gate ([typecheck.md](typecheck.md)).
  `strictTokens` violations are TypeScript errors; `panda` itself exits 0 on
  them. Without a type check nothing reports them.
- `node` is available where hooks run. For Nix Flake projects, verify
  `pkgs.nodejs` is listed in `devShells.default.packages` or an equivalent
  dev-shell package list, and add it if it is missing. The practice checker
  runs with `node scripts/check-pandacss-practices.mjs`, so the hook must not
  depend on an unpinned host Node installation.

## Version facts

Checked against Panda 2.6 (`@pandacss/dev`, `@pandacss/vite`):

- Presets are explicit. A config without `presets` has no tokens and no
  utilities, so `strictTokens` has nothing to enforce.
- Vite projects integrate through the `@pandacss/vite` plugin (Vite 6 or
  newer). It generates `styled-system/` and injects the CSS.
- `panda init` installs the preset packages. Do NOT run it; write the config
  by hand so that package installation stays with the user.
- A project on Panda 1.x integrates through the PostCSS plugin. Keep that
  integration. Upgrading the major version is a separate change; report it
  and ask.

## Steps

### 1. Identify the app mode

Detect the frontend shape before editing:

| Evidence | Mode | Styling integration |
|---|---|---|
| `vite.config.*`, `createBrowserRouter`, `RouterProvider` | React Router Data/SPA mode on Vite | Import one root CSS file from the client entry (`src/main.tsx`, `src/entry.client.tsx`, etc.) |
| `react-router.config.*`, `@react-router/dev`, route modules with `links` exports | React Router Framework mode | Expose CSS through route/root `links` using Vite `?url` imports |
| Storybook config under `.storybook/` | Component catalog | Include Storybook stories in Panda extraction when stories call Panda APIs |

Do not convert the routing mode. Only adapt PandaCSS to the mode that exists.

### 2. Check the dependencies

Required dev dependencies:

- `@pandacss/dev`
- `@pandacss/preset-base` and `@pandacss/preset-panda`
- `@pandacss/vite` for a Vite-based surface

Optional, only if the project already uses or wants them:
`@park-ui/panda-preset`, `@ark-ui/react`.

Tell the user to add the missing ones with the command for the detected
package manager from [gates.md](gates.md). Do NOT run it yourself.

### 3. Add or normalize the Panda config

If `panda.config.ts` does not exist, create it from the baseline below.

If `panda.config.ts` already exists, inspect it, report the proposed config
delta, and ask the user before changing it. Merge only missing compatible
settings. Preserve existing tokens, presets, `conditions`, include/exclude
patterns, `globalCss`, output paths, and project-specific extraction behavior
unless the user approves changing them.

Required baseline:

```ts
import { defineConfig } from '@pandacss/dev';

const isStorybook = process.env['STORYBOOK'] === 'true';

export default defineConfig({
  presets: ['@pandacss/preset-base', '@pandacss/preset-panda'],
  strictTokens: true,
  preflight: true,
  include: ['./src/**/*.{ts,tsx}', ...(isStorybook ? ['./.storybook/**/*.{ts,tsx}'] : [])],
  exclude: [],
  outdir: 'styled-system',
  jsxFramework: 'react',
});
```

Adjust rather than blindly overwrite:

- Keep `strictTokens: true` unless the migration is explicitly staged and the user accepts temporary looseness.
- Set `preflight` deliberately. Prefer `true` for new Panda-first apps; preserve an existing reset only when changing it would be a larger visual migration.
- Keep `include` aligned with every route, component, and Storybook file that calls Panda APIs. A React Router Framework mode app keeps its sources under `app/`, not `src/`.
- Use `conditions` for theme/data-state selectors that repeat across components.
- Keep `globalCss` minimal: `html`, `body`, `#root`, color mode, font smoothing, and unavoidable browser defaults only.
- Add `staticCss` for recipe variants that are chosen at runtime and cannot be seen by Panda extraction.
- Keep generated output in one place, normally `styled-system/`.

For a Vite-based surface, add the plugin to `vite.config.*` before the React
plugin. If the file exists, report the delta and ask first:

```ts
import pandacss from '@pandacss/vite';

// plugins: [pandacss(), react()]
```

### 4. Add CSS entry and cascade layers

Use exactly one root stylesheet for Panda layers.

For Vite SPA/Data mode:

1. If the root CSS file does not exist, create one such as `src/index.css`.
2. If the root CSS file already exists, inspect it, report the proposed Panda
   layer addition, and ask the user before changing it.
3. Import it once from the app entry. If the app entry already exists, inspect
   it and ask the user before adding or changing imports.
4. Keep Panda layer order explicit:

```css
@layer reset, base, tokens, recipes, utilities;
```

Add a third-party layer only when needed, between `reset` and `base`. Panda's
own relative order must remain:

```text
reset -> base -> tokens -> recipes -> utilities
```

For React Router Framework mode:

1. Import CSS URLs with Vite `?url`.
2. Return them from `links` in the root or route module.

```tsx
import appStylesHref from './app.css?url';

export const links = () => [{ rel: 'stylesheet', href: appStylesHref }];
```

Do not inject stylesheets imperatively in React components or loaders.

### 5. Make the generated system importable

Add `styled-system` to the `include` of `tsconfig.json`, so that the type
checker and the editor see the generated files. Importing by relative path
(`../styled-system/css`) needs nothing else.

If the project imports by bare path (`styled-system/css`), add a `paths` entry
and a matching Vite alias. Preserve existing aliases and path configuration.

```json
{
  "compilerOptions": {
    "paths": {
      "styled-system/*": ["./styled-system/*"]
    }
  },
  "include": ["src", "styled-system", "panda.config.ts"]
}
```

Do not add `baseUrl`. It is deprecated in TypeScript 6.0 and removed in 7.0;
`paths` entries are resolved relative to the `tsconfig.json`.

### 6. Add scripts

Add scripts without overwriting existing names:

```json
{
  "scripts": {
    "prepare": "panda codegen",
    "panda:codegen": "panda codegen",
    "panda:practices": "node scripts/check-pandacss-practices.mjs"
  }
}
```

Decide how `styled-system/` is kept, and report the decision:

- Ignored (recommended): add `styled-system/` to `.gitignore`. The `prepare`
  script regenerates it after every install, so the `typecheck` gate, tests,
  and builds find it locally and in CI. If a `prepare` script already exists,
  ask before chaining `panda codegen` into it. A step that type-checks without
  a preceding install must run `<pm-run> panda:codegen` first.
- Committed: omit `prepare`, and have CI run `panda codegen --check`, which
  fails when the committed output is missing or stale.

### 7. Add practice enforcement

Copy [panda-practices-check.mjs.template](../assets/pandacss/panda-practices-check.mjs.template) to:

```text
scripts/check-pandacss-practices.mjs
```

Then wire the hook as described in [gates.md](gates.md) section 3. The hook
calls `node` directly because the checker has no dependencies:

- Nix git-hooks.nix: [hooks.nix.template](../assets/pandacss/hooks.nix.template)
- Pre-commit local hooks: [pre-commit-hooks.yaml.template](../assets/pandacss/pre-commit-hooks.yaml.template)

The check is intentionally narrow and check-only. It fails on:

- Missing `panda.config.*`
- Missing `strictTokens: true`
- Missing `jsxFramework: 'react'`
- Missing explicit `include` globs
- Missing `panda:codegen` script or `@pandacss/dev` dependency
- No source file found under the source roots, or a root named in
  `PANDACSS_CHECK_ROOTS` that does not exist
- Inline `style=` in JSX/TSX
- Raw hex/RGB/HSL colors outside token/theme files
- `var(--...)` references outside token/theme/global style files or explicitly allowlisted runtime-var files

If a project legitimately needs measured runtime layout, prefer setting a CSS variable on a wrapper and consuming it
from a Panda recipe or slot recipe. If that is still too strict, add a small project-specific allowlist to the script
instead of weakening the whole policy. For narrow one-off runtime variables, add an inline
`pandacss-allow-runtime-var` comment with a short rationale.

The checker accepts comma-separated env overrides for narrow project differences:

- `PANDACSS_CHECK_ROOTS`
- `PANDACSS_CHECK_TOKEN_PATHS`
- `PANDACSS_CHECK_RUNTIME_VAR_PATHS`
- `PANDACSS_CHECK_IGNORE_PATHS`

The default source roots are `src`, `.storybook`, `app`, `routes`, and
`components`. If the surface keeps its sources elsewhere, set
`PANDACSS_CHECK_ROOTS` in the `panda:practices` script and in the hook entry.

### 8. Use Panda idioms in code changes

Apply these implementation rules during migration:

- Put reusable component visuals in `cva`, `sva`, or `styled-system/jsx` components.
- Use `sva` for multi-part components such as Sidebar, Page, Field, Table, DataList, and ToggleSwitch.
- Use `cva` for single-slot components such as Button, Text, Heading, Input, Textarea, Card, and Message.
- Reserve `css()` and layout patterns such as `flex`, `grid`, `hstack`, and `vstack` for route-local layout.
- Prefer semantic tokens (`fg`, `fg.muted`, `bg.panel`, `border`, `primary`) over palette tokens.
- Use bracket escape values only for intentional one-offs, and prefer to move repeated values into tokens.
- Do not use React Router loaders/actions for styling side effects; derive visual state in components from loader data,
  navigation state, action results, data attributes, or recipe variants.
- Keep Storybook using the same root CSS and color-mode attributes as the app.

### 9. Validate

Run these in order with the detected package manager:

1. `<pm-run> panda:codegen`
2. `node_modules/.bin/panda doctor`. Its summary must show a non-zero number
   of token categories and utilities; zero means the presets are missing.
3. `<pm-run> panda:practices`, with the gate proof in [gates.md](gates.md)
   section 5.
4. `<pm-run> typecheck`. For the gate proof, put a raw value such as
   `color: '#ff0000'` in a `css()` call and confirm that the type check fails.
5. The project's own test, build, and Storybook build scripts, if
   `package.json` defines them. Read the script names from `package.json`; do
   not assume names.

For UI migrations, also inspect Storybook or run visual regression tests when available.

## Important Notes

- Do not rely on Panda extraction for runtime-constructed token names, class names, or variant values. Use recipe variants,
  data attributes, CSS variables, or `staticCss`.
- Do not add large global CSS files to compensate for missing recipes. Global CSS is the exception path.
- Do not remove existing CSS frameworks in the same change unless the user explicitly asked for a full migration.
- Do not suppress the practice checker with broad path exclusions. Prefer fixing components or adding narrow allowlist
  comments/paths with a short rationale.

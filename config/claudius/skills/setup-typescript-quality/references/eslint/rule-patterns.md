# Rule Patterns

Use these patterns when normalizing typed ESLint across monorepo surfaces.
Every pattern extends the baseline config in [../eslint.md](../eslint.md)
step 4.

## Vue Web App

Add:

- `eslint-plugin-vue` with `vue-eslint-parser`, and `**/*.vue` in a `files`
  pattern, so that single-file components are linted at all
- `eslint-plugin-security` when the app handles URLs, tokens, or untrusted
  input
- `eslint-plugin-functional` only with narrow overrides
- `eslint-config-prettier` last, because the Vue presets contain formatting
  rules and the surface is formatted by Prettier

Typical overrides:

- turn off some immutability rules in `**/*.vue`
- relax strict unsafe rules in tests and stories
- apply `tseslint.configs.disableTypeChecked` to Node-only scripts that are in
  no `tsconfig`

The `typecheck` script of a Vue surface uses `vue-tsc`, not plain `tsc`.

## Browser Add-on

Add:

- `eslint-plugin-security`
- `eslint-plugin-functional` when state mutation needs tight control
- explicit browser or extension-runtime globals per directory (the `globals`
  package), instead of turning off `no-undef`

Typical overrides:

- allow conditional or expression statements where browser APIs require them
- keep immutability rules strict in production code
- relax rules only for tests or generated files

## Plain TS Package

Do not introduce ESLint just to mirror the app surfaces. Use the `biome` and
`typecheck` components unless the package needs type-aware or plugin rules.

## Root Hook and CI Pattern

Name root hooks after the surface and delegate to its package scripts:

- `web-lint`
- `addon-lint`

Use CI step names with a path qualifier, such as:

- `Install web dependencies (apps/web)`
- `Lint web (apps/web)`

Avoid hook or step names that expose a tool choice when the owned thing is the
surface.

# Surface Selection

Decide per surface whether JS/TS linting belongs to typed ESLint or to Biome.
A surface has exactly one linter.

## Use Typed ESLint

Typed ESLint owns a surface that needs one or more of:

- Vue, Svelte, or Astro files. Biome's support for them is experimental.
- Type-aware lint rules, such as unawaited promises, unsafe `any` flows, or
  unnecessary conditions. Biome has no stable equivalent.
- `eslint-plugin-security` on code that handles untrusted input, file system
  paths, or child processes.
- `eslint-plugin-functional` for enforced immutability.
- A custom parser or processor, such as `vue-eslint-parser` or GraphQL
  document linting.
- Browser-extension or mixed browser and Node runtime boundaries that need
  per-directory globals and rules.

An existing ESLint setup is not a criterion by itself. If the surface meets
none of the points above, report that it can move to Biome and let the user
decide.

## Use Biome

Biome owns a surface that is:

- plain TypeScript or JavaScript, with or without JSX
- not using a parser-dependent framework
- not relying on type-aware, security, or functional lint plugins
- mainly looking for formatting, unused code, import order, and baseline
  correctness rules

## Mixed Repositories

One repository may use both, on different surfaces:

- typed ESLint on `apps/web` (Vue)
- typed ESLint on `apps/addon` (browser extension)
- Biome on plain shared packages

Do not force uniformity when it removes useful checks. Do not run both linters
on one surface.

The formatter is a separate decision. Biome formats every surface whose files
it fully supports, including ESLint surfaces written in plain TypeScript. A
surface with Vue, Svelte, or Astro files is formatted by Prettier.

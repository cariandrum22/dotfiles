# Type Checking (`typecheck` component)

Add the `typecheck` gate: a package script that type-checks the whole surface,
and the `tsc-noEmit` hook that runs it. Type checking is separate from
linting; neither Biome nor ESLint replaces it.

Component `typecheck` of `/setup-typescript-quality`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. Package-manager
detection, hook wiring, and CI follow [gates.md](gates.md).

## Prerequisites

- The surface has a `tsconfig.json`. If not, tell the user to create one first.
  Do NOT generate `tsconfig.json`; module, JSX, and path settings are
  project-specific.
- `typescript` is a `devDependency` of the surface, pinned to an exact version.
  TypeScript minor releases change type-checking behavior. Do not provide `tsc`
  from the dev shell instead (for example `pkgs.typescript`): the gate, the
  editor, and typed ESLint must all use the version in the lockfile.
- If the `eslint` component is used on the same surface, the TypeScript version
  must be inside the `typescript` peer range of `typescript-eslint`
  (`npm view typescript-eslint peerDependencies`). Do not upgrade TypeScript
  past that range.

## Steps

### 1. Choose the command

Read the root `tsconfig.json` of the surface and `package.json`, then take the
first row that matches:

| Evidence | `typecheck` script |
|---|---|
| The surface uses its own type checker (`vue-tsc`, `astro check`, or similar is already a dependency) | That checker. Keep the project's existing command; do not replace it with plain `tsc`. |
| The root `tsconfig.json` has a `references` array | `tsc -b --noEmit` |
| Otherwise | `tsc --noEmit` |

The second row is a correctness requirement, not an optimization. With a
solution-style `tsconfig.json` (`"files": []` plus `references`, the layout
Vite templates generate), `tsc --noEmit` checks nothing and exits 0. Only build
mode (`-b`) follows the references.

Notes for `tsc -b --noEmit`:

- Projects with `composite` or `incremental` write `*.tsbuildinfo` files.
  Make sure `.gitignore` covers `*.tsbuildinfo`. A stale build-info file does
  not hide errors: unresolved errors are reported again on the next run.
- If the installed TypeScript rejects `-b` together with `--noEmit`, report it
  and ask. Do NOT fall back to `tsc --noEmit`.

### 2. Check the `tsconfig.json` baseline

Resolve the effective options (`tsc --showConfig`, which follows `extends`;
run it per referenced project when there are references). Compare with the
table. Report every discrepancy; do NOT modify `tsconfig.json` without the
user's approval.

Required. A discrepancy weakens the gate:

| Option | Value | Why |
|---|---|---|
| `strict` | `true`, set explicitly | The default depends on the TypeScript version (on since 6.0, off before) |
| `noUncheckedIndexedAccess` | `true` | Index access returns `T \| undefined` |
| `exactOptionalPropertyTypes` | `true` | A missing property is not the same as `undefined` |
| `noImplicitOverride` | `true` | Overrides are marked with `override` |
| `noFallthroughCasesInSwitch` | `true` | No silent fallthrough |
| `noImplicitReturns` | `true` | Every code path returns |
| `noCheck` | absent or `false` | `noCheck: true` disables type checking; the gate would pass on any code |
| `forceConsistentCasingInFileNames` | absent or `true` | Must not be turned off |
| `baseUrl` | absent | Deprecated in TypeScript 6.0 (error TS5101) and removed in 7.0 (error TS5102); write `paths` entries relative to the `tsconfig.json` |

Recommended. Report when missing, and adopt when the project's module setup
allows it:

| Option | Value | Why |
|---|---|---|
| `verbatimModuleSyntax` | `true` | Imports and exports are emitted as written; type-only imports must say `type`. It is an error for sources that are compiled to CommonJS but written with `import`/`export`. |
| `isolatedModules` | `true` | Every file can be transpiled alone, as bundlers do |
| `noUncheckedSideEffectImports` | `true` | `import './missing'` is an error |
| `noPropertyAccessFromIndexSignature` | `true` | Index-signature keys use bracket access |
| `moduleDetection` | `"force"` | Every file is a module |
| `erasableSyntaxOnly` | `true` | Only when a runtime executes the `.ts` files directly |
| `skipLibCheck` | `true` | Faster; skips errors inside dependencies' `.d.ts` files |

Do not enable `noUnusedLocals` or `noUnusedParameters` for the gate. Unused
code belongs to the linter (see the owner table in the skill's
`instructions.md`).

### 3. Check what the command covers

A project that compiles is not proof that every file was checked.

- List the files the command checks: `tsc --noEmit --listFilesOnly`, or
  `tsc -b --noEmit --listFiles` in build mode (`--listFilesOnly` is not allowed
  with `-b`). Ignore `node_modules` in the output.
- Compare with the tracked sources
  (`git ls-files '*.ts' '*.tsx' '*.mts' '*.cts'`).
- Report tracked files that are in no project: typically tests, scripts,
  Storybook files, and tool configs such as `vite.config.ts`. Ask whether to
  add them to an `include`, or to a separate `tsconfig` that the root
  references. Do not exclude them silently.

An `include` that matches no file is already an error (TS18003), so it cannot
pass. A partial `include` can, which is why this step exists.

### 4. Add the script

Add the script when `typecheck` is absent:

```json
{
  "scripts": {
    "typecheck": "tsc --noEmit"
  }
}
```

Use the command chosen in step 1. Rules:

- Never pass file names to `tsc`. With file arguments `tsc` does not load
  `tsconfig.json` (error TS5112 on current versions), so a per-file or
  staged-files type check is not the project's type check.
- Do not add `--skipLibCheck`, `--noCheck`, or any option that differs from
  `tsconfig.json`. The gate must check what the editor checks.
- If a `typecheck` script already exists, keep it when it is at least as
  strong (for example `vue-tsc`, or `tsc -b`). If it is weaker (plain
  `tsc --noEmit` on a `tsconfig.json` with `references`, or `|| true`), report
  it and ask.

### 5. Add the hook

Wire the hook as described in [gates.md](gates.md) section 3:

- Nix git-hooks.nix: [hooks.nix.template](../assets/typecheck/hooks.nix.template)
- pre-commit: [pre-commit-hooks.yaml.template](../assets/typecheck/pre-commit-hooks.yaml.template)

Hook added:

- **tsc-noEmit**: runs `<pm-run> typecheck` on the whole surface. The id is
  kept for compatibility; the command is whatever step 1 chose.

The type check cannot be limited to staged files. If it is too slow for
`pre-commit` on a large code base, move the hook to the `pre-push` stage
(`mkHookWithStages`, or `stages: [pre-push]`). Do not remove it, and keep it in
CI.

### 6. Validate

Run `<pm-run> typecheck` and do the gate proof in [gates.md](gates.md)
section 5 (a deliberate type error must fail the script). If the project has
type errors, list them for the user. Do NOT suppress errors with
`// @ts-ignore`, `// @ts-nocheck`, `any`, or by narrowing `include`.

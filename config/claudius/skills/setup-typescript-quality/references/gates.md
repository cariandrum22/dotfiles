# Shared Conventions: Package Manager, Gate Scripts, Hooks, CI

Every component of `/setup-typescript-quality` follows the conventions in this
file. The component references name their scripts and hook ids and point here
for how to wire them. The Existing Configuration Policy in the skill's
`instructions.md` applies to every step below.

## 1. Detect the package manager

Detect it once per surface (the directory that holds the `package.json`), in
this order. Never switch package managers and never run an install command
yourself; tell the user which command to run.

1. The `packageManager` field of `package.json` (for example `pnpm@10.x`).
2. The lockfile next to `package.json`, or at the workspace root in a monorepo.
3. If neither exists, or two different lockfiles exist, stop and ask.

| Lockfile | Manager | `<pm-run>` | Frozen install (CI) | Add an exact dev dependency |
|---|---|---|---|---|
| `package-lock.json`, `npm-shrinkwrap.json` | npm | `npm run` | `npm ci` | `npm install --save-dev --save-exact <pkg>` |
| `pnpm-lock.yaml` | pnpm | `pnpm run` | `pnpm install --frozen-lockfile` | `pnpm add --save-dev --save-exact <pkg>` |
| `yarn.lock` | Yarn | `yarn run` | `yarn install --immutable` | `yarn add --dev --exact <pkg>` |
| `bun.lock`, `bun.lockb` | Bun | `bun run` | `bun install --frozen-lockfile` | `bun add --dev --exact <pkg>` |

Yarn 1 (no `.yarnrc.yml`, lockfile header `# yarn lockfile v1`) uses
`yarn install --frozen-lockfile` instead of `--immutable`.

Wherever a reference or a template says `<pm-run>` or `__PM_RUN__`, substitute
the value from this table. Do not copy an example that names another manager.

## 2. Package scripts are the gates

Each gate is one `package.json` script. Developers, hooks, and CI all run that
script, so the three can never check different things or use different tool
versions. Package scripts resolve binaries from `node_modules/.bin` first, so
the version in the lockfile is the version that runs.

| Script | Owner component | Kind |
|---|---|---|
| `typecheck` | `typecheck` | gate |
| `lint` | `biome` or `eslint` (one per surface) | gate |
| `format:check` | `biome` or `eslint` | gate |
| `lint:css` | `stylelint` | gate |
| `panda:practices` | `pandacss` | gate |
| `lint:fix`, `format`, `lint:css:fix`, `panda:codegen` | their component | developer command, never run by a hook or CI gate |

Rules for every gate script:

- Check-only. A gate never writes files. Fixers (`biome check --write`,
  `eslint --fix`, `stylelint --fix`, `prettier --write`) are run by the
  developer.
- Fail closed. Do not add flags that turn "nothing was checked" into success:
  `--no-errors-on-unmatched` (Biome), `--no-error-on-unmatched-pattern` and
  `--pass-on-no-patterns` (ESLint), `--allow-empty-input` (stylelint),
  `--noCheck` (tsc). Do not append `|| true`.
- Warnings fail. Use the flag each component reference gives
  (`--error-on-warnings`, `--max-warnings 0`, `--max-warnings=0`).
- No result caches in a gate (`eslint --cache`, `stylelint --cache`). A
  type-aware result for one file depends on other files, and the cache does
  not know that.
- If a script with the same name already exists and does something else, do
  not overwrite it. Report the difference and ask.

## 3. Wire the hooks

Hooks run the gate scripts. They do not call the tools directly.

Detect the backend:

- `flake.nix` with `git-hooks.nix` (a `pre-commit-check` binding and the
  `mkHook` helper): use the component's `hooks.nix.template`. If `flake.nix`
  exists without that wiring, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.
- `.pre-commit-config.yaml` committed as a regular file: use the component's
  `pre-commit-hooks.yaml.template`.
- Neither: do not invent a hook backend. Add the scripts, report that no hook
  was wired, and name the two options above.

For both backends:

- Replace `__PM_RUN__` with `<pm-run>`.
- Add a hook only if no hook with that id exists.
- The hook always runs and takes no file names (`mkHook` sets
  `pass_filenames = false`; the pre-commit templates set
  `pass_filenames: false` and `always_run: true`). A type or lint result can
  change when a config file, a lockfile, or another source file changes, so
  filtering by staged file type would skip real failures.
- The dev shell must provide `node` and the package manager. Dependencies must
  be installed, otherwise the hook fails with "command not found". That is the
  intended result; do not work around it.
- Because the hooks need `node_modules`, they cannot pass inside the Nix build
  sandbox. Run them through `pre-commit run --all-files` in the dev shell (CI
  included), not through `nix flake check`.

For a surface that is not the repository root, wrap the command and name the
hook after the surface, not the tool:

```nix
web-lint = mkHook "web-lint" "bash -c 'cd apps/web && <pm-run> lint && <pm-run> typecheck'";
```

## 4. CI

CI must run the same gate scripts after a frozen install.

- If CI already runs the repository hooks (`pre-commit run --all-files`), add
  only the frozen install command from the table above before that step. Do
  not add a second copy of the checks.
- Otherwise add plain `run:` steps that call the gate scripts, for example
  `<pm-run> lint`. Do not add third-party actions for this.
- Never run a fixer in CI and never commit from CI.
- Keep existing triggers, job names, and dependency setup. Workflow structure,
  action pinning, and required checks belong to `/setup-github-guardrails`.

## 5. Check that a gate is not vacuous

After wiring a gate, prove that it can fail. For each new gate:

1. Run the script and read the summary line. It must report the surface's real
   source files, not zero files and not only config files.
2. Introduce one deliberate violation in a source file, run the script, confirm
   a non-zero exit code, and revert the violation.

Report the result of both steps. Do not report a gate as working on the exit
code of a clean run alone.

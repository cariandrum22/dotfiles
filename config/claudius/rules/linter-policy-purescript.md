## Linter and Formatter Configuration Policy - PureScript

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-purescript-lint` skill; this file states what is required and why.

PureScript has no separate linter. The warnings of the `purs` compiler are the lint surface,
so this policy treats every project warning as an error.

### Required Tools

1. **purs** (REQUIRED - Compiler and Linter)
   - Type checker and the only source of lint diagnostics
   - Invoked through Spago, not directly
   - Install: `npm install --save-dev --save-exact purescript@<version>`

2. **spago** (REQUIRED - Build Tool, `spago.yaml`)
   - Package manager and build tool; promotes warnings to errors and checks the dependency list
   - Run: `spago build`, `spago test`
   - Install: `npm install --save-dev --save-exact spago@<version>` (1.x)
   - Check `spago --version` before relying on the commands below. Versions 0.21 and older
     are the legacy Haskell implementation that reads `spago.dhall`; some package sources
     still ship it under the name `spago`. See "Legacy `spago.dhall` Projects".

3. **purs-tidy** (REQUIRED - Formatter)
   - Check: `./scripts/purs-tidy-check.sh` from `/setup-purescript-lint`. It lists the
     `*.purs` files with git and passes them to `purs-tidy check`. A bare
     `purs-tidy check '<glob>'` exits 0 when the glob matches no file, so it is not a gate.
   - Format: `purs-tidy format-in-place 'src/**/*.purs' 'test/**/*.purs'` (adjust the globs
     to the layout; never include `.spago/` or `output/`)
   - Install: `npm install --save-dev --save-exact purs-tidy@<version>`

4. **purescript-language-server** (REQUIRED - Language Server)
   - Editor diagnostics, imports and formatting through `purs ide`
   - Install: `npm install --save-dev --save-exact purescript-language-server@<version>`

`psa` (`purescript-psa`) is NOT part of the toolchain for `spago.yaml` projects. Spago 1.x
reports, censors and promotes warnings itself. `psa` is required only for legacy
`spago.dhall` projects.

Pin the versions of all four tools (Nix dev shell, or exact `devDependencies` with a
committed `package-lock.json`) and use the same versions in CI. Never install them globally
(`npm install -g`) or without a version.

### Warning Policy

1. **Project warnings are errors**, in `src` and in `test`.
2. **No project warning code is censored by default.** `censorProjectWarnings` and
   `censorTestWarnings` stay absent. A code may be censored only with a documented reason,
   one code at a time; never use `all`.
3. **Dependencies are checked.** `pedanticPackages` fails the build when the `dependencies`
   list has unused entries or relies on transitive packages.
4. **Library warnings are not the project's to fix.** Strict mode promotes only project
   sources, so dependency warnings never fail the build.
5. **Fix the code.** Add the missing type signature, make the import explicit, remove the
   unused name. Dropping strict mode or adding a censor entry to make a gate pass is a
   policy violation.

### Spago Configuration

Persist the policy in `spago.yaml` so that every `spago build` and `spago test` applies it:

```yaml
package:
  name: my-project
  dependencies:
    - console
    - effect
    - prelude
  build:
    strict: true
    pedanticPackages: true
  test:
    main: Test.Main
    dependencies: []
    strict: true
    pedanticPackages: true
workspace:
  packageSet:
    registry: 85.5.0
  extraPackages: {}
```

- `package.build.strict` covers `src` only. Test sources need `package.test.strict`; set both.
- Spago rejects unknown keys in this file, so a misspelled option fails loudly.
- Commit `spago.lock`.
- In a multi-package workspace, set the `build` and `test` keys in every package.

### The Gate Must Compile From a Clean Output Directory

`purs` reports warnings only for the modules it compiles in that run. A module that was
already compiled into `output/` is skipped, and its warnings are not reported again. This
holds even when the earlier run failed in strict mode: the second `spago build` succeeds.

Therefore:

- A strict check that reuses `output/` proves nothing. Hooks and CI MUST build into an empty
  output directory:

  ```bash
  out="$(mktemp -d)"
  trap 'rm -rf "$out"' EXIT
  spago build --strict --pedantic-packages --output "$out"
  ```

- `--strict` on the command line covers both `src` and `test` sources. It is passed in
  addition to the persisted configuration so that the gate does not depend on it.
- CI MUST NOT restore a cached `output/` directory for the strict build. Caching downloaded
  packages (`.spago/`) is fine.
- A passing local `spago build` is not evidence that the code is warning-free.

### Purs-tidy Configuration

Create `.tidyrc.json` in the repository root:

```json
{
  "importSort": "ide",
  "importWrap": "source",
  "indent": 2,
  "operatorsFile": null,
  "ribbon": 1,
  "typeArrowPlacement": "first",
  "unicode": "never",
  "width": 100
}
```

- `importSort: "ide"` makes the formatter own import order, which is the import-sorting
  requirement of `linter-policy-common.md`. It matches the order the language server uses
  when it inserts imports.
- When `.tidyrc.json` exists, `purs-tidy` prefers it over command-line formatting options. Do
  not add formatting flags to hook or CI commands.
- If the project defines custom operators, generate an operator table with
  `spago sources | xargs purs-tidy generate-operators > .tidyoperators` and point
  `operatorsFile` at it.

### Hooks and CI Are Check-Only

Hooks and CI report problems; they never rewrite files.

| Purpose | Command | Where |
| --- | --- | --- |
| Format check | `./scripts/purs-tidy-check.sh` | pre-commit hook, CI |
| Strict build | clean-output `spago build --strict --pedantic-packages` (above) | pre-commit hook, CI |
| Tests | `spago test` | CI |
| Format | `purs-tidy format-in-place 'src/**/*.purs' 'test/**/*.purs'` | developer only |

Do NOT run `purs-tidy format-in-place` from a hook or a CI step.

### CI/CD Integration

GitHub Actions, with the toolchain pinned in `package.json` and `package-lock.json`:

```yaml
- name: Check out
  uses: actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1
  with:
    persist-credentials: false

- name: Set up Node.js
  uses: actions/setup-node@8fccf151e3ba8038c300f83b40c8fd1e94f9c5ce # v7.2.0
  with:
    node-version-file: .node-version

- name: Install the pinned toolchain
  run: npm ci

- name: Format check
  run: ./scripts/purs-tidy-check.sh

- name: Strict build
  run: npx spago build --strict --pedantic-packages

- name: Test
  run: npx spago test
```

A fresh checkout has no `output/` directory, so the strict build compiles every module. Keep
it that way: do not add `output/` to a cache step. Keep the strict build before the test
step: `spago test` reuses `output/` and exits 0 for modules that an earlier, failed strict
build already compiled.

### Editor Integration

**VSCode** (`nwolverson.ide-purescript`):

```json
{
  "[purescript]": {
    "editor.defaultFormatter": "nwolverson.ide-purescript",
    "editor.formatOnSave": true
  },
  "purescript.addNpmPath": true,
  "purescript.formatter": "purs-tidy",
  "purescript.buildCommand": "spago build --json-errors"
}
```

- Spago 1.x takes `--json-errors` directly. The extension's default build command passes it
  through `--purs-args`, which is the legacy form.
- Do NOT set `purescript.censorWarnings`. The editor must show what the gate rejects.
- Format on save is a developer action and is allowed; it does not replace the check.

**Neovim**:
- Use `purescript-language-server` through the built-in LSP client with the same settings

### Legacy `spago.dhall` Projects

New projects MUST use `spago.yaml`. Existing `spago.dhall` projects SHOULD migrate
(`spago-legacy migrate` writes a `spago.yaml`). Until they do:

- `spago.dhall` has no strictness settings. A `build`, `strict` or `censor_warnings` field
  is ignored without an error, so do NOT add one.
- Legacy Spago compiles through `psa` when it is on `PATH` and forwards `--purs-args` to it.
  The strict build is:

  ```bash
  out="$(mktemp -d)"
  trap 'rm -rf "$out"' EXIT
  spago build --purs-args "--strict --censor-lib --output $out"
  ```

- `psa` is a wrapper around `purs compile`. It does not read compiler output from standard
  input: `spago build ... | psa` checks nothing and exits successfully.
- `--censor-lib` hides dependency warnings only. Never pass `--censor-warnings`,
  `--censor-src` or a blanket `--censor-codes` list.
- `psa --stash` replays the warnings of modules that are not recompiled, but only those
  recorded by earlier runs that also used `--stash`. It does not replace the clean output
  directory.

### Code Conventions the Compiler Enforces

With the configuration above, these are build errors, not review comments:

1. **Missing type signatures** on top-level declarations (`MissingTypeDeclaration`)
2. **Implicit imports** beyond a single open import such as `Prelude` (`ImplicitImport`)
3. **Unused imports and names** (`UnusedImport`, `UnusedExplicitImport`, `UnusedName`)
4. **Shadowed names** (`ShadowedName`)
5. **Undeclared or unused package dependencies** (`pedanticPackages`)

### Code Conventions for Review

PureScript is a naturally functional language; apply the functional principles of
`linter-policy-common.md` in full.

1. **No partial functions.** Do not use `unsafePartial`, `unsafeCrashWith` or `unsafeCoerce`
   without a comment that states why the case cannot occur.
2. **Newtypes for domain concepts.** Do not pass raw `String` or `Int` values across module
   boundaries when they mean something.
3. **Smart constructors.** Export the type without its constructor and validate on creation.
4. **No boolean blindness.** Use a sum type when the two cases have names.
5. **Effects at the edge.** Keep core logic pure; `Effect` and `Aff` belong in the outer layer.
6. **Explicit export lists** on every module.
7. **Small, cohesive modules.**

The following passes the strict build and `purs-tidy check` with the configuration above:

```purescript
-- | Ages that are known to be valid.
module Demo.Age
  ( Age
  , mkAge
  , toInt
  ) where

import Prelude

import Data.Maybe (Maybe(..))

-- | The constructor is not exported, so every `Age` went through `mkAge`.
newtype Age = Age Int

derive newtype instance Eq Age
derive newtype instance Ord Age

-- | Total: invalid input is `Nothing`, never an exception.
mkAge :: Int -> Maybe Age
mkAge n
  | n >= 0 && n <= 150 = Just (Age n)
  | otherwise = Nothing

toInt :: Age -> Int
toInt (Age n) = n
```

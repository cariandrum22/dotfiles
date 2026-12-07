## Linter and Formatter Configuration Policy - Haskell

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-haskell-lint` skill; this file states what is required and why.

### Required Gates

Every gate is check-only. Formatters and auto-fixers (`ormolu --mode inplace`,
`hlint --refactor`) are run by the developer, never by a hook or a CI job.

| Gate | Command | Required |
| --- | --- | --- |
| Formatting (Ormolu) | `./scripts/haskell-format-check.sh`, which runs `ormolu --mode check` on every tracked Haskell source | always |
| Lint (HLint) | `hlint .` | always |
| Strict build (GHC warnings) | `./scripts/haskell-strict-check.sh`, which builds all local components with `-Werror` | always |

The two scripts come from `/setup-haskell-lint`. `haskell-language-server` is the language
server for editors; no hook or CI job depends on it. Stan, `cabal check`, and `.cabal`
formatters are not part of the baseline; see "Not Part of the Baseline".

### Toolchain Pinning

- Pin GHC, Ormolu, and HLint to exact versions, for developers and CI alike. A new GHC
  release adds warnings to `-Wall` and `-Wcompat`, and the strict build turns them into
  errors; a new Ormolu release can change the style. An unpinned project then fails without
  a code change.
- Nix Flake projects pin through the flake and its lock file. Stack projects pin GHC and the
  dependency set through `snapshot:` in `stack.yaml`. Cabal projects name the compiler with
  `with-compiler:` in `cabal.project` and pin the dependency set with `index-state:` or a
  freeze file.
- Raise a pinned version as its own change and fix the new findings in that change.

### Warning Set

The warning set has exactly one home: the project file. It then applies in the editor, in a
plain build, and in the gate alike.

**Cabal** - `cabal.project`:

```cabal
packages: .

program-options
  ghc-options:
    -Wall
    -Wcompat
    -Widentities
    -Wpartial-fields
    -Wredundant-constraints
    -Wunused-packages
```

**Stack** - `stack.yaml`:

```yaml
ghc-options:
  "$locals": >-
    -Wall
    -Wcompat
    -Widentities
    -Wpartial-fields
    -Wredundant-constraints
    -Wunused-packages
```

Rules for this set:

- **Project file, not the `.cabal` file.** `program-options` and `$locals` reach every
  component of every local package. A `common` stanza in a `.cabal` file reaches only the
  components that import it, and a component that does not import it passes the strict build
  with the default warnings. A `common` stanza may exist in addition; it is not sufficient.
- **Local packages only.** Do NOT use `package *` in `cabal.project` or `$everything` in
  `stack.yaml`. Both apply the flags to dependencies, and `-Werror` then fails on warnings
  in code the project does not own.
- **No `-Werror` in any file.** The set makes GHC warn; the gate adds `-Werror`. Editors and
  plain builds stay usable during work, and a package published with `-Werror` in its
  `.cabal` file breaks for users on a newer GHC.
- **`-Wall` already contains** `-Wincomplete-patterns`, `-Wincomplete-uni-patterns`,
  `-Wincomplete-record-updates`, and the warnings about partial functions such as `head`
  (`-Wx-partial`). Do not list them again.
- **Not in `-Wall`**, and therefore listed: `-Wcompat` (code that a future GHC will
  reject), `-Widentities` (conversions that do nothing), `-Wpartial-fields` (record fields
  that exist only in some constructors), `-Wredundant-constraints`, and `-Wunused-packages`
  (a `build-depends` entry that no module of the component uses).
- `-Wmissing-export-lists` and `-Wmissing-deriving-strategies` are stricter choices for a
  project that wants them. Do NOT use `-Weverything`; it contains warnings that do not
  point at defects, such as `-Wimplicit-prelude` and `-Wmissing-safe-haskell-mode`.
- With Cabal, the project-level flags come after the package's own flags on the GHC command
  line, so `-Wall` in `cabal.project` re-enables a warning that a `.cabal` file turned off
  with `-Wno-...`. A package cannot opt out of the set.
- Accept a single finding with `{-# OPTIONS_GHC -Wno-<warning> #-}` in that module and a
  comment that gives the reason. Do NOT add `-Wno-...` to the project file to make the gate
  pass.

### Strict Build

`./scripts/haskell-strict-check.sh` runs one of:

```text
cabal build all --enable-tests --enable-benchmarks \
  --builddir=dist-newstyle/strict-check \
  --ghc-options=-Werror --ghc-options=-fforce-recomp

stack --work-dir .stack-work-strict build \
  --test --no-run-tests --bench --no-run-benchmarks \
  --ghc-options=-Werror --ghc-options=-fforce-recomp
```

Each part closes a way for the gate to pass without checking:

- **Own build directory and `-fforce-recomp`.** GHC reports warnings only for the modules
  it compiles in the current run, and a change of warning flags does not make it recompile.
  After an ordinary build, `cabal build all --ghc-options=-Werror`,
  `stack build --pedantic`, and `stack build --force-dirty` all exit 0 with warnings in the
  source. `-fforce-recomp` alone is not enough with Cabal: Cabal does not treat it as a
  change and reports "Up to date" when the same flags were used before. Building into a
  directory that only the gate uses, with forced recompilation, closes both.
- **`--enable-tests --enable-benchmarks`, `--test --bench`.** Without them the target `all`
  leaves out test suites and benchmarks, and warnings there pass the gate. Stack gets
  `--no-run-tests --no-run-benchmarks` because this gate builds and does not run.
- **`-Wall` must be in the project file.** With no warning set, `-Werror` only affects
  GHC's default warnings. The script fails when `cabal.project` or `stack.yaml` does not
  name `-Wall`.
- The command-line flags apply to the local packages only, so dependencies are built
  without `-Werror`.

What the gate does not cover: a component with `buildable: False` or behind a Cabal flag
that is off, and, in a module that uses CPP, the branch that is not active for the current
configuration.

### Formatting

- Ormolu is the formatter. It has no style options, so the style cannot differ between
  projects or machines. Do NOT create a formatter configuration; the only file Ormolu reads
  besides the sources is `.ormolu`, which declares operator fixities.
- Ormolu reads `default-extensions` from the `.cabal` file that covers a source file.
- `ormolu --mode check` exits 100 on a formatting difference and with another non-zero
  status when a file does not parse. It takes files, not directories, and it reads standard
  input when it gets no file; the formatting gate therefore lists the files itself and fails
  when there are none.
- The gate covers `*.hs`, `*.hs-boot`, and `*.hsig`. Ormolu does not format literate
  Haskell (`*.lhs`).
- A repository that deliberately formats with Fourmolu, with a committed `fourmolu.yaml`,
  keeps one formatter, not two. Its gate must then also fail on an empty file set:
  `fourmolu --mode check .` exits 0 when it finds no Haskell file.

### HLint

`.hlint.yaml` in the project root:

```yaml
# Hint groups that HLint leaves off by default.
- group: {name: future, enabled: true}
- group: {name: generalise, enabled: true}
- group: {name: generalise-for-conciseness, enabled: true}

# Functions that defeat the type system or purity.
- functions:
    - {name: unsafePerformIO, within: []}
    - {name: unsafeCoerce, within: []}
```

- `hlint .` exits 1 on any hint, on a file that does not parse, and when it finds no Haskell
  file. Do NOT pass `--no-exit-code`, and do NOT use `hlint --git` in a gate: it exits 0
  when there is no Haskell file.
- HLint accepts an unknown group name without a message and enables nothing for it. Take
  group names from `hlint --default` or the HLint data file.
- `within: []` allows a restricted function nowhere. To allow one use, list that module
  there and give the reason in a comment.
- Accept a hint for one module with `- ignore: {name: <hint>, within: <Module>}`. Do NOT
  ignore a hint for the whole project to make the gate pass.

### CI/CD Integration

Run the three gates as plain `run:` steps on the pinned toolchain. If a workflow uses an
action to install GHC, pin the action to a full commit SHA and make it install the pinned
version, not `latest`.

```yaml
- name: Ormolu format check
  run: ./scripts/haskell-format-check.sh

- name: HLint
  run: hlint .

- name: Strict Haskell build
  run: ./scripts/haskell-strict-check.sh
```

The strict build is safe with a restored build cache, because it does not reuse the
default build directory. Locally the three gates run as commit hooks; a project with a long
build may move the strict build to the `pre-push` stage, but not out of CI.

### Not Part of the Baseline

- **Stan.** It analyses `.hie` files and must be built with the same GHC as the project.
  Use it where the project already has it; it is not a required gate.
- **`cabal check`.** It checks whether Hackage would accept the package (license, synopsis,
  version bounds). Run it for packages that are published; it fails on applications that
  are not.
- **`.cabal` formatters** (`cabal-gild`, `cabal-fmt`). Optional.

### Editor Integration

**VSCode** (Haskell extension, which uses `haskell-language-server`):
```json
{
  "haskell.formattingProvider": "ormolu",
  "[haskell]": {
    "editor.formatOnSave": true,
    "editor.defaultFormatter": "haskell.haskell"
  }
}
```

**Neovim**:
- Use `haskell-tools.nvim` with `haskell-language-server`
- Format with Ormolu

Because the warning set lives in the project file, the editor shows the same warnings as
the gate. Format-on-save in the editor is the developer running the formatter; hooks and CI
only check.

### Functional Programming Excellence

Haskell is a **purely functional language**. Enforce these practices:

1. **Purity and Referential Transparency**:
   ```haskell
   -- Good: Pure functions only
   add :: Int -> Int -> Int
   add x y = x + y

   -- Good: Explicit IO type for effects
   readConfig :: FilePath -> IO Config
   readConfig path = do
     content <- readFile path
     pure $ parseConfig content
   ```

2. **Total Functions**:
   ```haskell
   -- Good: Use NonEmpty for safe head
   import Data.List.NonEmpty (NonEmpty(..))

   safeHead :: NonEmpty a -> a
   safeHead (x :| _) = x

   -- Good: Return Maybe for partial operations
   lookup :: Eq a => a -> [(a, b)] -> Maybe b
   ```

3. **Advanced Type System Usage**:
   ```haskell
   -- Good: Newtypes keep identifiers apart
   newtype UserId = UserId Int
   newtype ProductId = ProductId Int

   -- Good: GADTs for type-safe DSLs
   data Expr a where
     Lit :: a -> Expr a
     Add :: Num a => Expr a -> Expr a -> Expr a

   -- Good: Type families
   type family Elem (a :: Type) :: Type
   ```

4. **Explicit Effects**:
   ```haskell
   -- Good: Explicit effect stacks
   type App = ReaderT Config (ExceptT AppError IO)

   -- Good: MTL style for abstraction
   doWork :: (MonadReader Config m, MonadError AppError m, MonadIO m) => m Result
   ```

5. **Property-Based Testing**:
   ```haskell
   -- Good: QuickCheck properties
   prop_reverse :: [Int] -> Bool
   prop_reverse xs = reverse (reverse xs) == xs
   ```

6. **Avoid Common Anti-patterns**:
   - Never use `String` for text (use `Text`)
   - Never use `head`, `tail`, `!!` (use safe variants); `-Wall` reports `head` and `tail`
   - Never use partial record accessors; `-Wpartial-fields` reports them
   - Always handle all pattern matches
   - Prefer `newtype` over type aliases

### Language Edition and Extensions

- Set `default-language: GHC2021` (GHC 9.2 or newer) or `GHC2024` (GHC 9.10 or newer) in
  every component. These editions already enable the common extensions, such as
  `ScopedTypeVariables`, `TypeApplications`, `BangPatterns`, and the `Derive*` family, so
  there is no project-wide extension list to maintain.
- Enable further extensions per module with a `LANGUAGE` pragma, or in `default-extensions`
  when most modules of a component need them (for example `OverloadedStrings`).

### Performance and Strictness

```haskell
-- Good: Use strict data types
data User = User
  { userId   :: !Int
  , userName :: !Text
  } deriving (Eq, Show)

-- Good: Use BangPatterns for strict evaluation
sum' :: [Int] -> Int
sum' = go 0
  where
    go !acc []     = acc
    go !acc (x:xs) = go (acc + x) xs
```

# Base: pinned LLVM tools, formatting and static analysis gates

The always-on part of `/setup-c-lint`. Templates are in `assets/`. The Existing
Configuration Policy in the skill's `instructions.md` applies to every step.

## What it sets up

| File | Purpose |
| --- | --- |
| `.clang-format` | the project style; the gate fails when it is missing |
| `.clang-tidy` | the check set, with every finding an error |
| `scripts/clang-format-check.sh` | `clang-format --dry-run --Werror` over every tracked C and C++ file |
| `scripts/clang-tidy-check.sh` | `clang-tidy` over every tracked source file, with the compilation database |
| hooks | `clang-format-check` (commit), `clang-tidy-check` (push) |

## Steps

### 1. Pin the LLVM major release

`clang-format` output and the `clang-tidy` check list change between LLVM
major releases, so developers and CI must use the same one. Both scripts carry
the pin and fail when the installed tool has another major release.

- Run `clang-format --version` and `clang-tidy --version` in the environment
  the project uses. Propose that major release as `{{LLVM_MAJOR}}` and ask the
  user to confirm it. If the two tools differ, report it and stop.
- Nix Flake projects: use the versioned attribute, for example
  `pkgs.llvmPackages_21.clang-tools`, in `devShells.default.packages`. The
  unversioned `pkgs.clang-tools` moves to a new major release with nixpkgs.
- Non-Nix projects: tell the user which package provides that release. Do NOT
  install it yourself.

Raise the pin as its own change: update the package, the two scripts, reformat,
and fix the new findings together.

### 2. Create `.clang-format`

If `.clang-format` does not exist, create it in the repository root from
[clang-format.template](../assets/clang-format.template): the LLVM style with
a column limit of 100.

If `.clang-format` already exists, inspect it and ask the user before changing
it. Keep the existing style. Report these two cases, because the gate cannot
pass with them:

- an option that the pinned release does not know: `clang-format` rejects the
  whole file and exits 1,
- `DisableFormat: true` in the root file: `clang-format` then accepts every
  file. It is acceptable only in a `.clang-format` inside a vendored directory.

Exclude vendored or generated files with `.clang-format-ignore`, not by
removing them from the script.

### 3. Create `.clang-tidy`

Choose the template by language:

| Project | Template |
| --- | --- |
| C only | [clang-tidy.template](../assets/clang-tidy.template) |
| C++, or C and C++ | [clang-tidy-cpp.template](../assets/clang-tidy-cpp.template) |

Both enable whole groups: `bugprone`, `cert`, `clang-analyzer`,
`clang-diagnostic`, `misc`, `performance`, `portability`, and `readability`.
The C++ template adds `cppcoreguidelines` and `modernize`. Each disabled check
has its reason in the comment at the top of the template.

If `.clang-tidy` already exists, inspect it and ask the user before changing it.
Propose the missing groups and keys; do NOT remove project-specific checks or
options. Keep these three properties:

- `clang-diagnostic-*` is listed. A leading `-*` removes the compiler
  warnings from the report too.
- `HeaderFilterRegex: '.*'` is set. Without it, findings in the project's own
  headers are dropped. Headers of other projects stay out when the build
  includes them as system headers.
- Every disabled check has a stated reason.

A `.clang-tidy` in a subdirectory has no effect on the gate: the script passes
the root file with `--config-file`. If the repository has such files, report
them.

### 4. Create the check scripts

Create both scripts from the templates and make them executable. Replace
`{{LLVM_MAJOR}}` in both and `{{BUILD_DIR}}` (the `build_dir` argument, default
`build`) in the second.

- `scripts/clang-format-check.sh` from
  [clang-format-check.sh.template](../assets/clang-format-check.sh.template)
- `scripts/clang-tidy-check.sh` from
  [clang-tidy-check.sh.template](../assets/clang-tidy-check.sh.template)

If the script already exists, inspect it and ask the user before replacing it.
An earlier version of `scripts/clang-tidy-check.sh` took the staged files and
ran `clang-tidy -p <build_dir> <files>`; see "Migrating" below.

What each script fails on, besides findings:

| Script | Fails when |
| --- | --- |
| both | the tool is missing, or its major release is not the pinned one |
| both | no tracked file matches |
| `clang-format-check.sh` | `.clang-format` is missing from the repository root |
| `clang-format-check.sh` | the root `.clang-format` sets `DisableFormat: true` |
| `clang-tidy-check.sh` | `.clang-tidy` is missing, cannot be parsed, or names an unknown check or option |
| `clang-tidy-check.sh` | `compile_commands.json` is missing from the build directory |
| `clang-tidy-check.sh` | a tracked source file is not in `compile_commands.json` |

Sources that are tracked but never compiled, such as code for another
platform, make the last check fail. Which of them are left out is the user's
decision: list each one in the `exclude` array of the script with a reason. Do
NOT add entries yourself to make the gate pass.

### 5. Make the build write `compile_commands.json`

`clang-tidy` needs the compiler flags of every file. Without the database it
prints "Running without flags" and analyses the file with defaults.

| Build system | How |
| --- | --- |
| CMake | `set(CMAKE_EXPORT_COMPILE_COMMANDS ON)` in the top-level `CMakeLists.txt`, or `-DCMAKE_EXPORT_COMPILE_COMMANDS=ON` when configuring. Makefile and Ninja generators only |
| Meson | written to the build directory by `meson setup` |
| Make and others | wrap a full build with a database generator such as Bear: `bear -- make` |

The database is a build output: add the build directory to `.gitignore`, do
NOT commit the file. It goes stale when a source file is added; the gate then
reports that file as missing from the database.

### 6. Add the hooks

- Path A: add the hooks from [hooks.nix.template](../assets/hooks.nix.template)
  to the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`. They use
  the `mkHook` and `mkHookWithStages` helpers from
  `/setup-local-quality-loop components=git-hooks`.
- Path B: add the hooks from
  [pre-commit-hooks.yaml.template](../assets/pre-commit-hooks.yaml.template) to
  the `repos` list of `.pre-commit-config.yaml`. Create the file if it does not
  exist. Tell the user to run `pre-commit install --hook-type pre-push`.

Do NOT duplicate hooks that already exist.

| Hook id | Stage | Command |
| --- | --- | --- |
| `clang-format-check` | `pre-commit` | `./scripts/clang-format-check.sh` |
| `clang-tidy-check` | `pre-push` | `./scripts/clang-tidy-check.sh` |

`clang-format-check` runs when a C or C++ file, `.clang-format`, or
`.clang-format-ignore` is part of the commit, and always checks all tracked
files. `clang-tidy-check` analyses every translation unit. A C++ file that
includes standard library headers can take several seconds on its own, so this
gate is not a commit hook. For a project where it is too slow even before a
push, leave the hook out and keep the CI step; say so to the user.

## Suppressions

- `// NOLINT(check-name)` and `// NOLINTNEXTLINE(check-name)` with the check
  named and a reason in the comment. Do NOT add a bare `// NOLINT`: it hides
  every check on the line.
- `// clang-format off` and `// clang-format on` only around tables or
  generated blocks whose layout carries meaning.

## Limits of these gates

- A header that no translation unit includes is formatted but never analysed.
- Code inside a preprocessor branch that the configured build does not take is
  not analysed. The gate covers one build configuration.
- The compilation database is trusted. If it was generated from another
  checkout state or with other options, the analysis uses those flags.

## Migrating from the staged-files hooks

Earlier setups ran `clang-format --dry-run --Werror` and
`./scripts/clang-tidy-check.sh` at the `pre-commit` stage on the staged files.
To migrate, present this plan and ask:

1. Replace the `clang-format-check` hook entry with
   `./scripts/clang-format-check.sh` and set `pass_filenames` to false.
2. Replace `scripts/clang-tidy-check.sh` with the current template, move the
   `clang-tidy-check` hook to the `pre-push` stage, and set `pass_filenames` to
   false. The hook ids stay the same.
3. Add `clang-diagnostic-*` and, where the user agrees, `cert-*` (and for C++
   `cppcoreguidelines-*` and `modernize-*`) to `.clang-tidy`.

Tell the user what changes in behavior:

- Both gates check all tracked files, not only the staged ones. A header
  change is therefore analysed in every source that includes it.
- Headers are no longer passed to `clang-tidy` as if they were sources.
- A missing `.clang-format`, a source file outside the database, an invalid
  `.clang-tidy`, and another LLVM major release now fail the gate.
- `clang-tidy` no longer runs on every commit.

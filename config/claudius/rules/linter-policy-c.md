## Linter and Formatter Configuration Policy - C and C++

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-c-lint` skill; this file states what is required and why.

### Required Gates

Every gate is check-only. Formatters and auto-fixers (`clang-format -i`, `clang-tidy --fix`)
are run by the developer, never by a hook or a CI job.

| Gate | Command | Required |
| --- | --- | --- |
| Formatting (clang-format) | `./scripts/clang-format-check.sh`, which runs `clang-format --dry-run --Werror --style=file` on every tracked C and C++ file | always |
| Static analysis (clang-tidy) | `./scripts/clang-tidy-check.sh`, which runs `clang-tidy -p <build_dir> --config-file=.clang-tidy --warnings-as-errors='*'` on every tracked source file | always; before a push and in CI |
| Compiler warnings | a build in a fresh build directory with warnings as errors | always, in CI |
| Sanitizers | the test suite built with AddressSanitizer and UndefinedBehaviorSanitizer | opt-in, with the test job |

The two scripts come from `/setup-c-lint`. The baseline has one static analyzer: `clang-tidy`,
which also runs the Clang static analyzer checks (`clang-analyzer-*`). Do NOT add a second
analyzer by default; add one only for a defect class that the project names. `clangd` is the
language server for editors; no hook or CI job depends on it.

### Tool Pinning

- Pin one LLVM major release for `clang-format` and `clang-tidy`, for developers and CI
  alike. `clang-format` formats the same file differently under different major releases,
  and newer releases add `clang-tidy` checks that the enabled groups pick up.
- Both scripts carry the pinned major release and fail when the installed tool differs.
- Nix Flake projects use a versioned attribute such as `pkgs.llvmPackages_21.clang-tools`.
  The unversioned `pkgs.clang-tools` changes its major release with nixpkgs.
- Raise the pin as its own change: the package, the two scripts, the reformatting, and the
  new findings together.

### Formatting

`.clang-format` in the repository root:

```yaml
# The base style fixes every option that is not listed here.
BasedOnStyle: LLVM
ColumnLimit: 100
```

- The root file is required. Without it `clang-format` falls back to the LLVM style and
  reports drift against a style the project never chose.
- An option that the pinned release does not know makes `clang-format` reject the file and
  exit 1.
- `DisableFormat: true` makes every file pass. It is allowed only in a `.clang-format`
  inside a vendored directory, never in the root file.
- Exclude vendored and generated files with `.clang-format-ignore`.
- `// clang-format off` and `// clang-format on` are for tables and generated blocks whose
  layout carries meaning, not for code the formatter lays out differently than the author
  would.

### Static Analysis

`.clang-tidy` in the repository root, for C++ and for projects that mix C and C++. A C-only
project leaves out the two C++ groups (`cppcoreguidelines-*`, `modernize-*`) and the two
exclusions that belong to them:

```yaml
Checks: >-
  -*,
  bugprone-*,
  cert-*,
  clang-analyzer-*,
  clang-diagnostic-*,
  cppcoreguidelines-*,
  misc-*,
  modernize-*,
  performance-*,
  portability-*,
  readability-*,
  -bugprone-easily-swappable-parameters,
  -cppcoreguidelines-avoid-magic-numbers,
  -misc-no-recursion,
  -modernize-use-trailing-return-type,
  -readability-identifier-length,
  -readability-magic-numbers
WarningsAsErrors: '*'
HeaderFilterRegex: '.*'
FormatStyle: file
```

Rules for this file:

- **Start from whole groups and disable single checks with a reason.** The reasons for the
  six exclusions above are in the template of `/setup-c-lint`. Every further exclusion needs
  one too.
- **`clang-diagnostic-*` must be listed.** A leading `-*` also removes the compiler
  warnings from the report.
- **`WarningsAsErrors: '*'`.** Without it `clang-tidy` prints findings and exits 0. The
  script passes the same value on the command line.
- **`HeaderFilterRegex: '.*'`.** Without it findings in the project's own headers are
  dropped. Third-party headers stay out when the build includes them as system headers.
- **One configuration file.** A `.clang-tidy` in a subdirectory replaces the checks for
  that directory without any message. The script passes the root file with `--config-file`,
  so such a file has no effect on the gate.
- **Suppress one finding by name:** `// NOLINT(check-name)` or
  `// NOLINTNEXTLINE(check-name)`, with the reason in the comment. A bare `// NOLINT` hides
  every check on the line and is not allowed.

### Compilation Database

`clang-tidy` needs the compiler flags of each file from `compile_commands.json`. The build
writes it; it is never committed.

| Build system | How |
| --- | --- |
| CMake | `CMAKE_EXPORT_COMPILE_COMMANDS=ON` (Makefile and Ninja generators) |
| Meson | written by `meson setup` |
| Make and others | a full build under a database generator, for example `bear -- make` |

### Gates That Pass Without Checking

Each of these exits 0 with the plain tools. The scripts fail on all of them.

| What happens with the plain tool | Why it is not a pass |
| --- | --- |
| `clang-format --dry-run --Werror` without a `.clang-format` | the files were compared with the LLVM style |
| `clang-format --dry-run` without `--Werror` | drift is printed as a warning |
| `clang-tidy` without `compile_commands.json` | it prints "Running without flags" and analyses with defaults |
| `clang-tidy` on a source file that is not in the database | the file is in no build and its flags are guessed |
| `clang-tidy` with an unknown key in a discovered `.clang-tidy` | the file is ignored and only the default checks run |
| `clang-tidy` without `WarningsAsErrors` | findings are warnings |
| `run-clang-tidy` with a file filter that matches nothing | zero files are analysed |
| `clang-format` without file arguments | it formats standard input |

Limits that remain: a header that no source includes is not analysed, and code behind a
preprocessor branch that the build does not take is neither compiled nor analysed. The gates
cover one build configuration.

### Compiler Warnings

`-Wall -Wextra -Wpedantic` plus the flags below, each of which adds diagnostics that the
baseline does not report on GCC, on Clang, or on both:

- C and C++: `-Wshadow -Wconversion -Wformat=2 -Wundef -Wimplicit-fallthrough`
- C only: `-Wstrict-prototypes -Wmissing-prototypes`
- C++ only: `-Wnon-virtual-dtor -Wold-style-cast`

Rules:

- **Warnings become errors through the build system's option**, not through `-Werror` in the
  build files: `CMAKE_COMPILE_WARNING_AS_ERROR=ON` (CMake 3.24 or newer), `--werror`
  (Meson). The CI build and the developer's check before a push switch it on.
- **The gate is a build that compiles every file.** A compiler prints warnings only for the
  files it compiles; a second build of an unchanged tree prints nothing and exits 0. CMake
  and Meson compile everything again when the flags change. Plain Make does not: use
  `make -B` or a fresh build directory.
- **Third-party headers are system headers** (`SYSTEM` in CMake, `-isystem`), so that their
  warnings do not fail the gate.
- A project that supports GCC and Clang builds with both in CI. Each reports diagnostics
  that the other does not.

### Sanitizers

Opt-in, and part of the test job, because a sanitizer reports only what the tests execute:

```text
-fsanitize=address,undefined -fno-sanitize-recover=all -fno-omit-frame-pointer -g
```

`-fno-sanitize-recover=all` is required. Without it UndefinedBehaviorSanitizer prints
`runtime error:` and the program exits with its normal status, so the test run passes. A
passing sanitizer job says nothing about code that no test executes.

### CI/CD Integration

Run the gates as plain `run:` steps, in this order, with the pinned LLVM release. If a
workflow uses an action to install the tools, pin the action to a full commit SHA.

```yaml
- name: clang-format check
  run: ./scripts/clang-format-check.sh

- name: Configure
  run: >-
    cmake -S . -B build -G Ninja
    -DCMAKE_EXPORT_COMPILE_COMMANDS=ON
    -DCMAKE_COMPILE_WARNING_AS_ERROR=ON

- name: Build with warnings as errors
  run: cmake --build build

- name: clang-tidy check
  run: ./scripts/clang-tidy-check.sh
```

The commands above are for CMake; other build systems use their own configure and build
commands. Locally, the formatting gate is a commit hook and the analysis gate a push hook.
`pre-commit run --all-files` runs only the commit stage, so CI calls the scripts directly.

### Editor Integration

Use `clangd` of the same pinned LLVM release. Start it with `--clang-tidy` to see
`clang-tidy` diagnostics while editing, and with `--compile-commands-dir=<build_dir>` so that
it finds `compile_commands.json` in the build directory. Format-on-save in the editor is the developer running the formatter;
hooks and CI only check.

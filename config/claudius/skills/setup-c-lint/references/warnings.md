# Compiler warnings as a gate

Part of `/setup-c-lint`. The build files belong to the project, so every change
here goes through the Existing Configuration Policy in the skill's
`instructions.md`: show the plan and ask.

## Flags

`-Wall -Wextra -Wpedantic` is the baseline. The flags below add diagnostics
that the baseline does not report on GCC, on Clang, or on both.

| Flag | Language | Reports |
| --- | --- | --- |
| `-Wshadow` | C, C++ | a declaration that hides an outer one |
| `-Wconversion` | C, C++ | an implicit conversion that can change a value |
| `-Wformat=2` | C, C++ | a format string that is not a literal (GCC) |
| `-Wundef` | C, C++ | an undefined identifier in `#if` |
| `-Wimplicit-fallthrough` | C, C++ | a `case` that falls through (Clang does not report it with the baseline) |
| `-Wstrict-prototypes` | C | a declaration without a prototype, `int f();` (GCC does not report it with the baseline) |
| `-Wmissing-prototypes` | C | a global function defined without a previous prototype |
| `-Wnon-virtual-dtor` | C++ | a class with virtual functions and a non-virtual destructor |
| `-Wold-style-cast` | C++ | a C-style cast |

Do NOT add a flag that one of the project's compilers does not know; check each
flag with every compiler the project builds with.

## Warnings become errors through the build option

Do NOT write `-Werror` into the build files. It would then also apply to
everyone who only builds the project, with whatever compiler they have. Use the
option of the build system, and switch it on in the CI build and in the build
that the developer checks before a push.

| Build system | Warning flags | Warnings as errors |
| --- | --- | --- |
| CMake 3.24 or newer | `target_compile_options(<target> PRIVATE ...)` | configure with `-DCMAKE_COMPILE_WARNING_AS_ERROR=ON` |
| Meson | `warning_level=3` in `default_options` gives the baseline; add the others with `add_project_arguments(..., language: 'c')` | `meson setup --werror <build_dir>`, or `meson configure <build_dir> -Dwerror=true` |
| Make | `CFLAGS`, `CXXFLAGS` | `make -B` with `-Werror` appended to the flags on the command line; see below |

Apply the flags to the project's own targets only. Include third-party headers
as system headers (`SYSTEM` in `target_include_directories`, `-isystem`) so
that their warnings do not fail the gate.

## The build must compile every file

A compiler prints warnings only for the files it compiles. A second build of an
unchanged tree compiles nothing, prints nothing, and exits 0.

- With warnings as errors, a file with a warning never produces an object
  file, so it is compiled again on every build. This is the reason to gate on
  the build option and not on reading the build output.
- CMake and Meson compile every file again when the flags change. Plain Make
  does not track flags: `make CFLAGS=-Werror` on a tree that is already built
  compiles nothing and exits 0. Use `make -B`, or a fresh build directory.
- CI builds from a clean checkout. Do NOT restore object files from a cache
  into the job that is the warning gate.

## What the gate covers

One compiler, one configuration, one platform per build. Code behind a
preprocessor branch that this build does not take is not compiled. If the
project supports GCC and Clang, build with both in CI; each reports
diagnostics that the other does not.

`clang-tidy` also reports the Clang warnings that the flags in
`compile_commands.json` enable, as `clang-diagnostic-*`, and it analyses every
file on every run. It does not replace the build with the project's other
compilers.

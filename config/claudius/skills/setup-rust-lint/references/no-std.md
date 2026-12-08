# Core crate `no_std` build check

The `no-std` component of `/setup-rust-lint`. Templates are in
`assets/no-std/`.

The check builds the crates the project declares as its dependency-free core
for a target that has no `std`.

Declaring `#![no_std]` and building for the host is not enough. `#![no_std]`
only stops that one crate from linking `std` implicitly. The host target still
provides `std`, so a dependency that uses `std` compiles and links without any
error, and the core crate depends on `std` transitively. On a target without
`std`, such a dependency fails to compile.

## Prerequisites

- A target without `std` installed for the active toolchain. The default is
  `thumbv7em-none-eabi`. For rustup projects, list it under `targets` in
  `rust-toolchain.toml`; `rustup toolchain install` then installs it. For Nix
  toolchains, add the target to the toolchain definition the project already
  uses. With `rust-overlay` reading `rust-toolchain.toml` (see
  [base.md](base.md)), the `targets` list of that file is the definition.

## Steps

1. Ask the user which workspace crates are the core. Use the package names from
   `Cargo.toml`.
2. If `no-std-crates.txt` does not exist, create it from
   [no-std-crates.txt.template](../assets/no-std/no-std-crates.txt.template)
   and add one line per crate the user named. Extra `cargo build` arguments may
   follow the name, such as `--no-default-features` when `std` support sits
   behind a default feature. If the file exists, inspect it and ask before
   changing it.
3. If `scripts/no-std-check.sh` does not exist, create it from
   [no-std-check.sh.template](../assets/no-std/no-std-check.sh.template) and
   make it executable. If it exists, inspect it and ask before changing it.

## Gate behavior

The script runs `cargo build --locked --package <crate> --target <target>` for
each listed crate. The target defaults to `thumbv7em-none-eabi`; set
`NO_STD_TARGET` to use another target without `std`, and `NO_STD_CRATES_FILE`
to use another list path.

The check fails when any of the following holds:

- `no-std-crates.txt` is missing or lists no crates.
- The target is unknown to `rustc` or not installed for the active toolchain.
- The target ships `std`, because the build could then not detect anything.
- A listed crate is not a workspace package, or its build fails.
- `Cargo.lock` is missing or outdated.

## Scope

State the scope of this check to the user in plain terms:

- `#![no_std]` and `unsafe_code = "forbid"` do not by themselves establish that
  a crate is pure. A `no_std` crate can still allocate, keep global state, read
  clocks or random sources through its dependencies, and call foreign
  functions. The `unsafe_code` lint covers only the crates that are linted
  with it, not their dependencies.
- The check detects one class of accidental dependency: a normal dependency
  that needs `std` for the built feature set. It detects nothing more. Build
  scripts and proc macros run on the host and are not covered, and features
  that are not enabled in the build are not covered.

If a listed crate fails, report the dependency that pulled in `std`. Do NOT
remove the crate from the list, and do NOT switch to a target that ships `std`,
to get the check green.

The script reads the toolchain's target library directory to confirm the
target has no `std`. Projects that build their own sysroot with `-Zbuild-std`
need an adapted script; tell the user instead of removing the guard.

## Hooks and CI

The gate needs a full build, so it runs in CI ([ci.md](ci.md)) and, if the user
asks, at the `pre-push` stage:

- Path A: [pre-push-hooks.nix.template](../assets/no-std/pre-push-hooks.nix.template)
- Path B: [pre-push-hooks.yaml.template](../assets/no-std/pre-push-hooks.yaml.template)

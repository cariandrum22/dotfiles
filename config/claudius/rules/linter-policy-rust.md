## Linter and Formatter Configuration Policy - Rust

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-rust-lint` skill; this file states what is required and why.

### Required Gates

Every gate is check-only. Formatters and auto-fixers (`cargo fmt`, `cargo clippy --fix`,
`cargo fix`) are run by the developer, never by a hook or a CI job.

| Gate | Command | Required |
| --- | --- | --- |
| Lint inheritance | `./scripts/workspace-lints-check.py` | always |
| Formatting (rustfmt) | `./scripts/cargo-fmt-check.sh`, which runs `cargo fmt --all -- --check` | always |
| Lint (Clippy) | `cargo clippy --workspace --all-targets --all-features --locked -- -D warnings` | always |
| Documentation (rustdoc) | `RUSTDOCFLAGS="-D warnings" cargo doc --workspace --all-features --no-deps --locked` | always, in CI |
| Tests | `cargo test --workspace --all-features --locked` | always, in CI |
| Dependencies (cargo-deny) | `cargo deny --locked check` | when the project has dependencies from outside the workspace, in CI |

The two scripts come from `/setup-rust-lint`. `rust-analyzer` is the language server for
editors; no hook or CI job depends on it.

### Toolchain Pinning

- Pin an exact release, for developers and CI alike. Each Rust release adds Clippy lints
  that are enabled by default, and `-D warnings` turns them into errors, so a floating
  `stable` channel fails a build that did not change.
- Non-Nix projects pin with `rust-toolchain.toml`:

  ```toml
  [toolchain]
  channel = "1.100.1" # an exact release; never "stable"
  profile = "minimal"
  components = ["rustfmt", "clippy"]
  ```

  `rustup toolchain install`, run without arguments in the repository, installs what the
  file names. CI MUST run it explicitly instead of relying on rustup to install the
  toolchain on first use.
- Nix Flake projects pin through the flake and its lock file. Do not keep two pins that can
  disagree.
- Raise the pinned release as its own change and fix the new findings in that change.
- Commit `Cargo.lock`, for libraries too. Every gate passes `--locked`, so the gate checks
  the reviewed dependency set and fails instead of rewriting the lock file.

### Lint Levels

Lint levels have exactly one home: `[workspace.lints]` in the root `Cargo.toml`. They then
apply in the editor, in `cargo check`, in `cargo clippy`, and in CI alike. Do NOT pass lint
levels as command-line flags in hooks or CI, and do NOT set them with crate-level
`#![deny(...)]` / `#![warn(...)]` attributes or `RUSTFLAGS`. The only flag a gate adds is
`-D warnings`.

```toml
[workspace.lints.rust]
unsafe_code = "forbid"

[workspace.lints.clippy]
pedantic = { level = "warn", priority = -1 }
cargo = { level = "warn", priority = -1 }
# Owned by cargo-deny; see "Dependencies".
multiple_crate_versions = "allow"
wildcard_dependencies = "allow"
# Panic paths in non-test code.
unwrap_used = "deny"
expect_used = "deny"
panic = "deny"
todo = "deny"
unimplemented = "deny"
```

Every workspace member MUST inherit the table. A single-package project puts the same
`[workspace.lints]` tables into its only `Cargo.toml` and inherits them the same way:

```toml
[lints]
workspace = true
```

Rules for this table:

- **Inheritance is not automatic.** A member without `lints.workspace = true` is compiled
  with the default lint levels and the Clippy gate still exits 0 for it. Recent Cargo
  releases print a warning for such a member, but the warning does not change the exit
  status and an empty `[lints]` table silences it. The lint inheritance gate exists to
  fail on this.
- **Groups need `priority = -1`.** Otherwise a single lint cannot override its group, and
  Clippy rejects the table (`clippy::lint_groups_priority`).
- **Levels are `warn`, the gate adds `-D warnings`.** Editors and plain `cargo clippy`
  stay usable during work; the gate fails on every warning, including compiler warnings.
- **No `clippy::nursery`, no blanket `clippy::restriction`.** Nursery lints are still under
  development and change between releases. Pick single lints from either group when one is
  wanted.
- **A member cannot add its own lint entries** next to `workspace = true`; Cargo rejects
  the manifest. Accept a single finding with `#[expect(<lint>, reason = "...")]` on the
  smallest item. Do NOT use `#[allow]` for this: `#[expect]` fails when the finding
  disappears, `#[allow]` stays behind silently.
- Add `missing_docs = "warn"` under `[workspace.lints.rust]` for published libraries.
  Lint groups from earlier editions, such as `rust_2018_idioms`, are not part of the
  baseline.

#### `unsafe_code`

- `forbid` and `deny` both report the use of `unsafe`. The difference is that `forbid`
  cannot be overridden: an `#[allow(unsafe_code)]` below it is a compile error.
- Use `forbid` when no workspace crate needs `unsafe`. Otherwise use `deny` at the
  workspace level, put `#[expect(unsafe_code, reason = "...")]` on each item that needs
  it, and add `#![forbid(unsafe_code)]` to the crates that must stay free of it.
- With `deny` on an edition before 2024, also set `unsafe_op_in_unsafe_fn = "deny"`. From
  edition 2024 that lint warns by default.
- The lint covers only the crates that are linted with it. It says nothing about
  dependencies, the standard library, or foreign code, and it does not make a crate pure
  or memory-safe. Do not describe a crate as safe because this lint passes.

#### Test code

`clippy.toml` in the workspace root exempts test code from the panic-path lints, because
tests fail by panicking:

```toml
allow-unwrap-in-tests = true
allow-expect-in-tests = true
allow-panic-in-tests = true
```

The exemption covers `#[test]` functions and `#[cfg(test)]` modules. Helper functions in
`tests/*.rs` that are not `#[test]` functions stay under the lints. `clippy.toml` holds
lint options only: no lint levels, and no `msrv` key (Clippy reads `rust-version` from
`Cargo.toml`).

### Formatting

- Use rustfmt's default style. Do NOT create `rustfmt.toml` by default; `cargo fmt` takes
  the edition from `Cargo.toml`.
- Never put unstable options (for example `imports_granularity`, `group_imports`) into
  `rustfmt.toml` on a stable toolchain. rustfmt ignores them and unknown options, prints a
  `Warning:` line, and exits 0, so the configured style is not the checked style. The
  formatting gate fails on that warning.
- `cargo fmt --all -- --check` covers the workspace members and their path dependencies.
  It does not cover crates under `[workspace] exclude` that no member depends on, or `.rs`
  files that no `mod` declaration reaches.

### Dependencies

- `cargo deny --locked check` is the one owner of security advisories, yanked crates,
  unmaintained and unsound crates, duplicate versions, wildcard requirements, licenses,
  and crate sources. It is required for every project with dependencies from outside the
  workspace.
- Do NOT run `cargo audit` next to it. Both read the RustSec advisory database, so every
  advisory would be reported twice.
- `clippy::multiple_crate_versions` and `clippy::wildcard_dependencies` stay at `allow` for
  the same reason. Inside a workspace, `wildcard_dependencies` also inspects only the first
  package, so it is not a substitute.
- The accepted licenses, registries, and each exception with its reason are the project
  owner's decisions.
- The gate needs network access to fetch the advisory database and fails when it cannot.
  Do not add `--offline` to get past that.

### Features and MSRV

- `--all-features` checks one feature set. When features are mutually exclusive it does
  not compile; then run the gates once per supported feature set instead. Combinations that
  are not built are not checked; `cargo hack check --each-feature` or `--feature-powerset`
  (optional, CI only) covers them.
- If the project declares `rust-version`, Clippy reports standard-library items newer than
  it (`clippy::incompatible_msrv`). Language features and dependency requirements are only
  checked by building with that release: `cargo +<rust-version> check --workspace
  --all-features --locked` in CI, whenever `rust-version` is lower than the pinned
  toolchain.

### CI/CD Integration

Run the required gates as plain `run:` steps on the pinned toolchain. If a workflow uses an
action to install Rust, pin the action to a full commit SHA and make it install the release
from `rust-toolchain.toml`, not a floating channel.

```yaml
- name: Install the pinned Rust toolchain
  run: rustup toolchain install

- name: Workspace lint inheritance check
  run: ./scripts/workspace-lints-check.py

- name: cargo fmt check
  run: ./scripts/cargo-fmt-check.sh

- name: cargo clippy
  run: cargo clippy --workspace --all-targets --all-features --locked -- -D warnings

- name: cargo doc
  run: cargo doc --workspace --all-features --no-deps --locked
  env:
    RUSTDOCFLAGS: -D warnings

- name: cargo test
  run: cargo test --workspace --all-features --locked

- name: cargo deny check
  run: cargo deny --locked check
```

`cargo test` runs without `--all-targets`, because that flag skips doc tests. Locally, the
lint inheritance, formatting, and Clippy gates run as commit hooks; `cargo deny` runs in
CI and optionally before a push.

### Editor Integration

**VSCode** (rust-analyzer extension):
```json
{
  "rust-analyzer.check.command": "clippy",
  "[rust]": {
    "editor.formatOnSave": true,
    "editor.defaultFormatter": "rust-lang.rust-analyzer"
  }
}
```

**Neovim**:
- Use rust-analyzer with nvim-lspconfig and set `check.command` to `clippy`
- Format on save with rustfmt

Because the lint levels live in `Cargo.toml`, the editor shows the same findings as the
gate. Format-on-save in the editor is the developer running the formatter; hooks and CI
only check.

### Functional Programming Patterns

Rust has **strong functional support** with ownership ensuring safety. Leverage these patterns:

1. **Immutability by Default**:
   ```rust
   // Good: Variables are immutable by default
   let x = 5;
   let y = x + 1;  // x is not modified
   
   // Good: Explicit mutability only when needed
   let mut counter = 0;
   counter += 1;  // Clear mutation intent
   
   // Good: Shadowing for transformation
   let data = "  hello  ";
   let data = data.trim();  // New binding, original unchanged
   ```

2. **Iterator Chains and Combinators**:
   ```rust
   // Good: Functional iterator chains
   let sum: i32 = numbers
       .iter()
       .filter(|&&x| x > 0)
       .map(|&x| x * x)
       .sum();
   
   // Good: Collect into different types
   let squared: Vec<_> = (1..=10)
       .map(|x| x * x)
       .collect();
   
   // Avoid: Manual loops
   let mut sum = 0;
   for &num in &numbers {
       if num > 0 {
           sum += num * num;
       }
   }
   ```

3. **Option and Result Combinators**:
   ```rust
   // Good: Chain Option/Result operations
   let result = input
       .parse::<i32>()
       .ok()
       .filter(|&x| x > 0)
       .map_or(0, |x| x * 2);
   
   // Good: Result chaining with ?
   fn process_data(path: &str) -> Result<String, Error> {
       let contents = std::fs::read_to_string(path)?;
       let processed = contents
           .lines()
           .filter(|line| !line.is_empty())
           .collect::<Vec<_>>()
           .join("\n");
       Ok(processed)
   }
   
   // Good: Functional error handling
   let value = get_config_value()
       .map_err(|e| format!("Config error: {e}"))
       .and_then(validate_config)
       .unwrap_or_else(|_| default_config());
   ```

4. **Higher-Order Functions and Closures**:
   ```rust
   // Good: Functions returning closures
   fn make_adder(x: i32) -> impl Fn(i32) -> i32 {
       move |y| x + y
   }
   
   // Good: Generic higher-order functions
   fn apply_twice<F, T>(f: F, x: T) -> T
   where
       F: Fn(T) -> T,
   {
       f(f(x))
   }
   
   // Good: Lazy evaluation with closures
   fn expensive_computation<F: FnOnce() -> T, T>(f: F) -> T {
       // Only compute when needed
       f()
   }
   ```

5. **Pattern Matching for Control Flow**:
   ```rust
   // Good: Exhaustive pattern matching
   match result {
       Ok(value) => process(value),
       Err(e) => handle_error(e),
   }
   
   // Good: if let for single patterns
   if let Some(value) = optional {
       use_value(value);
   }
   
   // Good: Functional match expressions
   let message = match status {
       Status::Ok => "Success",
       Status::Warning(msg) => msg,
       Status::Error(code) => &format!("Error: {code}"),
   };
   ```

6. **Functional Data Structures**:
   ```rust
   use std::collections::HashMap;
   
   // Acceptable: local mutation while building a value
   let mut map = HashMap::new();
   map.insert("key", "value");
   
   // Good: Functional collection building
   let map: HashMap<_, _> = items
       .into_iter()
       .map(|item| (item.id, item))
       .collect();
   
   // Good: Persistent data structures (with im crate)
   use im::Vector;
   let v1 = Vector::from(vec![1, 2, 3]);
   let v2 = v1.push_back(4);  // v1 unchanged
   ```

7. **Clippy Lints for Functional Style**:
   - The baseline already reports the common cases: `manual_map` and
     `match_like_matches_macro` are on by default, and `map_unwrap_or`, `flat_map_option`
     and `single_match_else` are part of `clippy::pedantic`.
   - `option_if_let_else`, `or_fun_call` and `needless_collect` are nursery lints. Add one
     of them to `[workspace.lints.clippy]` by name when the project wants it; do not enable
     the nursery group.

8. **Avoid Imperative Patterns**:
   - Prefer `iter()` chains over `for` loops
   - Use `fold` instead of mutable accumulators
   - Leverage `Option`/`Result` instead of null checks
   - Use `match` expressions instead of if-else chains
   - Prefer `const` and `static` for compile-time values
# Setup Kani

Add the Kani Rust Verifier (`cargo kani`, bounded model checking for Rust) to a
Cargo project as a fail-closed verification gate. This skill standardizes on
one check script with a cheap manifest check for hooks and a separate
verification run for CI. Keep every check read-only: the script never edits
source, harnesses, or `Cargo.toml`.

The hook/CI split is explicit:

- Hooks run only `./scripts/kani-check.sh manifest`, which reads files and does
  not start Kani.
- `./scripts/kani-check.sh verify` runs Kani. It can take minutes or hours, so
  it is NOT a hook. Run it in CI or manually.

The skill arguments may contain `components=ci`, the only opt-in component: the
`CI - Kani` workflow of step 6. Report any other component name and ask.

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

## Prerequisites

- The project must have a `Cargo.toml` and at least one `#[kani::proof]`
  harness. If it has none, stop and tell the user; do NOT write harnesses as
  part of this setup.
- `cargo kani` must be available. Confirm with `cargo kani --version`, which
  prints `Kani Rust Verifier <version> (cargo plugin)`.
- The verification run needs `timeout` (GNU coreutils; `gtimeout` is also
  accepted) and a C compiler runnable as `gcc`, which Kani's `goto-cc` calls.
- Kani is installed in two steps: `cargo install --locked kani-verifier
  --version <pinned version>` and then `cargo kani setup`, which downloads the
  Kani bundle and a pinned nightly toolchain through `rustup` (under `~/.kani`,
  or `KANI_HOME`). Tell the user these commands. Do NOT run installation
  commands automatically, and do NOT change the user's default toolchain.
- Kani 0.68.0 publishes bundles for `x86_64-unknown-linux-gnu`,
  `aarch64-unknown-linux-gnu`, `x86_64-apple-darwin`, and
  `aarch64-apple-darwin` only. On `aarch64-unknown-linux-gnu` the bundle needs
  glibc 2.39 or later; on an older system `cargo kani` aborts with
  `GLIBC_2.39' not found`, which the gate reports as Kani not being set up.
- For Nix Flake projects: the `kani-manifest` hook reads files only and
  needs nothing from the dev shell. The verification run needs `rustup`,
  which `cargo kani setup` uses for Kani's own nightly toolchain. A dev
  shell that takes the Rust toolchain from `rust-overlay` (the standard
  pattern of `setup-rust-lint`) has no `rustup`; do not add one there,
  because its `cargo` would compete with the overlay's. Run
  `./scripts/kani-check.sh verify` outside the dev shell instead, with a
  `rustup` installed on the system, coreutils, and `gcc`, as the `ci`
  component does on the runner. A dev shell without `rust-overlay` that
  already provides `rustup` can run it inside. Check whether the project's
  pinned nixpkgs has a Kani package before assuming one; otherwise the user
  installs Kani with the two commands above.

## Steps

### 1. Determine hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: follow Path A (Nix `git-hooks.nix`).
- If no: follow Path B (pre-commit local hooks).

Do NOT apply both paths.

---

### Path A: Nix git-hooks.nix

#### A-1. Add hooks to `flake.nix`

Add the hook from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
if it already exists.

Hook added:

- `kani-manifest` - checks the required-harness manifest against the source

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hook from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate if it already exists.

Hook added:

- `kani-manifest` - checks the required-harness manifest against the source

### 2. Create `scripts/kani-check.sh`

If `scripts/kani-check.sh` does not exist, create it from
[kani-check.sh.template](assets/kani-check.sh.template) and make it executable.

If the script already exists, inspect it, report the differences, and ask the
user before changing it. Merge missing checks without replacing
project-specific package selection or harness lists unless approved.

The script has two modes. Both fail closed.

`./scripts/kani-check.sh manifest` (hook and CI):

- fails when `verification/kani-harnesses.txt` is missing, lists no harness,
  lists a harness twice, or has a line that is not a single harness path
- fails when a listed harness has no function of that name after a
  `kani::proof` attribute in a tracked or untracked-but-not-ignored `.rs` file
- fails when a listed harness has no assumptions record, or its record is
  ignored by git (for example by a global `*.md` ignore rule) and therefore
  would not be committed. It does not read the record's content; `verify`
  does

`./scripts/kani-check.sh verify` (CI or manual, not a hook):

- repeats the manifest check
- fails when a harness's assumptions record still contains `TODO(user)`
- fails when `verification/kani-version.txt` is missing, still contains
  `TODO(user)`, or differs from the version `cargo kani --version` reports
- runs `cargo kani` once under a time limit (`KANI_TIMEOUT_SECONDS`, default
  `600`) and fails on timeout, reporting the result as unknown
- fails on any non-zero `cargo kani` exit status
- fails when the output lacks the `Manual Harness Summary:` block, or when its
  total differs from the number of harness results parsed
- fails when a listed harness did not run, or ran more than once under the
  same name
- prints the SHA-256 digest of the installed Kani bundle (CBMC, `goto-cc`,
  the Kani compiler, and their libraries) under
  `${KANI_HOME:-$HOME/.kani}/kani-<version>`, as
  `kani-check: Kani bundle <directory> sha256 <digest>`. The digest covers
  every regular file of that directory, by relative path; the nightly
  toolchain that `cargo kani setup` installs through `rustup` is a symbolic
  link and is not included. When the directory is missing, it prints a note
  and records no digest; that does not fail the gate. Copy the digest into
  the tool identities of the Kani trial record

A zero exit status or the summary count is never treated as a pass on its own.
`cargo kani` exits with status 0 when it finds no harness at all, and it
reports `VERIFICATION:- SUCCESSFUL` for a harness with no checks or with an
unsatisfied `kani::cover!`. For each listed harness the script reads the block
between `Checking harness <name>...` and the next harness, and fails when:

- the block does not contain exactly one `VERIFICATION:-` line
- that line is anything other than `VERIFICATION:- SUCCESSFUL`, or
  `VERIFICATION:- SUCCESSFUL (encountered one or more panics as expected)` for
  a `#[kani::should_panic]` harness
- the check summary is missing, reports `0 of 0`, or reports a failed check
- any check is `UNDETERMINED`
- Kani reports a failed unwinding assertion (the unwind bound is too low)
- Kani reports that an unsupported construct is reachable
- unwinding assertions were disabled for the run
- CBMC timed out, ran out of memory, or failed
- fewer `kani::cover!` properties are satisfied than exist

Environment overrides: `KANI_HARNESS_FILE`, `KANI_VERSION_FILE`,
`KANI_ASSUMPTIONS_DIR`, `KANI_TIMEOUT_SECONDS`, `KANI_CARGO`, and
`KANI_CARGO_ARGS`.

`KANI_CARGO_ARGS` passes package, target, and feature selection to
`cargo kani`, for example `KANI_CARGO_ARGS="-p core --features std"`. The
script accepts only `--workspace`, `-p`/`--package`, `-e`/`--exclude`,
`-F`/`--features`, `--all-features`, `--no-default-features`,
`--manifest-path`, `--target-dir`, `--lib`, `--bin`, `--bins`, `--tests`,
`-Z`/`--unstable`, `--default-unwind`, and `--solver`. It refuses everything
else, including `--harness`, `--unwind` (which overrides `#[kani::unwind]`),
the `--no-*-checks` flags, `--output-format`, `--jobs`, and `--quiet`. Do NOT
extend that list to get a run green.

The script reads Kani's regular text output. Kani's structured
`--export-json` report exists only behind `-Z unstable-options`, so the gate
does not depend on it.

### 3. Pin the Kani version

If `verification/kani-version.txt` does not exist, create it from
[kani-version.txt.template](assets/kani-version.txt.template).

Ask the user which Kani version the project pins. If Kani is installed, report
the version `cargo kani --version` prints as a candidate, and let the user
decide. Replace `TODO(user)` only with the version the user confirmed. Do NOT
pick a version yourself.

The gate compares the installed version with this file and fails on any
difference. Changing the pin is a decision for the user: results from
different Kani versions are not interchangeable.

### 4. Register the required harnesses

List the project's proof harnesses. `cargo kani list` prints them when Kani is
installed; otherwise search the source for `kani::proof` attributes.

If `verification/kani-harnesses.txt` does not exist, create it from
[kani-harnesses.txt.template](assets/kani-harnesses.txt.template). Ask the user
which harnesses the gate requires and add one line per harness, written as
Kani prints it: module path and function name, without the crate name, such as
`proofs::check_parse_header`.

If the file already exists, inspect it and ask the user before changing it.

Do NOT drop a harness from the manifest because it fails, and do NOT write,
rename, or edit harnesses to fill the manifest.

Harness names carry no crate name. When two workspace members have a harness
with the same path, the script reports the result as ambiguous and fails. Tell
the user; the options are distinct harness names or one manifest per package,
each run with its own `KANI_HARNESS_FILE` and `KANI_CARGO_ARGS="-p <package>"`.

### 5. Record assumptions and bounds per harness

For each harness in the manifest, create
`verification/kani-assumptions/<harness>.md` from
[harness-assumptions.md.template](assets/harness-assumptions.md.template),
where `<harness>` is the manifest name with every `::` replaced by `__`
(`proofs::check_parse_header` becomes `proofs__check_parse_header.md`). Replace
`__HARNESS__` with the manifest name and `__SOURCE_FILE__` with the
repository-relative path of the file that defines the harness. Skip records
that already exist.

Leave every `TODO(user)` entry in place. The property, the `kani::assume`
preconditions, the input sizes and unwind bounds, the stubs, the target and
Cargo features, and what lies outside the checked domain are for the user to
state. Do NOT invent them, and do NOT infer them from the harness source and
write them down as if the user had stated them.

To help the user fill in the records, search the source and `Cargo.toml` files
and report, with file and line:

- every `kani::assume`, `kani::any_where`, and contract `requires` clause
- every `#[kani::unwind]`, loop contract, and `default-unwind` setting
- every `#[kani::stub]` and `#[kani::stub_verified]`
- every `#[kani::should_panic]` and `#[kani::solver]`
- every `[package.metadata.kani.flags]` and `[workspace.metadata.kani.flags]`
  entry, which apply Kani flags without appearing on the command line
- code that is compiled differently under `cfg(kani)`

The verification run fails until the user has replaced every `TODO(user)`.
Report the list of records that still need input.

### 6. Wire the verification run into CI

The verification command is `./scripts/kani-check.sh verify`, run from the
repository root. Give the user that exact line for whichever task runner the
project uses; do NOT add a `just` recipe or Makefile target unless the user
asks for one.

Find the target first: a workflow named `CI - Kani`, else
`.github/workflows/ci-kani.yml`, else another workflow that already runs
`./scripts/kani-check.sh verify`.

- **A target exists.** Inspect it and propose, as a change plan, a separate
  `Kani Verify` job or the missing steps of
  [ci-kani.yml.template](assets/ci/ci-kani.yml.template); ask the user
  before changing the workflow. The job must install the pinned Kani version,
  and its own timeout must be longer than the installation plus
  `KANI_TIMEOUT_SECONDS` so the script, not the runner, reports the timeout.
- **No target, `ci` selected.** Create `.github/workflows/ci-kani.yml` from
  [ci-kani.yml.template](assets/ci/ci-kani.yml.template). Replace
  `__DEFAULT_BRANCH__` with the default branch
  (`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`;
  ask if it cannot be determined), and set `KANI_TIMEOUT_SECONDS` and the job
  timeout to the values the user chose. The template provides the name
  `CI - Kani`, the job `Kani Verify`, `permissions: contents: read`, a
  checkout with `persist-credentials: false`, and actions pinned to full
  commit SHAs. It installs Kani on the runner's `rustup` with the two
  upstream commands, because nixpkgs has no Kani package; when the project's
  pinned nixpkgs has one, propose using it instead.
- **No target, `ci` not selected.** Tell the user that the gate currently
  runs only when invoked manually, and that `components=ci` creates the
  workflow. Do NOT create a workflow file outside the `ci` component, and do
  NOT add `verify` mode to commit hooks to compensate.
- Ask the user for a realistic `KANI_TIMEOUT_SECONDS`. Do NOT raise it silently
  to get a run green; a timeout is a failed check with an unknown result.

### 7. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/kani-check.sh manifest`
2. `./scripts/kani-check.sh verify`

If the run fails because the version pin or the assumptions records are
incomplete, report that as pending user input, not as a passing or failing
verification.

If a harness fails, is undetermined, hits an unwinding assertion, reaches an
unsupported construct, or times out, report the harness name and the reason to
the user. To make a harness pass, do NOT:

- add, strengthen, or weaken a `kani::assume`, or narrow an input
- raise or lower an unwind bound, or remove unwinding assertions
- add or change a stub
- remove an assertion or a `kani::cover!`, or add `#[kani::should_panic]`
- remove the harness from the manifest or weaken the script

Each of these changes what was verified. They are decisions for the user, and
every one must be reflected in the harness's assumptions record.

## Important Notes

- A Kani pass is evidence only within the checked bounds and the harness
  assumptions: the inputs allowed by `kani::assume`, the recorded sizes and
  unwind bounds, the stubs in place of real code, and the target and features
  that were built. It says nothing about inputs, sizes, or configurations
  outside them. Report results as "checked within the recorded bounds", never
  as verified or proven in general.
- Sequential Kani results are not concurrency evidence. Kani does not model
  concurrent execution or data races; it compiles concurrent code as if it were
  sequential. Interleavings, atomics, and lock ordering need a separate
  argument.
- A passing run does not qualify the tool and establishes no claim by itself.
  Whether Kani's output can be relied on for a given purpose, and what the
  results support, is decided outside this skill. The gate only shows that the
  listed harnesses ran on the pinned version and reported a clean success.
- The script was run against Kani 0.68.0 on macOS (arm64) and on Linux
  (x86_64 and aarch64). The output it reads was the same on all three apart
  from paths, symbol hashes, and timings. It depends on the
  `Checking harness`, `VERIFICATION:-`, check summary, and
  `Manual Harness Summary:` lines, so tell the user to re-run step 7 and
  compare the output after changing the pinned version.
- The script runs every harness that `cargo kani` selects and prints a note
  for each one that is not in the manifest. A failing unlisted harness still
  fails the gate through the exit status.
- The source scan in `manifest` mode is line-based and matches the function
  name only. It does not see harnesses generated by macros or declared with an
  imported `#[proof]` attribute; `verify` mode is the authoritative check that
  a harness ran.
- An unreachable check is reported by Kani in the summary and does not fail
  the gate. Many unreachable checks in a harness can mean its assumptions
  exclude more than intended; point them out to the user.
- Kani recommends declaring `cfg(kani)` under `unexpected_cfgs` in `Cargo.toml`
  to avoid warnings. Put it in `[workspace.lints.rust]` when the workspace
  inherits lints (`lints.workspace = true`, as `setup-rust-lint` sets up): a
  member cannot add its own entry there, and under a `-D warnings` gate an
  undeclared `cfg(kani)` is an error. Use `[lints.rust]` only in a package
  without workspace lints. Either way it is a `Cargo.toml` change and follows
  the existing configuration policy above.
- Paths in the manifest and the assumptions directory must not contain spaces.

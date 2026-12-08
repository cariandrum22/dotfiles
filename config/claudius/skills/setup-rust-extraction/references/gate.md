# The Extraction Gate

Part of `/setup-rust-extraction`. The existing configuration policy and the
rules of the main instructions apply here.

## Manifest format

`verification/extraction.txt` holds one `key=value` per line; `#` starts a
comment line. List keys repeat, and each `charon_arg`, `cargo_arg`, and
`aeneas_arg` line holds exactly one argument. The format needs no parser
beyond the shell, works with bash 3.2, and never passes a value through
`eval` or word splitting, so an argument with spaces or quotes stays one
argument. A TOML file would need a TOML reader on every machine that runs the
gate.

| Key | Required | Meaning |
| --- | --- | --- |
| `charon_rev` | yes | full commit of Charon |
| `aeneas_rev` | yes | full commit of Aeneas |
| `rust_toolchain` | yes | the nightly that `charon toolchain-version` prints |
| `crate_dir` | yes | directory of the crate's `Cargo.toml` |
| `llbc_name` | yes | base name of the LLBC file; Aeneas names the Lean module after it |
| `output_dir` | yes | directory that holds only the extracted model |
| `lean_manifest` | yes | `lake-manifest.json` that pins the Aeneas Lean library |
| `generated` | at least one | file the tools generate, relative to `output_dir` |
| `require_def` | at least one | qualified Lean name of a function in scope |
| `handwritten` | no | hand-written file in `output_dir` |
| `allow_axiom` | no | qualified Lean name of an accepted `axiom` or `opaque` |
| `charon_arg`, `cargo_arg`, `aeneas_arg` | no | one extra argument each |

The gate refuses arguments that it sets itself or that redirect output:
Charon `--dest`, `--dest-file`, `--preset`, `--no-serialize`, `--ullbc`,
`--format`, `--`; Cargo `--target-dir`, `--manifest-path`; Aeneas `-dest`,
`-backend`, `-borrow-check`, `-version`, `-print-llbc`. Do NOT extend the
accepted options to get a run green.

Environment overrides: `EXTRACTION_MANIFEST`, `EXTRACTION_CHARON`,
`EXTRACTION_AENEAS`, and `EXTRACTION_TIMEOUT_SECONDS` (per tool run, default
1800).

## What the gate checks

Before running a tool, it fails, saying that nothing was regenerated or
compared, when:

- `timeout`/`gtimeout`, `charon`, `aeneas`, or `jq` is missing, or the time
  limit is not a positive number
- the manifest is missing, has an unknown or repeated key, a malformed line,
  a `TODO(user)`, a short revision, an unsafe path, or a refused argument, or
  lists no `generated` or `require_def` entry
- `Cargo.toml`, `Cargo.lock`, the output directory, or the Lean manifest is
  missing, or the output directory or the Lean manifest is a symbolic link
- `charon version` reports another commit than `charon_rev`,
  `aeneas -version` another short revision than `aeneas_rev`, or
  `charon toolchain-version` another nightly than `rust_toolchain`
- a Charon that uses `rustup` finds the nightly not installed
- the Lean manifest is not valid JSON, does not list exactly one package
  named `aeneas`, or pins it at another revision (the file is read with `jq`)

It then runs Charon and Aeneas in a temporary directory (Cargo's target
directory included) and fails when:

- either tool exits non-zero or exceeds the time limit
- Charon prints that the extraction generated warnings, or produces no LLBC
  file, or Aeneas produces no file
- a generated file is missing, differs from the regenerated one (the diff is
  printed), or is a symbolic link
- the tools produce a file the manifest does not list, a file listed as
  hand-written, or not a file the manifest lists
- the output directory contains a file that is neither generated nor
  hand-written, or a hand-written file is missing or a symbolic link
- a regenerated `.lean` file lacks the Aeneas header line
- the model or a hand-written file contains `sorry`
- the model or a hand-written file declares an `axiom` or `opaque` that is not
  an `allow_axiom` entry, or an `allow_axiom` entry no longer appears
- a `require_def` name is not a `def` of a generated file, or the generated
  files define no function at all. Definitions in hand-written files never
  count: a hand-written model of a function in scope is not an extraction of
  it. Names are compared as fixed strings.

A zero exit of a tool alone is never a pass. The gate scans Lean code with
comments (nested block comments and doc comments included), string literals,
raw string literals, and character literals such as `'"'` removed, so `sorry`
in a Rust doc comment that Aeneas copies into a docstring does not count. Files named `*_Template.lean`
or `Template.lean` are compared but not scanned: they are not imported, and
their content reappears in the hand-written files that are.

## How unsupported Rust shows up

Observed with the revisions in [toolchain.md](toolchain.md):

| Situation | Tool behavior | Gate |
| --- | --- | --- |
| Charon cannot translate an item | warning, `The extraction generated N warnings`, exit 0; with `--error-on-warnings` exit non-zero | fails (the gate always passes `--error-on-warnings`) |
| Aeneas cannot translate a body (raw pointer dereference, floating point, `dyn` method call) | error, file still written with `sorry` as the body, exit 1 | fails |
| Aeneas cannot translate a statement (inline assembly) | error, the function written as `axiom`, exit 1 | fails |
| Function marked opaque (`charon_arg=--opaque` plus a pattern) | `axiom <name>` in the model, exit 0 | fails unless listed as `allow_axiom`; fails anyway if the name is a `require_def` |
| Standard library item Aeneas has no model for | `axiom` declarations with `rust_type`/`rust_fun` attributes, a warning, exit 0 | fails unless each is listed as `allow_axiom` |
| `-split-files` | `Types.lean`, `Funs.lean`, `TypesExternal_Template.lean`, `FunsExternal_Template.lean`; `Funs.lean` imports the hand-written `FunsExternal.lean` | templates are generated files; the hand-written files are `handwritten` entries |

So failures are: anything a tool reports as an error, and any `sorry`.
Recorded exclusions are the `allow_axiom` entries: each names a model
boundary that the proofs assume, and the list is the "intended model
boundaries" evidence of an exact-source argument. Opaque or excluded
functions are outside what any proof about the model covers.

Without `-split-files`, external axioms sit inside the crate namespace under
their Rust path (`demo.std.collections.hash.map.HashMap.len`); with
`-split-files` they sit in the template and hand-written files without a
namespace (`std.collections.hash.map.HashMap.len`). Use the names that a
first regeneration shows.

## Limits

- The Lean scan is line-based. It follows `namespace`/`end` blocks and
  `_root_`, and reads declarations that start a line after attributes and
  modifiers. Declarations produced by macros or `variable`-style elaboration
  are not seen; the proof gate's axiom audit is the authoritative check on
  what a theorem depends on.
- The comparison covers only Lean output. The LLBC file is not compared; it
  contains platform-specific data.
- The crate is built for the host target with default features unless the
  manifest passes other Cargo options. Code under other `cfg` settings is not
  in the model.
- Charon also reads options from `[package.metadata.charon]` in `Cargo.toml`.
  They apply silently; keep that table in the protected inputs.
- The gate trusts the tools it runs. A Charon or Aeneas that reports the
  expected revision but was built differently is not detected; record binary
  digests in the trial if that matters.

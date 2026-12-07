# Obtaining Pinned Charon and Aeneas

Part of `/setup-rust-extraction`. Tell the user these commands; do NOT run
installation commands for them. Both projects move quickly: read the README,
`charon-pin`, and `flake.nix` of the Aeneas revision the user chooses before
proposing commands, and check them against what is written here.

## Revisions belong together

An Aeneas revision works with one Charon revision. Aeneas records it in
`charon-pin` (last line) and, for Nix, in `flake.lock` (`nodes.charon.locked.rev`);
an Aeneas check keeps the two equal. A Charon revision in turn pins one Rust
nightly in its `rust-toolchain` file and embeds it in the binary
(`charon toolchain-version` prints it). The manifest records all three, and
the gate fails when the tools in use report anything else.

The Lean files that Aeneas generates `import Aeneas`, the Lean library in
`backends/lean` of the same Aeneas revision. Its `lean-toolchain` names the
Lean version and it requires Mathlib, so the Lean project that builds the
model uses that Lean version and requires the library at the same revision:

```toml
[[require]]
name = "aeneas"
git = "https://github.com/AeneasVerif/aeneas"
rev = "<aeneas_rev>"
subDir = "backends/lean"
```

The gate reads the `aeneas` entry of `lake-manifest.json` and fails when its
`rev` differs from `aeneas_rev`.

## Route 1: release archive

Aeneas publishes nightly pre-releases tagged `nightly-<date>-<short rev>`
with archives per platform (`aeneas-macos-aarch64.tar.gz`,
`aeneas-linux-aarch64.tar.gz`, `aeneas-linux-x86_64.tar.gz`). Each archive
holds `aeneas`, `charon`, `charon-driver`, the `rust-toolchain` file, and
`backends/`. List them with
`gh release list -R AeneasVerif/aeneas` and pick the tag whose short revision
is the chosen Aeneas revision. Record the archive digest in the trial.

The released `charon` runs the pinned nightly through `rustup`. Install it
once, outside the gate:

```sh
rustup toolchain install <nightly> --profile minimal \
  --component rustc-dev,llvm-tools,rust-src,miri
```

Without it, `charon` installs the toolchain on first use; the gate checks
with `RUSTUP_AUTO_INSTALL=0 rustup run <nightly> rustc --version` first and
fails instead.

## Route 2: Nix flake

The Aeneas flake exports `aeneas` (with `charon` linked into its `bin/`) and
`charon`; the Charon it uses comes from the Aeneas `flake.lock`, and its Rust
toolchain comes from Charon's `rust-toolchain` through `rust-overlay`:

```sh
nix build github:AeneasVerif/aeneas/<aeneas_rev>#aeneas
```

Pin it as a flake input of the project (`github:AeneasVerif/aeneas/<rev>`)
and put the package in the dev shell or the CI job. The Nix-built `charon` is
a wrapper that sets `CHARON_TOOLCHAIN_IS_IN_PATH` and does not use `rustup`.
The flake declares no binary cache, so Charon and Aeneas are compiled from
source. The Rust nightly is not compiled: `rust-overlay` downloads it, and
Charon's `rust-toolchain` adds the compiler and `rustc-dev` for several cross
targets (Windows, macOS, 32-bit and PowerPC Linux among them). On Linux
aarch64 from a fresh `nixos/nix` container, the build took about 10 minutes
on 10 cores and left about 22 GB in the store; check free disk before the
first build. Use a recent Nix: Charon's `Cargo.lock` fetches a Git dependency at a revision that is no longer on the
branch it names, and Nix 2.18 rejected it (`Cannot find Git revision ... in
ref`), while Nix 2.36 fetched it.

## Version strings

| Command | Release archive | Nix build |
| --- | --- | --- |
| `charon version` | `<version> (<full commit>)` | same |
| `charon toolchain-version` | `nightly-YYYY-MM-DD` | same |
| `aeneas -version` | `aeneas nightly-<date>-<short rev>` | `aeneas <short rev>` |

`aeneas -version` prints only a 7-character revision. The gate compares the
first 7 characters of `aeneas_rev`; a build from a modified tree prints a
`-dirty` suffix, which the gate rejects. Record the digest of the binaries in
the trial when the short revision is not enough.

## Regenerating the committed model

The user regenerates the model with the same commands the gate runs, from the
crate directory, and commits the result in a change of its own:

```sh
charon cargo --preset=aeneas --error-on-warnings --dest-file <tmp>/<llbc_name>.llbc \
  <charon_arg ...> -- --locked <cargo_arg ...>
aeneas -backend lean -dest <tmp>/out -no-progress-bar <aeneas_arg ...> <tmp>/<llbc_name>.llbc
```

Then copy the files of `<tmp>/out` into the output directory. Aeneas does not
overwrite hand-written files such as `FunsExternal.lean`; with
`-split-files` it writes `FunsExternal_Template.lean` and
`TypesExternal_Template.lean` instead, which are generated files.

## What was run

With the release archive `nightly-2026.12.07-7d2dc39`: Aeneas
`7d2dc3990a5947c7769da8ef5e16c028fc49b592`, Charon
`e24d723784bbaf54f33165d3b50ef1fe056de168` (`0.1.336`), Rust
`nightly-2026-11-25`, Aeneas Lean library on Lean `v4.36.0` with Mathlib
`v4.36.0`:

- the gate and every failure case on macOS (arm64, bash 3.2 and 5) and on
  Linux (aarch64 container, bash 5) with the release archive
- `nix build` of the Aeneas flake at that revision on Linux (aarch64); its
  tools regenerated a Lean model byte-identical to the one the macOS release
  archive produced, and the gate passed with them on the unchanged model and
  failed on a hand-edited model and on a Rust change without regeneration
- `lake exe cache get` and `lake build` of the generated model with the
  Aeneas Lean library on Linux (aarch64): the build succeeded, compiling only
  the model (the Aeneas library and Mathlib arrived pre-built). The project's
  `.lake` took about 8 GB and the Lean toolchain about 3 GB. A Git fetch in
  `cache get` failed once and succeeded on retry; after a failed
  `cache get`, retry it rather than run `lake build`, which would compile
  Mathlib from source.

Not run: the Nix build on macOS or x86_64, and proofs about the model. Run
the route on the project's own runner before relying on it.

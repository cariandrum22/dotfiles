# Nix cacheability audit

Preflight reads files only. Never evaluate a candidate flake, enter its shell, run hooks or fetch
inputs during the audit. Review the reported locations in context and follow imports manually.
The automated inventory covers literal patterns in `flake.nix`, direct workflow steps, local
composite steps and candidate SBOM/VEX generator sources. Review expressions, external tools,
extensionless scripts, symlinks and generated sources separately.

1. Trace `src = self` and unfiltered `src = ./.` to heavy Rust, Go and C++ derivations. Check whether
   docs, tests or generated output can change dependency paths. Propose a minimal `lib.fileset`
   including all real inputs. Preserve vendoring, patches and toolchain pins.
2. Follow `craneLib.buildDepsOnly` through `inherit src`, shared arguments, `runCommand` sources and
   `mkDummySrc`. Separate dependency manifests, lockfile, workspace member manifests, cargo config,
   vendored code and build-script inputs from application sources where correct. Keep the full
   source in actual build and test derivations. A dependency change must invalidate the cache.
3. Review fixed-output derivations (FOD) for pinned hashes, platform-specific outputs and accidental
   network, private source or credential dependencies. Never relax a hash or enable IFD to get a hit.
4. Check `eachDefaultSystem` against supported systems, including possible `x86_64-darwin` failures.
   List the actual runner/target combinations and compare x86_64-linux and aarch64-linux plans.
   Distinguish cross compilation from native builds.
5. Reconcile repeated `.#` references across workflows by locked inputs, system, flags, features
   and eventual derivation path. Check `id-token` inheritance, dynamic or missing `use-gha-cache`,
   PR reachability, cold fallback and mutable Action refs. Inspect release-side `cargo install`,
   `pip install` and `npm install` for non-reproducible inputs and report to the release owner.
6. Trace INV-FH-11 findings from `nix path-info` or closure traversal through producer lookup
   to SBOM components and VEX statements. Look for default values, early returns, filtered
   packages and `store-object` fallbacks on absent or null `deriver`. Check for swallowed query
   errors and selection of the first of multiple candidates. The source scan prints review
   locations only. Follow delegated lookups, confirm the evaluated derivations are present
   on the consuming runner and request [the equality evidence](sbom-release-boundary.md).
   Keep the affected path cold if recovery or test coverage is missing or uncertain.

Propose a warm-plan table with system, runner, installable, consuming jobs, expected reuse, owner
and data classification. Prioritize costly shared tools, dev shells and exposed `cargoArtifacts`.
After approval and the history scan, compare `nix path-info --derivation` or the installable's
`drvPath` across docs-only, source and lockfile changes. Measure actual substitutions, time and
rebuilds with the same locked graph. Keep source edits separate from cache configuration.

# SBOM, SLSA and release boundary

Inventory tag, manual, reusable and downstream workflows, including cloud logins, OCI registry
steps, Cosign, SBOM generation, attestations and release creation. Trace artifacts and jobs to the
final binary or image. Report existing violations to `setup-release-provenance`. Never introduce a
FlakeHub writer into a shipping, SBOM, attestation or signing workflow.

1. Build final binaries, per-platform OCI images and evidence with `id-token: none` and no secrets
   on fresh runners. For Tier-0 use only `cache.nixos.org`, pinned sources and signature checking,
   or the separately approved [signed closure bridge](shared-store-bridge.md). Do not restore
   mutable CI caches or reuse PR outputs for shipment.
2. Bind SBOMs, source revision, toolchain, platform, exact output digest, builder identity and
   material digests to the release evidence. Verify the subject of every attestation, including
   per-platform manifests and the final index. Keep draft validation evidence separate.
3. Only an independent protected `release` job may receive signing or publication credentials.
   Verify artifact source, integrity, approvals and Binding Record before signing or publishing.
   No FlakeHub credentials, cache actions or PR-controlled command execution there.

A cache hit or matching NAR hash says nothing about release approval, SBOM completeness,
reproducibility or a SLSA level. Keep those determinations with the release process.

## INV-FH-11 — Missing Deriver in binary caches

A FlakeHub `.narinfo` may omit `Deriver:` even when the NAR is intact. A package can then appear
with `deriver: null` or an absent key. Losing its producer can also drop patch and vulnerability
information. This check applies to Nix closure generators on both direct and shared-store paths.

### Resolve before classification

After approval, install [the helper](../assets/flakehub-sbom.py.template) as
`scripts/flakehub-sbom.py` or implement the same contract in the generator. Use the pinned,
evaluated derivation closure in the same local store as the imported outputs. Retain it through
evidence generation. A binary-only import can leave the
[valid derivers query](https://nix.dev/manual/nix/2.34/command-ref/nix-store/query) empty for a
real package. If the evaluation or required derivations are missing, stop and restore them.

- Verify an explicit local `.drv` against its actual output paths. A named but unavailable
  derivation means incomplete evidence (exit 2). Restore the evaluated derivation before retrying.
  Never discard that name or downgrade the package to a raw object. For an absent or null deriver,
  use `nix-store --query --valid-derivers "$path"` or an index of the evaluated derivations keyed
  by their exact output paths. Never infer a package from its store name.
- Accept one candidate only if `nix-store --query --outputs "$drv"` contains the exact path.
  Multiple candidates, malformed responses and failed queries block evidence generation.
  Only a successful zero-candidate lookup for a valid non-derived path permits `store-object`.
  The helper preserves null for that case. A known package resolving to zero is a regression.
- Feed the resolved closure to the existing generator before filtering or grouping. Use the
  verified derivation for the same `producer`, `version`, `purl`, `cpe` and `patches` extraction
  as on the cold path. Keep all corresponding VEX subjects and patch dispositions.

### Required regression

Run the following in independent stores for the same revision, locks, system, target, generator,
vulnerability inputs and reproducible timestamp. Use a cold build of the target and a cache
restore with a real missing `Deriver:` on a cold-derived package. To reproduce offline, export
a signed test closure to a disposable file cache, omit the field in the fixture and restore
into a clean store with normal signature verification. Retain the pre-resolution input for each
leg. Never edit a live cache. Record the cache source and keep fixture and live results separate.

Set `leg` to a fresh output directory for each run (`cold` or `cached`). With the required
derivations available locally, collect the complete runtime closure and resolve it.

```bash
set -euo pipefail
nix path-info --recursive --json --json-format 1 "$output" > "$leg/path-info.json"
python3 -I scripts/flakehub-sbom.py resolve < "$leg/path-info.json" > "$leg/resolved.json"
```

Run the project's actual generator independently on each `resolved.json`. Write the complete
unsigned `sbom.json` and `vex.json` to that leg, validate their schemas and confirm expected
package identities and VEX coverage against the cold baseline. Do not copy documents across
legs, strip fields or normalize away differences. Compare on a credential-free runner.

```bash
python3 -I scripts/flakehub-sbom.py compare cold cached
```

Require identical path sets, NAR hashes, resolved producers and byte-for-byte equality of both
documents. A test with no recovered package fails. Exercise missing and ambiguous producers,
query failures and independent SBOM and VEX mutations as negative controls. Treat either a
mismatch (exit 1) or incomplete evidence (exit 2) as blocking. Preserve both runs for review.

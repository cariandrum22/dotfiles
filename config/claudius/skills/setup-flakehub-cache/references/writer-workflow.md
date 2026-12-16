# Writer procedure

Use [the template](../assets/flakehub-cache.yml.template) at `.github/workflows/flakehub-cache.yml`.
Install [the helper](../assets/flakehub-reader.sh.template) at `ops/security/flakehub-reader.sh`
or a reviewed relative path ending in `flakehub-reader.sh`. Replace `__READER_SCRIPT__` accordingly.
Set `__DEFAULT_BRANCH__` to the actual protected branch and `__CACHE_VAR__` to the complete switch
name. Use literal substitutions only. Validate branch characters against `[A-Za-z0-9_./-]+`
and `git check-ref-format --branch`. Reject unsafe path segments, expressions and leftover tokens.

## Refresh every external Action pin

For each Action, including the bridge, obtain the latest stable compatible release at use time.
Inspect its release changes, then run the following commands with `repo` set to the owner/name.

```bash
tag="$(gh api "repos/$repo/releases/latest" --jq .tag_name)"
sha="$(gh api "repos/$repo/commits/refs/tags/$tag" --jq .sha)"
[[ "$sha" =~ ^[0-9a-f]{40}$ ]] || exit 1
gh api "repos/$repo/contents/action.yml?ref=$sha" --jq .content | base64 -d |
  yq '.runs' -
```

Check `action.yaml` if appropriate. Follow composite `uses` recursively at their pinned commits,
confirm Node.js 24 for JavaScript runtimes, and inspect inputs, main and post steps.
Record release tag and verified SHA on every reference. Stop on an unresolved pin or runtime.
Verify the pinned gitleaks release archive and digest against GitHub release metadata before
changing either. Keep the scanner installation independent of Nix.

When updating the reader installer, review the Linux CLI for both architectures. Fetch
`https://install.determinate.systems/nix/tag/VERSION/nix-installer-SYSTEM` for `x86_64-linux`
and `aarch64-linux`. Verify each SHA-256 against the reviewed release, check its version and
installation options, and update the two pins in the protected helper. Recheck the login
sequence and both installer paths before accepting new policy hashes.

## Build and verify

- `history` runs only on protected default push or dispatch when enabled. Use full checkout without
  persisted credentials. Review `.gitleaks.toml` and any inherited allowlists as protected inputs.
  Require an unshallow repository, a digest-checked binary and `gitleaks git` with
  `--log-opts="--all --full-history"`, redaction, ignored allow comments and no ignore file.
  Reject any root `.gitleaksignore`, including symlinks, before running the scanner.
  [Gitleaks v8.30.1](https://github.com/gitleaks/gitleaks/blob/83d9cd684c87d95d656c1458ef04895a7f1cbd8e/cmd/root.go#L317)
  loads it separately even with the flag above. A scan failure blocks `warm`. Resolve leaks and
  rotate compromised credentials before retry.
- `warm` requires `history`. Keep the fresh runner check first, before installation and login.
  Use no shared runner state. Keep IFD off, GHA cache disabled and diagnostics empty. Check
  for a nonempty writer hook. Replace the sample `targets` array with approved installables.
  `verify` checks only the output paths printed by `nix build --print-out-paths`. A dev shell
  alone gives no assurance that its dependencies are available remotely. List each shared
  build tool or dependency output that needs verification explicitly. For example, use
  `targets=(".#devShells.$SYSTEM.default" ".#packages.$SYSTEM.cargoArtifacts")` only when
  the flake exposes both on every selected system.
  For two native systems use `system: [x86_64-linux, aarch64-linux]` in the shared matrix.
  The runner mapping selects Ubuntu 24.04 x64 or ARM. Each leg sets only its own output
  (`hashes` or `hashes_arm`) so completion order cannot discard another system's paths.
- `verify` needs successful `warm` and uses the same matrix. Install Nix with an empty hook,
  follow the [two-step reader procedure](reader-integration.md) and compare each map remotely,
  with negative TTL zero. The template uses Nix JSON format 1 (store path to metadata).
  Require that format on the installed version. Fail on missing output, null metadata,
  inequality or exhausted retries. Never treat local store visibility as proof of upload.
  A substituted target may never trigger a build hook. During approved live validation record
  whether each target was built or substituted. If a substituted path is missing remotely,
  keep verification blocking and review the warm plan. Prefer project-built outputs. Do not
  silently remove missing hashes, accept another cache as proof or enable extra writers.

Lint the expanded YAML with `actionlint`. Before activation review an explicit command plan to set
the repository variable to `enabled`. For rollback propose disabling that variable first, then
isolating compromised identities, investigating suspect paths, reverting the integration and
running cold verification. Never delete shared cache data or change hosted settings implicitly.

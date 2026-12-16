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

## Build and verify

- `history` runs only on protected default push or dispatch when enabled. Use full checkout without
  persisted credentials. Review `.gitleaks.toml` and any inherited allowlists as protected inputs.
  Require an unshallow repository, a digest-checked binary and `gitleaks git` with
  `--log-opts="--all --full-history"`, redaction, ignored allow comments and no ignore file.
  A scan failure blocks `warm`. Resolve leaks and rotate compromised credentials before retry.
- `warm` requires `history`. Keep the fresh runner check first, before installation and login.
  Use no shared runner state. Keep IFD off, GHA cache disabled and diagnostics empty. Check
  for a nonempty writer hook. Replace the `targets` array with approved installables, e.g.
  `".#devShells.$SYSTEM.default" ".#packages.$SYSTEM.cargoArtifacts"` when both exist.
  For two native systems use `system: [x86_64-linux, aarch64-linux]` in the shared matrix.
  The runner mapping selects Ubuntu 24.04 x64 or ARM. Each leg sets only its own output
  (`hashes` or `hashes_arm`) so completion order cannot discard another system's paths.
- `verify` needs successful `warm` and uses the same matrix. Install Nix with an empty hook,
  authenticate through the reader script and compare each nonempty map to the remote store,
  with negative TTL zero. The template uses Nix JSON format 1 (store path to metadata).
  Require that format on the installed version. Fail on missing output, null metadata,
  inequality or exhausted retries. Never treat local store visibility as proof of upload.

Lint the expanded YAML with `actionlint`. Before activation review an explicit command plan to set
the repository variable to `enabled`. For rollback propose disabling that variable first, then
isolating compromised identities, investigating suspect paths, reverting the integration and
running cold verification. Never delete shared cache data or change hosted settings implicitly.

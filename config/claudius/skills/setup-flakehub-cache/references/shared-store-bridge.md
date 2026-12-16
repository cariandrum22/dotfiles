# Signed shared store

For 10+ shards or isolated Tier-0 consumers use one paired producer for each native system.
Only `shared-store-cached` (or `prepare-cached`) gets reader OIDC. Its cold counterpart runs on
forks or switch-off. Never put FlakeHub credentials in a shard. A temporary key authenticates
a transfer within this run only. For Tier-0 require an independently trusted producer on an
approved revision or a separate signer with a pinned public key and an authenticated digest.
Never trust an archive and a replacement key supplied together by an untrusted producer.

The [checker](../assets/flakehub-cache-check.py.template) compares the full signing and import
scripts with `BUNDLE` and `SHARD_IMPORT`. It allows a different literal `.#` target in the build
command. If a repository already signs and imports a cache differently, preserve that workflow
and propose a separate integration with its own reviewed checks. Keep the template checks strict.

An output closure alone may omit the derivations required by an SBOM/VEX consumer. On that
shard evaluate the pinned derivation graph locally or supply a separately verified derivation
closure. Apply [INV-FH-11](sbom-release-boundary.md) after import and before evidence generation.
Keep the shard free of cache credentials.

Start with [the paired jobs](../assets/cached-cold-job-pair.yml.snippet) and rename `check`
IDs and anchors to `shared-store`. Refresh artifact pins with the [writer procedure](writer-workflow.md).
Name the artifact by its archive digest. A shard-only retry must reuse the successful producer's
output even when the run attempt changes. A new bundle has its own key and digest. If the artifact
expired, rerun the producer and its dependents. Add this mapping to both producers.

```yaml
outputs:
  digest: ${{ steps.bundle.outputs.digest }}
```

Replace the cold build step with the two steps below. Choose a reviewed, single-output installable.
Use a literal local target such as `.#sharedTools`. Keep signing and upload steps intact.
Replace the cached build alias with `- *bundle` followed by `- *upload`. Keep the aggregate.

```yaml
- &bundle
  id: bundle
  shell: bash
  run: |
    set -euo pipefail
    umask 077
    root="$(nix build --no-link --no-write-lock-file --print-out-paths .#sharedTools)"
    [[ "$root" =~ ^/nix/store/[a-z0-9]{32}-[a-zA-Z0-9+._?=-]+$ ]]
    dir="$(mktemp -d "$RUNNER_TEMP/bridge.XXXXXX")"
    key="$(mktemp "$RUNNER_TEMP/key.XXXXXX")"
    trap 'unlink "$key"' EXIT
    nix key generate-secret --key-name "bridge-$GITHUB_RUN_ID-1" > "$key"
    nix key convert-secret-to-public < "$key" > "$dir/public"
    printf '%s\n' "$root" > "$dir/root"
    nix copy --to "file://$dir/cache?secret-key=$key" "$root"
    tar -cf "$RUNNER_TEMP/closure.tar" -C "$dir" cache public root
    digest="$(sha256sum "$RUNNER_TEMP/closure.tar")"
    printf 'digest=%s\n' "${digest%% *}" >> "$GITHUB_OUTPUT"
- &upload
  uses: actions/upload-artifact@cf430e030ddbb5b0abf93d22962f4752f3646cd9 # v7.0.2
  with:
    name: closure-${{ steps.bundle.outputs.digest }}
    path: ${{ runner.temp }}/closure.tar
    if-no-files-found: error
    retention-days: 1
```

Add a sibling job, expanding the example matrix to the actual consumers. Keep the hosted runner
and the explicit `always()` plus successful aggregate guard. One producer is intentionally skipped
on every run. Without that guard the shard can be skipped too. Use a fresh directory,
digest from the winning producer via `needs`, and a same-run artifact only. Require the signature
of the full closure before copying it. Keep the extra trust scoped to the import. Where builds
are forbidden use `--max-jobs 0` and disable remote builders. Fail on missing paths or signatures.

```yaml
shard:
  needs: [shared-store, shared-store-cold, shared-store-cached]
  if: always() && needs.shared-store.result == 'success'
  strategy:
    matrix:
      shard: [1, 2]
  runs-on: ubuntu-24.04
  permissions: { contents: read, id-token: none }
  steps:
    - *shared-store-checkout
    - *shared-store-nix
    - uses: actions/download-artifact@9000827ccba6bdab643e8b6fd33ac0654aef8333 # v8.0.2
      with:
        name: closure-${{ needs.shared-store-cached.outputs.digest || needs.shared-store-cold.outputs.digest }}
        path: ${{ runner.temp }}/download
        digest-mismatch: error
    - name: Verify and import closure
      shell: bash
      env:
        DIGEST: ${{ needs.shared-store-cached.outputs.digest || needs.shared-store-cold.outputs.digest }}
      run: |
        set -euo pipefail
        [[ "$DIGEST" =~ ^[0-9a-f]{64}$ ]]
        archive="$RUNNER_TEMP/download/closure.tar"
        printf '%s  %s\n' "$DIGEST" "$archive" | sha256sum --check -
        dir="$(mktemp -d "$RUNNER_TEMP/import.XXXXXX")"
        tar -xf "$archive" -C "$dir"
        root="$(cat "$dir/root")"
        pub="$(cat "$dir/public")"
        store="file://$dir/cache"
        nix store verify --store "$store" --trusted-public-keys "$pub" \
          --sigs-needed 1 --recursive "$root"
        nix copy --from "$store" --option require-sigs true \
          --trusted-public-keys "$pub" "$root"
    - run: nix build --no-write-lock-file ".#shard-${{ matrix.shard }}"
```

Test archive corruption, wrong key, removed dependency, duplicate or missing producer, fork and
switch-off cases. Never promote PR-supplied bridge artifacts to a separate release run.

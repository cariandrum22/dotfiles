# Reader integration

Install [the reader](../assets/flakehub-reader.sh.template) as specified in the
[writer procedure](writer-workflow.md). The pinned [composite Action](https://github.com/DeterminateSystems/determinate-nix-action/blob/cd3e3d6d91e9e7ba9b416a3ad5e5ea1fbc2c072f/action.yml)
uses an [installer that logs in automatically](https://github.com/DeterminateSystems/nix-installer-action/blob/c8249a3f7a40404c74628cf4686960563414c544/src/index.ts#L737-L783)
when it sees OIDC. Only `warm` may use this combination. Keep it out of release workflows.

1. Run `bash __READER_SCRIPT__ install` on both paths, in `verify` and in bridge shards. This
   step unsets the OIDC request variables before downloading and verifying the pinned Linux CLI.
   It installs Determinate Nix with the shared `EXTRA_CONF` and exits without logging in.
   The job still has its granted permissions. A step cannot revoke job-wide OIDC.
2. Only authenticated readers run `bash __READER_SCRIPT__` in a separate step. The helper rejects
   a nonempty hook or failed query before the first login and checks again afterwards. It supports
   both Nixd login spellings, checks the exact substituter, and exports only `NIX_CONFIG` with
   delimiter checks. Start with an empty `NIX_CONFIG` and only `cache.nixos.org` configured.

Never print OIDC credentials or copy a netrc, token or Nix state into an artifact.

## Installer limitations

During preflight, inspect the locked inputs and VM tests for these dependencies. The helper
omits two features of the installer Action on both validation paths, in `verify` and in shards.

- **GitHub inputs.** The helper leaves Nix `access-tokens` unset. Fetches may hit unauthenticated
  API limits or fail for private inputs. The default [`GITHUB_TOKEN`][token] covers only the
  workflow repository. Inputs from another private repository need separately authorized access.
  Keep those fetches out of untrusted jobs.
- **KVM.** The helper leaves `/dev/kvm` permissions unchanged. NixOS VM tests in `nix flake check`
  may fail or run slowly without acceleration. During approved testing, verify that the test
  user can read and write `/dev/kvm` on each target runner. Run affected VM tests on both paths.

The checker requires an exact `EXTRA_CONF`. If either dependency is unmet, keep the existing
validation job and propose a separately reviewed integration. Before enabling the cache in the
target repository, use an approved test repository to exercise installation, input fetching,
the cold path, writer upload and authenticated verification.

[token]: https://docs.github.com/en/actions/concepts/security/github_token

## Integrate the job pair

Merge [the snippet](../assets/cached-cold-job-pair.yml.snippet) under `jobs` in an approved
validation workflow. Set `__OWNER__` and `__REPO__` to the literal repository identity.
Reuse `__CACHE_VAR__`, `__READER_SCRIPT__` and the verified pins from the writer. Rename the
`check` job family consistently, including anchors and `needs`. Retain the existing stable check
display name on the aggregate. Use `permissions: {}` at workflow level with explicit job grants.
Omit workflow-level `env` and `defaults`. Scope any build variables to reviewed build steps.
Exclude release tags, privileged events and untrusted reusable callers at the trigger boundary.

Share checkout, Nix settings and all test/build steps by anchor. Replace the sample flake check
with project validation. Keep identical systems on both paths. Exclude other cache actions,
credential setup, untrusted earlier steps, inherited secrets and dynamic environment names.
The authenticated path checks for a fresh hosted runner before installation. The cold path must
have no environment and `id-token: none`. Set `substituters = https://cache.nixos.org` and an
empty hook, and reject flake-supplied extra substituters. Remove prior cache wrappers only after
reviewing their other behavior.

The cached condition requires the switch, matching repository and the same-repository PR guard.
It excludes tags and checks the actual event, including the caller event for reusable workflows.
Review the caller and branch separately. Never tolerate failed validation with `continue-on-error`.
The cold condition negates the entire expression. Use `always()` for aggregation and accept only
`success/skipped` or `skipped/success` from the named dependencies. Test both-skipped,
both-successful, cancellation and failure. Keep auth errors visible. A failed cached job never
silently retries on a cold runner. Disable the switch explicitly for a subsequent cold run.

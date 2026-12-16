# Reader integration

Install [the reader](../assets/flakehub-reader.sh.template) as specified in the
[writer procedure](writer-workflow.md). It rejects a nonempty hook or failed config query before
and after login, supports both Nixd login spellings, checks the exact substituter, and exports
only `NIX_CONFIG` with delimiter checks. Require a clean token-free initial `NIX_CONFIG`.
Never print OIDC credentials or copy a netrc, token or Nix state into an artifact.

Merge [the snippet](../assets/cached-cold-job-pair.yml.snippet) under `jobs` in an approved
validation workflow. Set `__OWNER__` and `__REPO__` to the literal repository identity.
Reuse `__CACHE_VAR__`, `__READER_SCRIPT__` and the verified pins from the writer. Rename the
`check` job family consistently, including anchors and `needs`. Retain the existing stable check
display name on the aggregate. Use `permissions: {}` at workflow level with explicit job grants.
Exclude release tags, privileged events and untrusted reusable callers at the trigger boundary.

Share checkout, Nix settings and all test/build steps by anchor. Replace the sample flake check
with project validation. Keep identical systems on both paths. Exclude other cache actions,
credential setup, untrusted earlier steps, inherited secrets and dynamic environment names.
The authenticated path checks for a fresh hosted runner before installation. The cold path must
have no environment and `id-token: none`. Set `substituters = https://cache.nixos.org` and an
empty hook, and reject flake-supplied extra substituters. Remove prior cache wrappers only after
reviewing their other behavior.

The cached condition requires the switch, matching repository and the same-repository PR guard.
The cold condition negates the entire expression. Use `always()` for aggregation and accept only
`success/skipped` or `skipped/success` from the named dependencies. Test both-skipped,
both-successful, cancellation and failure. Keep auth errors visible. A failed cached job never
silently retries on a cold runner. Disable the switch explicitly for a subsequent cold run.

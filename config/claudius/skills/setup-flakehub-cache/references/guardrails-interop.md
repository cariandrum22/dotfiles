# Protected audit gate and guardrails interop

The current `setup-github-guardrails` credential checker rejects `id-token: write` outside
`release_environments`. Unknown keys may also invalidate its policy. Never add cache environments
to that list, bypass the existing gate or silently edit its checker. Propose this **separate**
protected-input extension to the owner for human review before enabling cache identities.

```json
{
  "cache_writer_environments": ["flakehub-cache-writer"],
  "cache_reader_environments": ["flakehub-cache-reader"]
}
```

Require disjoint sets, zero secrets, no release or deployment steps, restricted job permissions
and the trusted writer location. Allow writer only on protected default push and dispatch.
Reader may use pull_request, merge_group, push, schedule, workflow_call and workflow_dispatch
with empty hook, issuer/repository isolation, fork guard and reviewed caller ancestry. Preserve
the existing PR and release checks. Require both checkers to pass positive and negative tests.
Keep the integration blocked until the incompatibility is resolved.

## Installation plan

- Copy [the checker](../assets/flakehub-cache-check.py.template) to `scripts/flakehub-cache-check.py`
  and [the policy](../assets/flakehub-cache-policy.json.template) to `.github/flakehub-cache-policy.json`.
  Use the same branch, repository, variable and reader path as the templates. Fill
  `__READER_SHA256__` and `__WRITER_SHA256__` from `sha256sum` of the reviewed final reader script
  and writer YAML. Protect these inputs with independent review. Never recompute accepted hashes
  from an untrusted change during CI.
- Materialize [the tests](../assets/test-flakehub-cache.py.template) as
  `scripts/test-flakehub-cache.py` with the standard rendered pair fixture (keep the sample
  `check` IDs, even when deploying a bridge) beside them at
  `scripts/cached-cold-job-pair.yml.snippet`. Pin trusted Python 3.15+, mikefarah yq v4 and
  actionlint. Run `python3 -I scripts/test-flakehub-cache.py` at the repository root. If
  `python3 --version` reports an older interpreter, use `python3.15` explicitly for both
  the tests and the gate.
- Propose `python3 -I scripts/flakehub-cache-check.py` (no arguments) for `CI - Lint` through
  `setup-nix-flake`. Use protected checker and policy versions independent of the candidate
  checkout. No OIDC or secrets. Fail on exit 1 for violations and 2 for incomplete input,
  missing tools, invalid JSON/YAML, duplicate keys or zero workflows. Never gate on `--preflight`.
- For closure-based SBOM/VEX, require the separate [INV-FH-11 regression](sbom-release-boundary.md)
  on each affected output and platform. Protect the resolver, generator, test inputs and comparison
  command. A static workflow check cannot establish equality of generated documents.

The checker enforces the supplied job shapes and exact guard expressions. It reserves
`*-cached`, `*-cold` and their unsuffixed aggregate ID. Use a dedicated workflow for each
`shared-store` or `prepare` pair and its shards. The checker matches the entire shard import
script, including command order, and binds upload and download names to the producer digest.
Push triggers for readers must filter branches explicitly. Keep workflow-level `env` out of
workflows containing cache jobs. Treat inherited `write-all` and `id-token: write` as OIDC
grants. Keep auto-login installers out of every such job except protected `warm`, including
jobs with no environment and release jobs. The checker rejects dynamic environments and
unverifiable `uses` including local paths. Review affected integrations before adoption.
It cannot establish hosted trust, inspect arbitrary commands inside a pinned remote Action, or
prove service-side denial of writes. Independently review transitive actions, local scripts,
branch rules, job overrides and the live negative tests.

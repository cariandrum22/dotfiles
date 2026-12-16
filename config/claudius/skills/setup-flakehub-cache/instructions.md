# Setup FlakeHub Cache

Use only on explicit request. Work from the intended Nix flake repository root.

`setup-flakehub-cache [components=preflight,writer,reader,shared-store,audit-gate] [prefix=<ENV_PREFIX>]`

With no components, run **preflight only**. Return the report and proposed changes in the conversation.
Leave the checkout, store, workflows and hosted settings untouched. A prefix alone changes only the
variable name to check. Reject unknown or repeated arguments and empty component lists.
Use a prefix matching `[A-Z][A-Z0-9_]*` outside the reserved `GITHUB_` namespace. By default uppercase
the repository name, replace punctuation with underscores and prepend `CI_` if the resulting
variable would start with a digit, underscore or `GITHUB_`. The only
enable value for `<PREFIX>_FLAKEHUB_CACHE` is `enabled`.

## Ownership

| Surface | Owner | Handling here |
|---|---|---|
| `flake.nix` skeleton, `CI - Lint`, default GHA cache | `setup-nix-flake` | Diagnose cache misses. Propose minimal source changes for approval. Route lint edits to its owner. |
| Naming, permissions, pins, `credential-contexts.json` | `setup-github-guardrails` | Follow [guardrails interop](references/guardrails-interop.md) for a separate reviewed change. |
| Builds for shipment, attestations, draft releases and Binding Record | `setup-release-provenance` | Report violations only. Preserve the [release boundary](references/sbom-release-boundary.md). |
| Local gitleaks and commitlint hooks | `setup-local-quality-loop` | Review existing `.gitleaks.toml` or use the scanner defaults. |
| `flakehub-cache.yml`, `flakehub-reader.sh`, cache environment design and `flakehub-cache-check.py` | `setup-flakehub-cache` | Create, integrate and verify the selected components. |

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

Hosted changes always require explicit prior approval of the exact commands. Present current state,
delta, timing, verification and rollback for environments, branch rules, repository variables,
OIDC `use_immutable_subject` and `sha_pinning_required`. File approval never grants hosted approval.
Without that authorization return a read-only plan. Never authorize releases, attest, publish,
dispatch runs or decide policy exceptions as part of this skill.

## Components

Run preflight first, then only selected components in the order below. For missing prerequisites
report the blocker and the next change to propose. Keep the switch off pending verification.

1. **preflight**. Read the [trust model](references/trust-model.md) and
   [Nix audit](references/nix-cacheability-audit.md). Use a trusted PATH with Bash, gh, jq,
   Python 3.15+ and mikefarah yq v4. The audit prefers `python3.15` and falls back to `python3`.
   The checker requires 3.15+ in both cases. An older interpreter means the audit is incomplete
   (exit 2). Confirm the local checkout matches the intended owner/repository.
   Run [the read-only audit](scripts/verify-hosted-flakehub-settings.sh) with
   `bash "$SKILL_DIR/scripts/verify-hosted-flakehub-settings.sh" OWNER/REPO PREFIX` where
   `SKILL_DIR` is the absolute directory containing this skill. Do not execute project code.
   Record local HEAD and differences from the hosted default. Report blocked, unknown and verified
   items separately, with file/job locations, credential overlaps, branch matrix, warm-plan,
   proposed changes and rollback. Keep secret names in the private report only.
   For Nix closure SBOM/VEX generators include the INV-FH-11 assessment below. During preflight
   report the evidence needed and proposed integration without running the generator.
2. **writer**. Require effective default-branch protection, FlakeHub App access, isolated environments
   and verified trust. Follow the [writer procedure](references/writer-workflow.md) to render the
   [workflow](assets/flakehub-cache.yml.template). Include the [reader helper](assets/flakehub-reader.sh.template)
   even for writer-only setup because `verify` needs it. Run a full-history scan before any Nix
   import. Only `warm` may write. Verify the remote NAR hash of each selected output.
3. **reader**. Require an existing or simultaneously selected writer. Use the
   [reader procedure](references/reader-integration.md) and [job pair](assets/cached-cold-job-pair.yml.snippet)
   in selected validation workflows. Use the helper's credential-free installer on both paths and
   in `verify`. Keep automatic installer login out of all OIDC jobs except `warm`. Forks and
   disabled runs take the unauthenticated cold path.
4. **shared-store**. For 10+ shards or isolated Tier-0 consumers, adapt the paired reader with the
   [signed bridge template](references/shared-store-bridge.md). Require an approved producer and
   keep every shard free of OIDC, secrets and publishing steps.
5. **audit-gate**. Propose a separate protected change following
   [guardrails interop](references/guardrails-interop.md). Materialize the
   [checker](assets/flakehub-cache-check.py.template) and [policy](assets/flakehub-cache-policy.json.template).
   Run the [regression tests](assets/test-flakehub-cache.py.template) on disposable fixtures first.
   Require the gate on the protected lint path only after reconciling both checks.

## INV-FH-11 — Preserve package identity

For every Nix closure SBOM/VEX consumer, including signed bridge consumers, follow
[the release boundary and regression procedure](references/sbom-release-boundary.md).
Propose the [deriver resolver and comparison tool](assets/flakehub-sbom.py.template) or equivalent
integration in the existing generator. Resolve missing `Deriver:` locally before classifying a
`store-object`. Stop on ambiguity. Require identical complete SBOM and VEX documents from cold
and missing-Deriver cache runs before enabling that path. Keep release workflow changes with
their owner. If there is no such generator, record the scope checked and why this does not apply.

## Completion

Show files changed, exact pins, protections still needed and verification evidence. Distinguish
static and local tests from live runs. Include same-repository PR, fork, merge group, switch off,
failed scan, missing remote hash and cold rebuild cases. Report anything untested. Re-evaluate the
plan for idempotence. Never infer a cache hit or release qualification from a green static check.

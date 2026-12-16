# Trust model and preflight

Use read-only GitHub requests. The helper enumerates paginated environments, deployment policies,
protection rules, environment secret names, repository variable and secret names, OIDC subject
settings, SHA enforcement, default branch, classic protection and active rules. It then inventories
local workflows and composite actions. Exit 1 identifies writer blockers and 2 indicates incomplete
input. Exit 0 still requires review of all findings and the external trust evidence below.

| Event | Environment and token | Permitted work |
|---|---|---|
| Protected default push or dispatch with switch enabled | `history` has no OIDC, `warm` has writer OIDC, `verify` has reader OIDC | Scan all refs, build approved targets, check remote hashes |
| Same-repository PR, merge group, ordinary branch CI | Reader OIDC only if authorized, otherwise cold | Validation only |
| Fork PR, foreign repository or disabled switch | No environment, `id-token: none` | Cold validation with only `cache.nixos.org` |
| Release tag, deployment or final evidence | No cache identity | Follow the [release boundary](sbom-release-boundary.md) |
| `pull_request_target`, `workflow_run`, comments or unverified callers | No cache identity | Keep untrusted input away from credentials |

For public repositories assume forks. Keep the fork guard for private and internal repositories too.
Verify GitHub plan support for enforceable environments and deployment restrictions. Check that
private store content can be shared with **every** intended reader. Inventory store inputs for
sensitive source, generated keys, logs, credentials and restricted dependencies. Confirm FlakeHub
App installation for the exact repository, plan entitlement, organization, cache visibility and
allowed producers with the administrator. Never infer these from OIDC availability.

Inspect actual required reviews/checks, bypass actors, force pushes and deletions. A ruleset can
mark a branch protected while doing nothing beyond scheduling a review bot. Require at least
one approving review and one named required status check. The helper combines classic protection
and active branch rules, reporting the maximum required approvals and the union of check names.
Push restrictions, a zero-approval PR rule and empty check lists are insufficient. Confirm the
checks actually validate the intended revision and inspect bypasses separately. A solo maintainer
without independent review must keep writing disabled. Record any exception request for a separate
policy decision. This skill grants no waiver.

Protect workflow files, local actions, scanner
configuration, reader, checker, policy, warm-plan, lockfiles and every trust-bearing script.
Run required policy checks from trusted code independent of candidate edits.

Require two dedicated environments with zero secrets. Writer has a single custom deployment
branch rule matching the default branch exactly and no tag rules. Reader uses `deployment: false`,
which still allows environment secrets. Check for incompatible custom deployment protection rules.
Do not share either with `release`, `production`, `staging` or deployment identities.

Use actual `sub_claim_prefix`, `use_immutable_subject` and custom claim keys. Derive both subjects
including `:environment:flakehub-cache-reader` and `:environment:flakehub-cache-writer` where the
subject template includes the environment. Check the effective AWS trust conditions, GCP workload
identity mappings, Azure federated identities and signing policies, including wildcards, for **denial**
of both identities. Review audience, workflow ref, repository ID, owner and event restrictions.
Changing subject format can invalidate existing cloud roles. Plan that migration separately.

OIDC availability is job-wide. A PR can change its workflow or run arbitrary commands. Empty hooks
prevent automatic uploads only. Verify the service-side write boundary independently before
granting any untrusted job a token. If denied writes cannot be established, keep that event cold or
use a trusted isolated producer with credential-free consumers. A repository variable controls
routing and cannot revoke an issued credential. Check for organization or environment overrides
and existing names before enabling. Treat missing evidence as a blocker.

See [GitHub environment behavior](https://docs.github.com/en/actions/how-tos/write-workflows/choose-what-workflows-do/deploy-to-environment)
and [FlakeHub access control](https://docs.determinate.systems/flakehub/cache/).

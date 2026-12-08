# Setup Release Provenance

Set up evidence for the release-binding gate: a release workflow that builds
one artifact from the tagged commit and attests its build provenance with a
GitHub artifact attestation, a check that binds that attestation to the
source revision and configuration the verification evidence was produced
for, and a per-release binding record that the release decision cites.

## Principles

- This skill installs a workflow, a check script, and a record format. It
  authorizes no release, changes no Claim status, and qualifies no route.
  Its output is files, check results, and open items.
- Provenance is evidence for the release-binding gate. It is not
  qualification of a toolchain and not a Claim: it says which workflow built
  which bytes from which commit, and nothing about whether the code at that
  commit has a property.
- Every human decision field stays `TODO(user)`: who reviewed the binding,
  the limits of their independence, and the release decision. The release
  decision is recorded with `/decision-record`, never by this skill.
- Work by a tool or an AI system, including this skill and the check it
  installs, is evidence. It is not a human review and not a decision.
- A release procedure the project already has (under `.agents/skills/`,
  `.claude/skills/`, or `docs/`) wins. Follow it, report the differences, and
  do not edit it.
- The release workflow and `scripts/release-binding-check.sh` select what is
  checked, so they are protected inputs. Propose them, and any later change
  to them, as a separate change for human review, never in the same change as
  a release or as the code being released.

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

## What It Creates

| Path | From | Notes |
| --- | --- | --- |
| `.github/workflows/release.yml` | [release.yml.template](assets/release.yml.template) | protected input |
| `scripts/release-binding-check.sh` | [release-binding-check.sh.template](assets/release-binding-check.sh.template) | protected input |
| `docs/releases/<version>/binding.md` | [release-binding.md.template](assets/release-binding.md.template) | one per release, when a release is prepared |

## Steps

### 1. Inspect repository state

Inspect before editing:

- existing workflows that publish releases, packages, or images, and any
  existing attestation or signing step
- project-owned release procedures and `docs/releases/`
- whether the repository is public; for a private or internal repository,
  ask whether the account is on a plan that supports artifact attestations
  there (see [provenance.md](references/provenance.md)). If it is not, stop:
  this route produces no provenance for it.
- the build command, the artifact file name, and the settings that select or
  alter the meaning of the source (target, features, profile, compiler)
- whether Claim records (`docs/claims/`) or qualification trials
  (`docs/qualification/`) exist; their verified identity is what a release
  is bound to

If a release workflow already exists, do not replace it. Report what it
lacks against the template (separate build job without signing
permissions, release environment, SHA-pinned attestation step, configuration
file, draft release) and present a change plan.

### 2. Add the release workflow

Create `.github/workflows/release.yml` from the template and fill:

- `__TARGET__`: the release target name (`Release - <Target>`)
- `__BUILD_COMMAND__`: the build command; it must use the
  `RELEASE_CONFIG_*` values. It does not copy the result: the next step does
- `__BUILT_PATH__`: the file the build command writes, such as
  `target/<target triple>/release/<binary>`. The "Copy artifact to dist"
  step copies it to `dist/__ARTIFACT_NAME__` and fails when it is missing
- `__ARTIFACT_NAME__`, `__TARGET_TRIPLE__`, `__FEATURES__`, `__PROFILE__`
- `__COMPILER_VERSION_COMMAND__`: a command printing the production compiler
  identity on one line, such as `rustc --version`

Add a `RELEASE_CONFIG_*` entry for every other setting that can change the
meaning of the built code. Resolve every `uses:` SHA again with
`gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha` before
writing it. Do not write a SHA from memory. Run `actionlint` on the result.

Then report the repository settings this workflow relies on, which belong to
`/setup-github-guardrails` (its step "Propose the release environment and
tag ruleset"): a `release` environment with required reviewers
and deployment limited to `v*` tags, and a tag ruleset that restricts who can
create those tags.

### 3. Add the binding check

Copy the check to `scripts/release-binding-check.sh` and make it
executable. Run it once against the first draft release, or against any
published artifact with an attestation, and report the output. See
[release-binding.md](references/release-binding.md) for the arguments, the
configuration digest, and what each failure means.

### 4. Record the verified configuration digest

For each Claim record or trial that a release will rely on, compute the
configuration digest of the verification run it cites, as
[release-binding.md](references/release-binding.md) describes, and record
it as `Verified configuration digest` (the Claim's "Verified identity", or
the trial's "Scope and configuration"). Use the settings that run actually
used, read from its log or configuration; if they are not recorded, list
the gap and leave the field `TODO`. Never compute it from the release
workflow's values to make the digests agree.

### 5. Prepare a binding record for a release

Before the tag is created, compare the commit to be tagged with the
`Source revision` of the Claim record or trial. If they differ, stop and
report: either the verified commit is tagged, or the verification is run
again at the commit to be tagged and recorded, after the tag and before the
binding record (see "Binding to the tagged commit" in
[release-binding.md](references/release-binding.md)).
Do not create or move the tag yourself unless the user asks.

When the user prepares a release, create
`docs/releases/<version>/binding.md` from the template, replacing every
`__VERSION__` with the release tag name (such as `v1.2.3`, as the workflow
sees it in `github.ref_name`). Copy the verified
source revision and the configuration digest from the Claim record or the
trial the user names; if neither records them, list the gap and leave the
fields `TODO`. When the source record's digest differs from the release
configuration's, leave `Configuration difference basis` as `TODO(user)` and
report the two paths of "When the configuration differs" in
[release-binding.md](references/release-binding.md); write `none: identical`
only when the digests are equal. Run the check, paste its complete output,
and leave the review and decision fields `TODO(user)`.

### 6. Finish cleanly

Summarize:

- files created or updated, and existing workflows left unchanged
- repository settings still needed (environment, tag ruleset, required
  reviewers)
- every open item: `TODO(user)` fields, missing verified identities, and
  check failures
- that the release decision is recorded with `/decision-record`, citing the
  binding record, the Claim records, and any exception

## Important Notes

- Never edit the verified identity, the configuration digest, or the
  workflow to make the check pass. A failure is recorded as it is.
- A pass shows that the attested bytes came from the verified commit and
  configuration through the expected workflow. It does not show that the
  build is reproducible, that a Claim holds, or that the release may
  proceed. Say so in every summary.
- The binding is one of the inputs of the release decision. The decision
  record must also cite the Claim status for this identification and any
  exception; see [release-binding.md](references/release-binding.md).

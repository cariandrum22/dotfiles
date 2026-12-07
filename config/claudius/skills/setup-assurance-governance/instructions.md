# Setup Assurance Governance

Add assurance-oriented collaboration rules to a repository whose baseline
governance documents already exist.

**This skill takes no arguments.**

## Goal

Create or fill gaps in:

- `.github/pull_request_template.md` (assurance sections)
- `.github/ISSUE_TEMPLATE/invariant_proposal.yml`
- `.github/ISSUE_TEMPLATE/adr_proposal.yml`
- `.github/ISSUE_TEMPLATE/claim_reassessment.yml`
- `.github/ISSUE_TEMPLATE/assurance_exception.yml`
- `docs/adr/README.md`
- `docs/invariants.md`
- `CONTRIBUTING.md` (assurance-relevant changes section)

## Principles

- This skill installs record formats and contributor rules. It creates no
  Claim, decides no exception, and qualifies no tool.
- The repository's adopted principles and standards govern. The templates
  restate none of their requirements; they give the decisions and the
  evidence a place to be recorded.
- Forms request or record. A decision belongs to the person who holds the
  relevant authority and is recorded where the project keeps its decisions.
- Generic collaboration policy belongs in `/setup-repository-baseline`.
  Hosted enforcement belongs in `/setup-github-guardrails`.
- Use `/adr`, `/add-invariant`, and `/check-tcb` for the day-to-day work that
  these formats support.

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

## Steps

### 1. Inspect repository state

Check that the baseline exists: `CONTRIBUTING.md` and
`.github/pull_request_template.md`. If either is missing, stop and recommend
`/setup-repository-baseline` first.

Inspect before editing:

- existing pull-request template sections
- existing issue forms and `.github/ISSUE_TEMPLATE/config.yml`
- an existing ADR directory (`docs/adr/`, `docs/adrs/`, `docs/decisions/`,
  `adr/`) and its conventions
- an existing invariant or property register
- project-owned procedures under `.agents/skills/` or `.claude/skills/`

If the repository already carries its own ADR conventions, invariant
register, or agent procedures, treat them as project-owned. Report the
differences from this skill's templates and default to `skip`. Do not edit
files that the project marks as protected inputs.

### 2. Extend the pull-request template

Append the sections of
[pull_request_assurance.md.template](assets/pull_request_assurance.md.template)
that the existing template lacks. This is a change to an existing file:
report missing assurance fields and ask the user before changing it.

Keep the existing summary, verification, and risk sections. Do not duplicate
a section that already asks for the same information under another heading;
report the overlap instead.

### 3. Add issue forms

Create each form only when no equivalent exists:

- `.github/ISSUE_TEMPLATE/invariant_proposal.yml` from
  [invariant_proposal.yml.template](assets/invariant_proposal.yml.template)
- `.github/ISSUE_TEMPLATE/adr_proposal.yml` from
  [adr_proposal.yml.template](assets/adr_proposal.yml.template)
- `.github/ISSUE_TEMPLATE/claim_reassessment.yml` from
  [claim_reassessment.yml.template](assets/claim_reassessment.yml.template)
- `.github/ISSUE_TEMPLATE/assurance_exception.yml` from
  [assurance_exception.yml.template](assets/assurance_exception.yml.template)

The forms reference the labels `invariant`, `adr`, and `assurance`. List the
labels that do not exist yet. Create them only when the user asks and `gh` is
available and authenticated.

Ask the user whether the repository is public before adding
`claim_reassessment.yml` and `assurance_exception.yml`. For a public
repository, confirm that the user wants these records in public issues.

### 4. Add the ADR directory

If no ADR directory exists, create `docs/adr/README.md` from
[adr-README.md.template](assets/adr-README.md.template).

If one exists, keep its conventions and report only what the README does not
state: when to record an ADR, that an ADR is not an approval, and how a
superseded decision is marked.

### 5. Add the invariant register

If no register exists, create `docs/invariants.md` from
[invariants.md.template](assets/invariants.md.template). Leave the table
empty. Do not invent example rows that could be read as adopted invariants.

If a register exists, do not change its rows or columns.

### 6. Extend `CONTRIBUTING.md`

Report whether `CONTRIBUTING.md` already covers separation of specification
changes, producer and reviewer disclosure, and the limits on assurance
statements. Ask the user before changing it. When approved, merge the missing
parts of
[CONTRIBUTING-assurance.md.template](assets/CONTRIBUTING-assurance.md.template).

### 7. Finish cleanly

Summarize:

- which files were created and which were updated
- which existing project-owned conventions were left unchanged
- which labels are still missing
- which follow-up remains: CODEOWNERS entries for protected paths, required
  checks, and branch protection belong to `/setup-github-guardrails`

## Important Notes

- This skill must be idempotent. Running it again must not duplicate
  sections, forms, or register rows.
- Installing these formats is not evidence that the repository satisfies any
  requirement. Say so if the user asks for a status summary.
- Do not fill in a decision reference, a Claim status, or an approval on
  anyone's behalf.

# Setup Assurance Governance

Add assurance-oriented collaboration rules to a repository whose baseline
governance documents already exist. The `base` component installs the
pull-request fields, issue forms, ADR directory, invariant register, and
contributor rules, and is always set up. Opt-in components add scaffolding
for verification evidence.

## Principles

- This skill installs record formats, check scripts, and contributor rules.
  It creates no Claim, decides no exception, approves no acceptance input,
  and qualifies no tool. Its output is files, candidates, and open items.
- Every human decision field (who decided, when, under which authority) stays
  `TODO(user)`. Never fill one from inference, and never mark a candidate as
  reviewed.
- Keep what produced an artifact apart from who reviewed it. Work by a tool
  or an AI system, including this skill, is evidence; it is not a human
  review and not a decision.
- The repository's adopted principles and standards govern. The templates
  restate none of their requirements; they give the decisions and the
  evidence a place to be recorded. A project supplies its own requirement
  references in the `TODO(user)` fields.
- A procedure the project already has for the same purpose (under
  `.agents/skills/`, `.claude/skills/`, or `docs/`) wins. Follow it, report
  the differences, and do not edit it.
- Files that select which checks run, and the manifest of protected inputs,
  are protected inputs. Propose a change to them only as a separate, clearly
  labeled change for human review, never in the same change as the work they
  are used to check.
- Installing a format or passing a check is not evidence that a property
  holds and is not a qualification of a toolchain.
- Generic collaboration policy belongs in `/setup-repository-baseline`.
  Hosted enforcement belongs in `/setup-github-guardrails`. Claim records
  belong to `/claim` (`docs/claims/`), decision records to
  `/decision-record` (`docs/decisions/`). Use `/adr`, `/add-invariant`, and
  `/check-tcb` for the day-to-day work that these formats support.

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

## Components

| Component | Creates | Procedure |
| --- | --- | --- |
| `base` (always) | `.github/pull_request_template.md` assurance sections, four issue forms, `docs/adr/README.md`, `docs/invariants.md`, `CONTRIBUTING.md` section | Steps 2–7 below |
| `protected-inputs` | `docs/assurance/protected-inputs.sha256`, `scripts/protected-inputs-check.sh` (identity check; `--changed-since` fails a change that mixes protected inputs with other files), hook, CI steps | [protected-inputs.md](references/protected-inputs.md) |
| `effect-boundaries` | `docs/assurance/effect-boundaries.md` | [effect-boundaries.md](references/effect-boundaries.md) |
| `assumptions` | `docs/assurance/assumptions.md` | [assumptions.md](references/assumptions.md) |
| `spec-examples` | `docs/assurance/spec-examples/<spec>.md` | [spec-examples.md](references/spec-examples.md) |
| `negative-controls` | `docs/assurance/negative-controls.txt`, `scripts/negative-controls-check.sh`, hook, CI step | [negative-controls.md](references/negative-controls.md) |
| `ci` | `.github/workflows/ci-assurance.yml` (`CI - Assurance`, jobs `Protected Inputs` and `Negative Controls`) when no workflow runs these gates; otherwise a proposed merge. Each job is added once its gate has entries | [ci.md](references/ci.md) |

Templates of `base` are in `assets/`; those of the other components are in
`assets/<component>/`.

## Steps

### 1. Inspect repository state and select components

Check that the baseline exists: `CONTRIBUTING.md` and
`.github/pull_request_template.md`. If either is missing, stop and recommend
`/setup-repository-baseline` first.

Inspect before editing:

- existing pull-request template sections
- existing issue forms and `.github/ISSUE_TEMPLATE/config.yml`
- an existing ADR directory (`docs/adr/`, `docs/adrs/`, `adr/`, or
  `docs/decisions/`) and its conventions. `docs/decisions/` is not an ADR
  directory when it holds a `DEC-*.md` file or a `README.md` with an
  `## Authority functions` section: it belongs to `/decision-record`.
- an existing invariant or property register
- existing assurance records, manifests of protected or approved inputs, and
  negative-control lists
- project-owned procedures under `.agents/skills/` or `.claude/skills/`

If the repository already carries its own ADR conventions, invariant
register, or agent procedures, treat them as project-owned. Report the
differences from this skill's templates and default to `skip`. Do not edit
files that the project marks as protected inputs.

The components other than `base` are opt-in. If the user passed
`components=...`, use that list and reject unknown names. Otherwise report
which components look applicable (verification routes, gate scripts, effect
paths, or specifications exist) and ask. Set up only what the user confirms.

### 2. Extend the pull-request template

Append the sections of
[pull_request_assurance.md.template](assets/pull_request_assurance.md.template)
that the existing template lacks. This is a change to an existing file:
report missing assurance fields and ask the user before changing it. Drop the
lines that name a record of a component that is not set up.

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

If no ADR directory exists (a `docs/decisions/` of `/decision-record` does
not count; see Step 1), create `docs/adr/README.md` from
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
changes, producer and reviewer disclosure, protected inputs, and the limits on
assurance statements. Ask the user before changing it. When approved, merge
the missing parts of
[CONTRIBUTING-assurance.md.template](assets/CONTRIBUTING-assurance.md.template),
dropping bullets for components that are not set up.

### 7. Set up each selected component

Follow the reference of each selected component from the table above. Each
reference says what the skill drafts as candidates and what only the user can
fill in.

### 8. Gates that wait for user input

Some gates fail closed until a person supplies their inputs. They stay
failing; never fill an input to make one pass. Install the check, and defer
what would make its failure block other work:

| Gate | Fails until | Defer until then |
| --- | --- | --- |
| `protected-inputs` | the manifest has entries and the repository variables are set | the local hook and the CI job (a pull request after the first entries are merged), then the required status check ([protected-inputs.md](references/protected-inputs.md)) |
| `negative-controls` | the list has at least one approved control | the pre-push hook and the CI job (the change that adds the first approved controls), then the required status check ([negative-controls.md](references/negative-controls.md)) |
| Bounded checks and model checks with per-harness or per-model assumption records (`/setup-kani`, `/setup-tlaplus-lint`) | no record contains `TODO(user)` | the required status check |

A CI job that already runs such a gate (an existing workflow, or a Kani or
TLA+ job whose assumption records are still open) fails until then; report
its failure as pending user input, naming the inputs it waits for. A result produced while an
assumption record is still `TODO(user)` is not evidence: its bounds and
preconditions are unstated. A trial or Claim that cites it records the
gate as failing and the record as open, and does not count the run as a
pass.

### 9. Finish cleanly

Summarize:

- which files were created and which were updated
- which existing project-owned conventions were left unchanged
- which labels are still missing
- every open item: `TODO(user)` fields, candidates awaiting review, gaps the
  component procedures reported, and checks that fail pending user input
- which follow-up remains: CODEOWNERS entries for protected paths, required
  checks, and branch protection belong to `/setup-github-guardrails`

## Important Notes

- This skill must be idempotent. Running it again must not duplicate
  sections, forms, register rows, manifest entries, or controls.
- Installing these formats is not evidence that the repository satisfies any
  requirement. Say so if the user asks for a status summary.
- Do not fill in a decision reference, a Claim status, a classification of a
  connection, a review of an example, or an approval on anyone's behalf.
- Never add entries to `docs/assurance/protected-inputs.sha256`, except in
  an unmerged proposal pull request that only the acceptance authority
  merges ([protected-inputs.md](references/protected-inputs.md)), and never
  regenerate it to make a failing check pass.

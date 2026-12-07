# Claim

Draft and check Claim records, and find assurance statements that no Claim
backs. A Claim names a piece of software or a model, a property it is said
to have, and the conditions and configuration under which it is said to
have it.

`$ARGUMENTS` selects the mode:

- `new "<statement>"` drafts `docs/claims/CLM-NNN-<slug>.md`.
- `check [CLM-NNN | <base>..<head>]` checks one record, all records, or all
  records against a change.
- `audit-statements [<paths>]` lists assurance statements and their backing.
- With no argument, run `check` on all records.

## Authority and limits

- This skill drafts and reports. It never sets or changes a Claim status,
  never records a criticality determination, an approval of acceptance
  inputs, an exception, or a release, and never fills a `TODO(user)` field
  from inference. Those are decisions of the person who holds the authority,
  recorded with `/decision-record`.
- What you produce, including a review, is evidence. It is not a human
  review and not independent of the person who directed the work. Record
  yourself under "Produced by".
- A passing check shows that records are complete in form, that their
  references resolve, and that names agree between a Claim's status history
  and its decision records. It does not show that a Claim holds, that its
  evidence supports it, that a status was decided correctly, that the person
  named holds the authority, or that they wrote the decision record. Anyone
  can type a name; tying a record to its decider needs signed commits or
  required review by the holders (`/setup-github-guardrails`).
- If the repository carries its own claim procedure (`.agents/skills/`,
  `.claude/skills/`, or `docs/claims/README.md`), that copy governs. Follow
  it and do not edit it.
- The check script, once installed in a repository, selects which checks run
  and is a protected input. Propose installing or changing it as a separate
  change for human review, never in the same change as a record it checks.
- A change to a specification, an approved statement, or another acceptance
  input is proposed separately from the implementation or proof it accepts.

## Locate the convention

1. Read `docs/claims/README.md`. If `docs/claims/` does not exist, propose
   creating it with [claims-README.md.template](assets/claims-README.md.template)
   and ask before creating it.
2. Read `docs/invariants.md`, `docs/adr/`, `docs/decisions/` and
   `docs/assurance/protected-inputs.sha256` if they exist.

## Mode: new

1. Restate the statement as one sentence naming the implementation or model,
   the property, and the conditions. If the statement is ambiguous, present
   the readings and let the owner choose.
2. Search `docs/claims/` for a record of the same property and scope. If one
   exists, report it and stop. A different source revision, configuration or
   scope of an existing Claim is a new identification; report it and ask
   whether to draft a new record.
3. Take the next unused `CLM-NNN`; never reuse a number. Copy
   [claim.md.template](assets/claim.md.template) to
   `docs/claims/CLM-NNN-<slug>.md`.
4. Fill what the repository shows: scope, governing specification, route,
   obligations and their locations, verified identity, the chain of
   connections with an honest basis for each link, assumptions, protected
   inputs with their SHA-256, negative controls, watch paths.
5. Answer the four criticality questions in
   [criticality.md](references/criticality.md) and write a proposed
   classification with reasons. Leave `Determination` as `TODO(user)`.
6. Leave `Status: Draft` and the status history empty. Leave every
   `TODO(user)` field for the person who decides.
7. Run `check` on the new record and report its open items.

## Mode: check

1. Run the check from the repository root. Use the repository's own copy at
   `scripts/claim-record-check.py` if it exists; otherwise run
   [claim-record-check.py.template](assets/claim-record-check.py.template)
   with Python 3.15 or newer:

   ```sh
   python3 <script> [CLM-NNN | <base>..<head>]
   ```

   Add `--require-claims` where the project requires Claim records to exist,
   and `--fail-on-reassess` where a gate must stop on records to reassess.
   Exit 1 means findings; exit 2 means nothing was checked.

   Each status-history row that records a decision must cite one existing
   decision record that names this CLM id (Subject or Related records), has
   the same decider and date as the row, and exercises the function that
   `docs/decisions/README.md` marks with `#@claim-status-function`. Without
   that line the function check is OPEN, not passed; ask the user to add it.

   With `<base>..<head>` (committed content from the merge base; a shallow
   clone or a missing revision is exit 2) it also reports a record deleted
   in the range, or renamed so that its id has no record, as an ERROR:
   records are kept even when Suspended or Withdrawn. A rename that keeps
   the id is a NOTICE naming both paths. A Status changed without a new
   history row, edited or removed earlier rows, and a new row dated before
   the last earlier row are ERRORs. It does not compare row dates with
   commit dates: those come from the committer's clock, change on rebase,
   and a decision can precede the commit that records it.
2. Report every `ERROR`, `OPEN`, `ASSUMED` and `REASSESS` line. Group them by
   record.
3. Add what the script cannot judge, as a listing without verdicts:
   - an Active record whose verified identity does not match the release
     under discussion
   - a not-critical determination without reasons against all four questions
   - an assumed link that the record relies on for an end-to-end property
   - a record touched by the change, with the decision that reassessment
     needs from the acceptance authority
4. For local work, also inspect staged, unstaged and untracked records, and
   say which changes the comparison did not include.

## Mode: audit-statements

Follow [statement-audit.md](references/statement-audit.md). Report
candidates; do not rewrite any text.

## Report

Finish with: the mode and inputs, the findings, the records drafted with
their paths, what was not read or could not be determined, and the decisions
that remain with a person.

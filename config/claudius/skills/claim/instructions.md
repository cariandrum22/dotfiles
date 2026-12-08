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
   obligations and their locations, verified identity (with the
   `Verified configuration digest` that `/setup-release-provenance`
   describes, or `n/a: <reason>` when releases are not bound), the chain of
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

   The template is in `assets/` of the directory this `instructions.md` was
   loaded from. If you cannot read or run files there (a sandbox limited to
   the workspace), do not work around it: print the command, with that
   path, for the user to run, or propose copying the script to
   `scripts/claim-record-check.py` as a protected input in its own change.

   Add `--require-claims` where the project requires Claim records to exist,
   and `--fail-on-reassess` where a gate must stop on records to reassess.
   Exit 1 means findings; exit 2 means nothing was checked. Fenced code
   blocks and comments are not read; a repeated field or section is an
   ERROR. Every path a record relies on (Governing specification, Location,
   Evidence, Path) is written in backticks and must be an existing regular
   file; the Governing specification and a protected-input Path cell hold
   exactly one `` `path` `` and nothing else. Write a URL as an autolink
   (`<https://...>`); it is not read as a path.

   Each protected input's SHA-256 must match the file and, when
   `docs/assurance/protected-inputs.sha256` exists, its manifest entry. While
   the manifest has no entries yet (before the first entries are approved),
   an unlisted input of a Draft record is OPEN; for any other status, and
   once the manifest has entries, an unlisted input is an ERROR.

   Each status-history row that records a decision must cite one existing
   decision record that names this CLM id (Subject or Related records), has
   the same decider and date as the row, and exercises the function that
   `docs/decisions/README.md` marks with `#@claim-status-function`. Without
   that line the function check is OPEN for a Draft record and an ERROR
   otherwise; ask the user to add it. A recorded criticality determination
   must cite a decision record that names the CLM id and the same decider.

   With `<base>..<head>` (a shallow clone or a missing revision is exit 2)
   every check reads the files committed at `<head>`, written to a temporary
   directory: the working tree, uncommitted changes and the checked-out
   branch do not affect the result. Records are matched by CLM id, so
   a delete and re-add or a move keeps the id's history. An id with no
   record at `<head>`, including the last record deleted, is an ERROR:
   records are kept even when Suspended or Withdrawn. A rename that keeps
   the id is a NOTICE naming both paths. A Status changed without a new
   history row, edited or removed earlier rows, and a row dated before the
   row above it are ERRORs. It does not compare row dates with commit dates:
   those come from the committer's clock, change on rebase, and a decision
   can precede the commit that records it.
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

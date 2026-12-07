# Decision Record

Draft a record of a decision made by a person who holds an authority, or
check that existing decision records are complete.

`$ARGUMENTS` selects the mode:

- `new "<title>"` drafts `docs/decisions/DEC-YYYY-MM-DD-<slug>.md`.
- `check [DEC-YYYY-MM-DD-<slug>]` checks one record or all of them.
- With no argument, run `check`.

## Authority and limits

- This skill drafts and reports. The decision text, the authority function
  exercised, the person deciding and the date are written by that person or
  copied from their own words, never inferred. Leave them as `TODO(user)`
  until the user supplies them, and say who supplied them.
- A draft is not a decision. Do not present it as one, and do not change a
  Claim status, grant an exception or authorize a release because a draft
  exists.
- What you produce, including a review or a summary of evidence, is
  evidence. Record it under "Evidence considered" with producer kind
  `AI system`. It is not a human review and not independent of the person
  who directed it.
- The holder check compares names only. It shows that a record's decider
  is listed as a holder of its function. It cannot show that the person
  holds that authority in fact, or that they wrote or agreed to the record;
  anyone can type a name. That needs signed commits or required review of
  `docs/decisions/` by the holders; propose it with
  `/setup-github-guardrails`.
- If the repository carries its own decision procedure
  (`.agents/skills/`, `.claude/skills/`, or `docs/decisions/README.md`),
  that copy governs. Follow it and do not edit it.
- The check script, once installed in a repository, is a protected input.
  Propose installing or changing it as a separate change for human review.

## Decision record or ADR

An ADR (`/adr`, `docs/adr/`) explains why a design was chosen and which
alternatives were rejected. It approves nothing. A decision record states
that a person, exercising one named authority, decided something about an
identified subject. A decision may cite an ADR as evidence. When the user
asks to "record a decision", ask which of the two is meant if the content
does not make it clear.

## Locate the convention

1. Read `docs/decisions/README.md`. If `docs/decisions/` does not exist,
   propose creating the README from
   [decisions-README.md.template](assets/decisions-README.md.template) and
   ask before creating it.
2. The README lists the project's authority functions under
   `## Authority functions`, one line each: `- <function>: <holder>[, <holder>]`,
   and marks the function that changes Claim statuses with
   `#@claim-status-function <function>`. If a function, a holder, or that
   line still holds `TODO(user)`, stop and ask the user to supply them; do
   not choose them.

## Mode: new

1. Ask for, or take from the user's message, the function exercised, the
   subject, the decision, who decided and the date. Copy what the user gives;
   leave the rest as `TODO(user)`.
2. One record covers one function. If the user describes several decisions
   (for example, accepting a Claim and authorizing a release), draft one
   record each and cross-reference them.
3. Copy [decision.md.template](assets/decision.md.template) to
   `docs/decisions/DEC-YYYY-MM-DD-<slug>.md`, dated with the decision date.
   If the date is unknown, use a placeholder name and say that it must be
   renamed once the date is given.
4. Fill "Evidence considered" from the records the decision relies on: Claim
   records, check output, reviews, ADRs. Name who or what produced each item.
5. Fill "Review and independence" from facts. When one person produced or
   directed the work, reviewed it and decides, say so; that is not an
   independent approval, and recording the overlap does not replace a
   protection or a review that is missing.
6. For an exception, fill every field of the "Exception" section, including
   the expiry and what happens at expiry. An exception changes no Claim
   status and does not make evidence exist.
7. Under "Not decided here", name the decisions under other functions that
   this one does not make.
8. Run `check` with `--allow-open` and report the open items.

## Mode: check

1. Run the check from the repository root. Use the repository's own copy at
   `scripts/decision-record-check.py` if it exists; otherwise run
   [decision-record-check.py.template](assets/decision-record-check.py.template)
   with Python 3.15 or newer:

   ```sh
   python3 <script> [--allow-open] [DEC-YYYY-MM-DD-<slug>]
   ```

   Without `--allow-open`, any `TODO` fails the check; use that form in a
   hook or CI. Exit 1 means findings; exit 2 means nothing was checked.
   `Decided by` must be written exactly (case-sensitive) as a holder of the
   record's function in the README, and a function a record uses must not
   have a `TODO(user)` holder. Function names are compared ignoring case.
2. Report every `ERROR` and `OPEN` line, grouped by record.
3. Add what the script cannot judge, as a listing without verdicts:
   - a record described as independently reviewed while the reviewer
     produced, directed or decided the work
   - an exception whose expiry has passed, with the deployments it covered
   - a Claim status change in `docs/claims/` with no matching record here

## Report

Finish with: the mode, the records drafted or checked with their paths, the
findings, what was not read, and every field that remains for a person.

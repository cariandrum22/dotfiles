# ADR

Draft an Architecture Decision Record, or compare a change with the ADRs that
already exist.

The skill arguments select the mode:

- `new "<short title>"` drafts one ADR.
- `check [<base>..<head>]` compares a change with the existing ADRs.
- With no argument, run `check` on the current change.

## Authority and limits

- An ADR preserves why a design was chosen under the constraints of the time
  and why the alternatives were rejected. It is not an approval. Writing or
  finding an ADR never authorizes an exception, a release, or a statement that
  a property is verified. To record an approval, an exception, or another
  exercise of authority, use `decision-record`.
- You produce a draft or a report. A person decides. Do not set a status that
  records a decision (`Accepted`, `Approved`, `Superseded`) unless the user
  tells you that the decision was made and by whom.
- What you produce, including a drafted ADR or a `check` report, is evidence.
  It is not a human review and not independent of the person who directed the
  work.
- Do not invent a reason for selection or rejection that the decision makers
  did not give. Record the gap as an open question instead.
- If the repository carries its own ADR procedure, that copy governs. Look for
  `.agents/skills/check-adr/SKILL.md`, `.claude/skills/check-adr/`, and
  `docs/adr/README.md`. Follow them, and do not edit them as part of this work.

## Locate the convention

1. Find the ADR directory: `docs/adr/`, `docs/adrs/`, `adr/`, or
   `docs/decisions/`. `docs/decisions/` belongs to `decision-record` when it
   holds a `DEC-*.md` file or a `README.md` with an `## Authority functions`
   section; then it is never an ADR directory, so never write an ADR there.
   If none exists, propose `docs/adr/` and ask before creating it.
2. Read its README and two recent ADRs. Reuse the repository's numbering,
   file naming, headings, and status vocabulary.
3. If the repository has no convention, use [adr.md.template](assets/adr.md.template)
   and name the file `NNNN-short-title.md` with the next unused number.

## Mode: new

1. State the decision in one sentence and name its scope: the crate, module,
   boundary, or route it concerns.
2. Search the existing ADRs by path, type name, invariant ID, and the terms
   used for the chosen and rejected alternatives. If an ADR already covers the
   decision, report it and stop. If the new decision replaces one, draft the
   new ADR and list the cross-references that the old one needs; leave the old
   ADR's status change to the person who decides.
3. Under "Why", state the specific constraint that determined the choice.
4. For each rejected alternative, state the conditions under which it would be
   viable and which of those conditions could not be met here.
5. Fill "References" with the requirement, invariant IDs, Claim IDs, pull
   request, and previous ADRs that the decision touches.
6. For a departure from the project's design principles, also identify the
   isolated crate or module, the alternative verification, and the affected
   invariants. Link the scope and results of that verification from the
   invariant register when the project has one.
7. For a verification route other than the project's default, complete
   [verification-route.md](references/verification-route.md) as well.
8. Avoid copying procedures or API lists into the ADR. Link to the code and
   manifests, which remain the source of truth for the current implementation.
9. Leave the status as `Proposed`. Report the file path, the open questions,
   and the decision that a person still has to make.

## Mode: check

1. Fix the comparison. For a pull request, compare the merge-base of the
   target branch and the submitted head with that head. For local work, also
   include staged changes, unstaged changes, and untracked files, and report
   them separately. Include the old paths of deleted or moved files. State
   what could not be compared.
2. Read the change for differences in:
   - the meaning of publicly exposed types and evidence
   - dependencies between crates, modules, or services
   - authority to execute effects
   - handling of snapshots, revocation, and consistency
   - correspondence between specification and implementation
   - the verification route or the scope of a proof
   - use of an isolated crate or another escape hatch
3. For an internal reorganization that preserves boundaries and properties,
   determine whether it entails a new design decision at all.
4. Search the ADRs by changed path, old and new names, invariant ID, and
   alternative names. If only a rename broke a reference, report where to fix
   it and keep the historical name and rationale intact.
5. Classify each item as exactly one of:
   - Explained by an existing ADR
   - New ADR required
   - New decision supersedes a previous ADR
   - Design decision unchanged
   - Insufficient evidence for a determination
6. Cite the supporting diff hunk and ADR path for each item. Where the record
   is insufficient, name the reason that needs to be documented.
7. For changes to protected specifications or acceptance criteria, state
   whether a recorded human decision exists, with its reference, or
   "Unconfirmed".

## Report

Finish with:

- the revisions compared and the scope of the working-tree inspection
- one line per item with its classification and evidence
- ADRs drafted or proposed, with paths
- what was not read or could not be determined
- the decisions that remain with a person

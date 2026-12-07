# Auditing assurance statements

An assurance statement is any text that tells a reader, directly or by
implication, that the software has a correctness or security property. Treat
it as supported only when an Active Claim covers that property for the
version the text describes, and the text carries the limits a reader needs:
scope, assumptions, exclusions. Text plainly framed as a hypothesis, or a
test result that stays within what the test observed, is not an assurance
statement.

This audit reports candidates. It does not rewrite, delete or approve text.

## 1. Choose the paths

Use the paths given. Otherwise search the tracked documentation, README
files, release notes and changelogs, security and design documents, package
metadata (descriptions, keywords), and source comments.

## 2. Search

Run from the repository root, with the paths after `--`:

```sh
git grep -n -I -i -w -E \
  '(verified|verifiably|proven|proved|provably|formally|guarantee[sd]?|secure[sd]?|security|certified|audited|correct by construction|tamper[- ]?proof|memory[- ]safe|bulletproof|cannot fail|impossible to)' \
  -- <paths>
```

`-w` keeps matches to whole words on every platform; `\b` is not portable
across `git grep` builds. Whole-word matching misses derived forms such as
"unverified" or "securely"; add them, the project's own terms, and the
claim words of the languages its documents are written in.

## 3. Classify each hit

Read the surrounding paragraph. For each statement, report one of:

- **Not an assurance statement**: negation, hypothesis, plan, a quoted
  requirement, a test result within its scope, or an unrelated sense of the
  word ("secure the cable").
- **Backed**: cites a Claim that is `Active`, for the version the text
  describes, covering the property stated. Then check that the text carries
  the Claim's scope, assumptions and exclusions, and discloses any limit of
  independence or procedural protection the Claim records.
- **Backed by a Claim that is not Active**: name the Claim and its status.
  A Draft, Suspended or Withdrawn Claim supports no statement that the
  property is established.
- **No Claim cited**: name the closest Claim record by property, if any,
  without asserting that it covers the statement.
- **Undetermined**: say what is missing.

Cite file and line for every item. Do not judge whether the property is
true.

## 4. Say what the search cannot find

State in the report that this audit does not find:

- implied statements that use none of the searched words ("no one can
  forge a token", "zero-trust", "bank-grade")
- text in other languages, images, diagrams, PDFs, generated or vendored
  files, and untracked or ignored files
- material outside the repository: websites, sales and security-review
  documents, issue trackers, chat, published package pages
- statements made before a Claim was suspended or withdrawn, in releases
  already distributed

A clean result means no candidate was found in the paths searched with the
terms used. It does not mean the project's statements are accurate.

# Persist a standing directive

## Establish scope

Identify what the user wants future work to do, when it applies, who may read it, and any explicit
exceptions. Distinguish an adopted rule from a proposal, a quoted instruction, or a one-time
workaround. Leave dated events in the session record. If the user asks only for an assessment, stop
after the proposal.

## Choose a destination

Check confidentiality before selecting a file. Consider every reader of the destination, including
agents that share a directory or fall back to another agent's instructions.

- **Private or uncertain** — Keep the instruction out of public changes, examples, logs, and build
  inputs. Use an authorized local overlay outside the checkout, such as `rules.private/` in the
  user's configuration directory. Require a private directory and owner-only files (`0600`). If the
  audience is unclear or cannot be isolated, ask for clarification without quoting the sensitive
  text. Do not spread a private rule to other agents.
- **Project only** — Update the project's maintained standard, decision record, runbook, or tracked
  agent instructions within its approved visibility. Follow the project's amendment process.
- **Shared and public** — Locate the authorized source checkout for the shared configuration. Use
  the user's configured location or a previously confirmed checkout. Verify that its distribution
  module references the tracked `config/claudius/rules/INDEX.md` or its parent directory. If the
  checkout is missing or ambiguous, ask for its location and defer the edit. Never create a rules
  collection relative to an unrelated working directory. Write the reusable principle in English in
  that checkout's `config/claudius/rules/` and register it once in `INDEX.md`. Exclude names,
  internal identifiers, and identifying combinations of details. If the principle depends on
  sensitive context, keep it private.

## Reconcile and verify

1. Search the authorized sources for the same requirement and its exceptions. Leave an equivalent
   rule unchanged. Amend a partial match in place. Resolve conflicts against the user's stated scope
   and ask about any remaining ambiguity before replacing guidance.
2. Make the smallest authorized change during this task. Edit the source and preserve unrelated
   sections. Leave generated files and global instruction files untouched. When approval is
   required, present the exact proposed change privately to an authorized reader.
3. Re-read the result as a repeat request. Confirm that the rule has one authoritative location,
   references resolve, and a second pass would make no changes. In the selected source checkout,
   check `git status --short`, `git diff --check`, new files, and the staged diff, then run the
   relevant checks. For private changes, verify access and exclusion from version control and build
   inputs without printing contents.
4. Report whether the rule was recorded, already present, or awaits approval. Disclose only details
   permitted for the audience. Obtain separate authorization for publication or wider distribution.

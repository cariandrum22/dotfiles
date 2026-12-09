# Check TCB

Inspect a change for effects on the trusted computing base (TCB), on approved
specifications and acceptance criteria, and on the conditions under which
verification runs. Report what needs a human decision.

The skill arguments may give `<base>..<head>`. Without it, use the pull request's
target branch and submitted head, or the baseline named in the request.

## Authority and limits

- This skill reports. It does not approve a change, an exception, or a
  release, and it does not record anything as approved.
- If a protected item needs correction, propose the change. Do not relax a
  specification, an expected value, a lint, or a check on your own authority.
- Your report is evidence for a person's decision. It is not a human review,
  and it is not independent of the person who directed the work.
- If the repository carries its own procedure, that copy governs and is
  itself a protected input. Look for `.agents/skills/check-tcb/SKILL.md` and
  `.claude/skills/check-tcb/`. Follow it, do not edit it, and report any
  difference between it and the baseline version as a finding.

## Fix the scope of the comparison

Limit the review to one bounded context and its boundaries. Read and report
effects on dependencies without extending the work into edits to another
context.

1. For a pull request, obtain the base SHA of the actual target branch and
   the head SHA of the submitted branch. Distinguish the submitted head from
   CI's temporary merge commit. For local work, use the baseline specified in
   the request and the current `HEAD`. If the baseline is unknown, inspect the
   local changes only and record that the pull request as a whole is
   unchecked.
2. When both commits are readable, run this at the repository root with the
   confirmed SHAs as `base` and `head`. Record the reason if the merge-base
   cannot be obtained.

   ```sh
   git rev-parse HEAD
   merge_base=$(git merge-base "$base" "$head") &&
     git diff --find-renames --name-status "$merge_base" "$head" -- &&
     git diff --find-renames --unified=5 "$merge_base" "$head" --
   ```

3. If the checkout differs from the submitted version, read the relevant file
   at that version with `git show "${head}:<path>"` (braced, because zsh
   reads `$head:` followed by a letter as a modifier).
4. For local work, also check `git diff --cached --find-renames --`,
   `git diff --find-renames --`, and
   `git ls-files --others --exclude-standard`, and read the relevant untracked
   files. Report findings on uncommitted work separately from the commit diff.
5. For a distribution without Git metadata, identify the patch supplied and
   its scope.

## Identify the protected inputs

Read the project's own list first: `AGENTS.md`, `docs/README.md`, the
invariant register, and any CI gate that names protected paths. Where the
project names none, treat these as protected:

- specifications and properties subject to acceptance, such as `specs/`
- the invariant register and adopted invariants
- proof statements and the definitions they reference
- embedded contracts: `requires`, `ensures`, and the predicates they call
- expected values, oracles, and acceptance checkers
- the parts of CI and of agent skills that select which checks run
- the record of the approved identities of the items above

## Determine what changed

| Review target | What to check in the diff |
| --- | --- |
| Specifications, invariant register, embedded contracts | Removal of invariants, weakened `ensures`, strengthened `requires`, added assumptions, replaced acceptance criteria or expected values. Compare whether the old and new versions admit the same counterexamples. |
| Ports, shell, adapters, dependencies, features | New or expanded effects, bypasses of boundary checks, additional external operations or privileges, and the effect of new direct or transitive dependencies, build scripts, and procedural macros. |
| Proofs, lints, CI, agent skills | Addition or relocation of `unsafe`, FFI, `sorry`, `admit`, `assume`, `external_body`, or new axioms; lint relaxation; narrowing of check scope, features, target, or execution conditions; removal of verification itself. |

- Read additions and deletions, both paths of a rename, and the affected
  callers.
- If a predicate, helper function, or theorem used by a contract changes,
  compare which inputs and results the old and new versions allow, even when
  the `ensures` line itself is unchanged.
- Identify the acceptance criteria in the trusted baseline version, not in
  the submitted version. Account for checks that the submitted version itself
  excludes.
- Check whether a specification or acceptance-input change is mixed into the
  same change as the implementation or proof it is used to accept. Report the
  mix as a finding.
- Distinguish a term used in explanatory prose from a change to execution or
  to proof assumptions.

## Report

State:

- the SHAs compared, the scope of the working-tree inspection, and any
  material that was not read
- for each finding: the old and new paths or symbols, the meaning before and
  after the change, the affected invariants or Claims, and a reference to the
  human decision record, or "Unconfirmed"
- checks that could not run, had no defined command, or failed
- who or what produced the change and this report

An empty findings list means that nothing was found in the scope inspected.
It does not mean that the change is approved or that the TCB is unchanged
outside that scope.

# Negative controls for acceptance checkers

The `negative-controls` component of `/setup-assurance-governance`. Templates
are in `assets/negative-controls/`.

A checker that has never been seen to reject anything may accept everything.
A negative control is a known-bad input run through a checker, with the
diagnostic the checker must give. The gate passes only when every control is
rejected for the intended reason.

## What the setup creates

- `docs/assurance/negative-controls.txt` from
  [negative-controls.txt.template](../assets/negative-controls/negative-controls.txt.template),
  with no controls. The gate fails until the user adds controls; see
  "Hooks and CI" for when to wire the hook and the required check.
- `scripts/negative-controls-check.sh` from
  [negative-controls-check.sh.template](../assets/negative-controls/negative-controls-check.sh.template),
  made executable.
- A pre-push hook and a CI step (below).

If either file exists, inspect it and ask before changing it. Both are
protected inputs: list them as candidates for the protected-inputs manifest.

## Entry format

```text
<id> | <checker it controls> | <expected diagnostic> | <command>
```

The command runs with `bash -c` from the repository root, so it may use
pipes. The expected diagnostic is fixed text that must appear in the
combined output. Run each control against a copy or a fixture; the gate does
not restore files a command changes.

## Drafting candidate controls

List each acceptance checker in the project (proof acceptance, model
checking, harness runs, expected-state tests, the protected-inputs check,
dependency and lint gates that a Claim relies on) and propose candidate
controls for it. Typical kinds:

- a semantic mutant: a deliberately wrong rule change that must invalidate an
  obligation or an acceptance example
- a missing obligation: a required theorem, harness, model, or case removed
- stale or edited generated output
- a prohibited assumption: an unapproved axiom, a placeholder proof, an
  admitted lemma, an unbounded or inadequately bounded check
- wrong state, missing or duplicate cases, invalid phase or order evidence
- a wrong source or artifact identity (for example, a tampered protected
  input for the protected-inputs check)

Write candidates in the summary, with the fixture or script they would need,
and mark them as candidates. Add them to the list only after the user
approves each one; the user also decides the expected diagnostic. Do not
write fixtures that exercise a checker the project does not run.

## Gate behavior

The gate fails, and says that nothing was checked where that applies, when:

- the list is missing or lists no controls
- `NEGATIVE_CONTROLS_TIMEOUT` (seconds per control, default 300) is not a
  positive whole number
- a line is malformed, an id is invalid or repeated, or a field is empty
- a command exits 0: the checker accepted a known-bad input
- a command does not finish within the limit; the gate stops it and the
  processes it started. A timeout is not a rejection
- a command cannot run (exit 126 or 127) or is killed by a signal
- a command exits non-zero without the expected diagnostic

## What a pass shows and does not show

A pass shows that each listed checker rejected each listed bad input with
the expected diagnostic, in this run. It does not show that the checker
rejects every bad input, that it accepts good ones, or that the list covers
every kind of defect that matters. Keep the known-valid runs (the ordinary
gate on accepted evidence) as the positive counterpart, and keep both.

When a control starts to pass (exit 0), report the checker as unable to
detect that defect. Do not delete the control, change its expected
diagnostic, or raise the time limit to make the gate pass; those are changes
to a protected input and need a separate, reviewed change.

## Hooks and CI

Controls can be slow, so the gate runs in CI and, if the user asks, at the
`pre-push` stage. Do not add it at the `pre-commit` stage.

The gate fails while the list has no controls, as the protected-inputs check
fails while its manifest has no entries. Treat it the same way:

- Do not wire the pre-push hook while the list is empty; it would fail every
  push. Propose it together with the first approved controls, or later in a
  change of its own.
- Add the CI job in the same change as the first approved controls,
  together with the hook, not before: an empty list makes it fail on every
  pull request. A project whose workflow already runs the gate keeps it;
  report that failure as pending user input, not as a defect. Do not
  propose the job as a required status check until the list has at least
  one approved control and one run on the actual runner has passed.
- Never add a placeholder or trivially rejected control to turn the gate
  green; a control the user did not approve is not a control.

- Path A: [pre-push-hooks.nix.template](../assets/negative-controls/pre-push-hooks.nix.template),
  which needs `mkHookWithStages` from `/setup-local-quality-loop components=git-hooks`.
- Path B: [pre-push-hooks.yaml.template](../assets/negative-controls/pre-push-hooks.yaml.template).
  Tell the user to run `pre-commit install --hook-type pre-push`.
- CI: the `ci` component creates or merges the `Negative Controls` job of
  `CI - Assurance`; see [ci.md](ci.md). Without it, propose
  [ci-steps.yml.template](../assets/negative-controls/ci-steps.yml.template)
  for the job that builds the checkers, as its own change, and ask before
  changing the workflow.

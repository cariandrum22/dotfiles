# Specification example records

The `spec-examples` component of `/setup-assurance-governance`. The template
is [spec-examples.md.template](../assets/spec-examples/spec-examples.md.template).

## Create the records

Ask the user which specifications govern Claims, or list the candidates
found (specification directories, theorem statement files, contract
annotations) and ask. For each confirmed specification without a record,
create `docs/assurance/spec-examples/<spec>.md` from the template, where
`<spec>` is a short lowercase name of the specification. Keep existing
records and their rows.

## Draft candidate examples

Read the specification and the requirement it cites. Propose candidate
examples in each table, each with status `candidate`:

- accepted cases the requirement clearly allows, including ones a strict
  implementation might wrongly reject
- rejected cases the requirement clearly forbids
- boundary cases at every numeric limit, size, expiry, and version edge
- failure histories for operations that span several steps
- challenges: small wrong changes to a rule that some example or obligation
  should catch

Trace each candidate to a requirement line. Where the requirement is
silent or ambiguous, write the question in the summary instead of choosing
an answer. Do not derive expected outcomes from the implementation or from
a proof; that would test the specification against itself.

Never mark an example `reviewed`, never fill the review table, and never
tick a box in the embedded-specification checklist. Those are the
requirement owner's and reviewer's acts.

## Report

List for the user, per specification:

- no rejected example, or no boundary example (flag these first: a
  specification checked only on accepted cases may forbid nothing)
- no accepted example
- examples still `candidate`
- "Agreed meaning" items marked "not stated"
- assumptions without a review row
- an embedded specification with unticked checklist items
- challenges without a matching negative control

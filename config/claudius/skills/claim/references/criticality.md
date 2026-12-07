# Criticality questions

Use these questions to draft the four assessment fields of a Claim record
and a proposed classification. The determination itself is a decision of
the person who holds the acceptance authority. Write the proposal as a
proposal; leave `Determination` as `TODO(user)`.

The project's adopted standard governs. If it asks different questions,
answer those and report the difference.

## The four questions

Answer each one with facts from the repository and say where they come from.

| Field | Question |
| --- | --- |
| Harm | If the property fails, who is harmed and how badly: money, data, safety, legal position, other people's systems? |
| Irreversibility | Can the consequence be undone, and at what cost? Is a wrong effect visible before it is final? |
| Adversarial reachability | Can an attacker, or any untrusted input, reach the decision? Through which interfaces, with what privileges? |
| Shared-dependency impact | How many products, services or Claims depend on this component, so that one failure spreads? |

## Decisions that always need an explicit assessment

Some kinds of decision always get a written assessment, even when the
answer looks obvious: who may do what, how delegated authority is narrowed,
who may read what, and who may change what. If no determination is recorded
for such a decision, treat it as critical.

## Scope of the assessment

Assess the whole path from interpreting the input to committing and
executing the effect, including bypasses: administrative, migration,
restoration and direct data-store paths. A component left outside the scope
needs the same reasons as a not-critical determination.

## Writing the proposal

- Propose `critical` when any answer shows serious, irreversible or
  adversarially reachable harm, or harm that spreads through shared use.
- Propose `not critical` only with a reason against each of the four
  questions.
- How hard or costly evidence would be to obtain, and how much evidence
  exists today, do not bear on the answer. Nor does the product's maturity
  or a label such as pilot or preview.
- Name what would change the answer under "Reassess determination when".

## What a determination does not do

A not-critical answer, a missing Claim or a narrower scope leaves the
consequences as they are, and so leaves the obligations that follow from
them. To change a determination, record a new one; do not edit the old.

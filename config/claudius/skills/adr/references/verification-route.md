# ADR for an alternative verification route

Use this checklist when an ADR proposes a verification route other than the
project's default, or proposes that an embedded specification govern a Claim.

The project's adopted verification standard and toolchain qualification
record govern. This file lists what such an ADR is expected to cover so that
gaps are visible; it restates no requirement. If the adopted edition in the
project asks for more or for something different, follow that edition and
report the difference.

## What the ADR identifies

| Item | Question the ADR answers |
| --- | --- |
| Obligation | Which obligation or unmet guarantee does the route discharge? |
| Guarantee boundary | What does the route establish, and what does it leave outside? |
| Specification | Which specification governs, and where is it held? |
| Proof target | What exactly is verified: which source, backend, settings? |
| Source correspondence | How is the verified code shown to be the code that ships? |
| Trusted dependencies | Which translators, solvers, models, and axioms are trusted? |
| Compatibility | Which language subset, targets, and features are supported? |
| Owner and maintainers | Who maintains the route and its pins? |
| Maintenance cost | Proof repair, review effort, CI time, specialist dependency |
| Migration cost | What changes in existing code, proofs, and evidence? |
| Measurable advantage | What is better, measured on the same API and obligations? |

A route is not justified by a small mirror implementation passing. Ask for a
comparison on the actual production slice.

## When an embedded specification would govern

An embedded specification is written in the notation of a tool that verifies
the source directly and is carried in or compiled with that source. The ADR
shows how each of these is to be established for the case:

1. Semantic independence: the meaning is stated from the requirement and is
   reviewable without reading the implementation.
2. Independent specification validation: validated against the requirement
   as a specification, apart from the proof.
3. Amendment control: a change to it is identifiable as a specification
   change and reviewed separately from implementation and proof changes.
4. Requirements traceability: each item traces to a requirement and each
   requirement in scope to the items that express it.
5. Correspondence with production code: the verified code is the production
   code, accounting for specification-only and erased code.

## What the ADR does not do

- It qualifies no tool or configuration. Qualification is a separate recorded
  decision with its own gates.
- It establishes no Claim and changes no Claim status.
- It lowers no assurance requirement. A gap that remains needs its own risk
  decision for the affected release.

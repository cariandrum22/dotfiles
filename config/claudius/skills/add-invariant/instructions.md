# Add Invariant

Turn the requirement in `$ARGUMENTS` into one invariant and record it in the
project's invariant register.

## Authority and limits

- A person owns the meaning of requirements, specifications, contracts, and
  expected values. Register a requirement that a person has defined. This
  skill never establishes or changes that meaning: return a candidate row and
  the points that need a decision.
- What you produce, including a review or a proposed row, is evidence. It is
  not a human review and not independent of the person who directed the work.
- Do not change an existing specification, contract, or expected value to
  make a check pass.
- The register (`docs/invariants.md`) is a protected input. Propose a new or
  changed row as a separate change for human review, never in the same change
  as the implementation, test, or proof that it is used to check.
- Recording a check as executed requires the target revision and the result.
  A row without evidence is unverified, whatever the implementation looks
  like.
- If the repository carries its own procedure, that copy governs. Look for
  `.agents/skills/add-invariant/SKILL.md` and `.claude/skills/add-invariant/`.
  Follow it, and do not edit it as part of this work.

## Locate the register

Find the register, usually `docs/invariants.md`. Read its column layout, its
update rules, and whether its existing rows are illustrative or adopted. If
the repository has no register, stop and report that; `/setup-assurance-governance`
creates one.

## Steps

1. Identify the source of the requirement and the single bounded context,
   crate, or module responsible for it. If another context consumes the
   result, identify the evidence passed across the boundary and its scope of
   validity.
2. Write one sentence that names the subject, the assumptions, and what holds
   before and after the operation. For a revocation requirement, for example,
   name the reference snapshot or epoch and the authorization outcome that is
   forbidden.
3. Give one input or transition that would violate the sentence. If you
   cannot, the sentence is not yet an invariant.
4. If an ambiguous requirement yields different decisions, present the
   alternatives for a person to select. Do not pick one silently.
5. Search the register for the same property. If the meaning matches an
   existing row, point to its ID. If a person revises the scope of the same
   property, keep the ID, and identify the scope of the earlier evidence and
   what needs re-verification. Assign an unused `INV-NNN` to an independent
   property. Never reuse a retired ID.
6. Choose the enforcement layer in the project's stated order. Where the
   project states none, prefer: types, formal proof, property or differential
   tests, lint or CI, review conventions.
   - Use types when they can prevent an invalid value from being constructed.
   - Consider formal proof for preservation across transitions for all inputs.
   - For property or differential tests, state the range of generated inputs
     and what the results are compared against.
   - Use lint or CI for constraints that can be detected mechanically.
   - Use a review convention where human judgment remains necessary.
   Report why a lower layer was chosen and what remains unverified.
7. Fill the columns in the register's own order. Give enough information to
   locate the check again, such as the file and the theorem or test name.
   Mark verification artifacts that do not yet exist as "Planned" and the
   status as "Unverified".
8. Where one property needs several methods, state what each one covers. A
   property that extends across a boundary, such as delivery to an external
   service, is a separate row.

## Report

Finish with the ID, the target, the chosen layer, what is verified, what is
unconfirmed, and any decision that remains with the specification owner.

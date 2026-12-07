# Gates, evidence, and the gate skills

The project's adopted qualification procedure governs. This file names the
gates generically so that records and reports use the same keys. If the
project's procedure defines different gates or asks for more, follow it and
map its identifiers to these keys in `docs/qualification/README.md`.

## Gate keys

| Key | What must be shown | Evidence that counts |
| --- | --- | --- |
| `exact-source` | The verified artifact was generated from the actual product source and configuration, not from a copy | regeneration log at a recorded source revision; list of reachable items and intended model boundaries; a check that fails on stale or hand-edited generated files |
| `meaning` | The independent specification says what the requirement means | a person's review of the specification: named obligations, accepted and rejected cases, preconditions, arithmetic ranges, panic and termination scope |
| `proof-validation` | The proofs or checks the claim needs are present and accepted with no unapproved assumption | build log; axiom or assumption audit; comparison of protected statements and their definitions with a trusted copy; a run of an independent checker |
| `boundaries` | Assumptions at the edges of the route hold for the claim | claim-specific evidence for codecs, input construction, dependency models, commit atomicity, cancellation, and recovery; executable assertions on expected state; observed schedule or phase boundaries where relevant |
| `negative-controls` | The route and its acceptance checker reject what they must reject | expected failures for semantic mutants, missing obligations, stale output, and prohibited assumptions; the acceptance checker rejecting invalid evidence; known-valid controls that still pass |
| `maintenance` | The route survives realistic change | executed specification-change and dependency or toolchain-update exercises with measured proof repair, review effort, CI time, and unresolved assumptions |
| `independent-reproduction` | Someone else can reproduce the results and judge their boundary | a person who neither produced nor directed the results reproduces them from documented inputs and records their assessment of the guarantee boundary |
| `release-binding` | The verified source and configuration are the ones released | match of verified source, configuration, build inputs, provenance, and artifact identifiers; treatment of each configuration difference that can affect the property |

A gate that does not apply needs a recorded reason. That reason, and the
classification of a gate as rerun, carried forward, or newly required when a
route is requalified, belong to the decision record, not to the skill.

## Statuses reported by `check`

| Status | Meaning |
| --- | --- |
| `ok` | The field is filled, the path exists, or the recorded value matches the repository |
| `missing` | A required field is empty or `TODO`, or a referenced path does not exist |
| `stale` | An input digest or a pinned tool version no longer matches the repository |
| `open` | A field reserved for a person (review, decision) is still `TODO(user)` |
| `external` | The evidence is a URL or sealed record outside the repository; not checked |
| `none` | No trial of the route names this gate |

None of these is a verdict. `ok` on every line means the records are complete
and consistent with the repository. It does not mean the route is qualified.

## What the gate skills provide

Each of these skills installs a gate whose output can be evidence in a trial.
None of them qualifies its tool, and none of them closes a gate on its own.

| Skill | Provides | Does not provide |
| --- | --- | --- |
| `/setup-rust-lint` (`base`) | an exact toolchain pin in `rust-toolchain.toml` and `--locked` builds; the production compiler identity for `exact-source` and `release-binding` | regeneration of extracted models, detection of stale generated files, build provenance |
| `/setup-rust-lint` (`no-std`, `crate-deps`, `deny`) | evidence that the core builds without `std`, that crate dependencies follow the declared allow-list, and that dependencies pass the advisory and source policy | evidence about the meaning of the code or about correspondence with a specification |
| `/setup-lean-lint` (base) | a warnings-as-failures build of the default targets on the version pinned in `lean-toolchain` and `lake-manifest.json` | any statement about which theorems must exist |
| `/setup-lean-lint` (proof gate) | for `proof-validation`: every theorem in `verification/lean-theorems.txt` exists, is accepted by the kernel, and depends only on axioms in the allow-list; `sorryAx` is rejected | a check that the statements are the intended ones; correspondence with the Rust code; resistance to deliberately manipulated build output |
| `/setup-lean-lint` (independent validation) | for `proof-validation` and `negative-controls`: kernel replay (`leanchecker`), a sandboxed rebuild limited to the standard axioms (`lake check`), and comparison of statements with a trusted challenge (`lake comparator`) | a result on macOS (the sandboxed commands run only on Linux; exit status 2 there means nothing was checked); a challenge file, which a person must own |
| `/setup-kani` | for `boundaries`: bounded checks of arithmetic, conversion, and panic obligations for the harnesses in `verification/kani-harnesses.txt`, on the version in `verification/kani-version.txt`, with per-harness assumption records | results outside the recorded bounds, stubs, and features; concurrency evidence |
| `/setup-tlaplus-lint` | for `boundaries`: TLC runs of the models in `tla-models.txt` with recorded bounds and fairness assumptions | a proof for arbitrary sizes; any result about the implementation |
| `/setup-tamarin-lint` | for `boundaries`: lemma results on the symbolic protocol model, with executability lemmas proved first | results about cryptographic implementations, key storage, entropy, or side channels; a version pin file (the version comes from the environment, so record it in the trial) |
| `/setup-assurance-governance` (`negative-controls`) | for `negative-controls`: a gate that runs the known-bad inputs in `docs/assurance/negative-controls.txt` through each checker and requires the expected diagnostic | the choice of controls, which is the user's; known-valid controls, which the trial records separately |
| `/setup-assurance-governance` (`protected-inputs`, `spec-examples`) | identities of the inputs a trial ran against, checked by `scripts/protected-inputs-check.sh`; recorded accepted, rejected, and boundary examples for `meaning` | the review of the specification by a person |

Gates with no skill: `meaning` and `independent-reproduction` need a person;
`maintenance` needs executed exercises; `release-binding` needs build
provenance that none of these skills produces. Report them as such.

## Pin files

A trial names, for each tool, the repository file that pins it. The check
compares the version recorded in the trial with that file:

- Rust: `rust-toolchain.toml`, and `Cargo.lock` for dependencies
- Lean: `lean-toolchain`, and `lake-manifest.json` for dependencies
- Kani: `verification/kani-version.txt`
- Nix-provided tools: `flake.lock` (record the locked revision, not a branch)
- Tools without a pin file: record the version and digest the tool reported,
  and leave the pin file column as `-`; `check` cannot detect a change then

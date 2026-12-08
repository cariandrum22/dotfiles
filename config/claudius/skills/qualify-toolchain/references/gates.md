# Gates, evidence, and the gate skills

The project's adopted qualification procedure governs. This file names the
gates generically so that records and reports use the same keys. If the
project's procedure defines different gates or asks for more, follow it and
map its identifiers to these keys in `docs/qualification/README.md`.

## Gate keys

| Key | What must be shown | Evidence that counts |
| --- | --- | --- |
| `exact-source` | The verified artifact was generated from the actual product source and configuration, not from a copy | regeneration log at a recorded source revision and recorded tool revisions; list of reachable items and intended model boundaries (functions required in the model, accepted axioms, hand-written models of external definitions); a check that fails on stale or hand-edited generated files, on tool drift, and on unlisted axioms or placeholders |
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
| `missing` | A required field is empty or `TODO`, or a referenced path does not exist; evidence must be a regular file in the repository, not a directory or a symbolic link |
| `stale` | An input digest or a pinned tool version no longer matches the repository; versions match only as a whole (`1.8` does not match `1.80.0`) |
| `invalid` | The record cannot be read unambiguously: a section or field given twice, a second table in a section, a value outside its vocabulary (such as a `Run by kind` other than person, AI system, or tool), a file named like a trial but not `trial-NNN.md` (a directory such as `trial-001/` holding a trial's evidence is allowed) |
| `blocked` | An exit condition was observed `yes`, or a negative control's observed outcome does not start with its expected outcome; every gate the trial addresses shows `blocked` |
| `open` | A field or column reserved for a person is still `TODO(user)`: review, decision, acceptance criteria, governing requirement, Claims in scope, responsible developer, treatment of each difference, and the `Owner` of a trusted-boundary item; a plain `TODO` there is `missing` |
| `n/a` | A negative control or exit condition is marked `n/a — <reason>` in its observed column; the reason is shown for a reviewer to judge. A bare `n/a`, or one whose reason is `TODO`, is `invalid` |
| `external` | The evidence is a URL, bare or as an autolink (`<https://...>`), or a sealed record outside the repository; not checked |
| `unpinned` | A tool's pin file is `-`; its version is not compared with anything |
| `none` | No trial of the route names this gate |

`missing`, `stale`, `invalid`, and `blocked` are findings (exit 1). `open`
and `n/a` are not findings, and neither is a pass: list them as open items.
Evidence may be `-` only in "Earlier failures carried as regression cases"
for a barrier that is still `open`, and on a row marked `n/a`; observed
results, exit conditions, negative controls, and gate evidence need it
otherwise, and `n/a` in the evidence cell of a row that applies is
`missing`. Gate evidence is never `n/a`: a gate that does not apply is
recorded with its reason in the decision. When every known-bad negative
control is `n/a`, no known-bad input was run, and the section is `missing`. Fenced code blocks and comments are not
read. Every exit condition of the template must be present, and the
known-bad negative controls of the template are expected `rejected`; a
control is known-bad when its name, ignoring case, spacing and a trailing
detail, starts with one of them. The count of decision records that
reference a route excludes `docs/decisions/README.md`.

None of these is a verdict. `ok` on every line means the records are complete
and consistent with the repository. It does not mean the route is qualified.

## What the gate skills provide

Each of these skills installs a gate whose output can be evidence in a trial.
None of them qualifies its tool, and none of them closes a gate on its own.

| Skill | Provides | Does not provide |
| --- | --- | --- |
| `/setup-rust-lint` (`base`) | an exact toolchain pin in `rust-toolchain.toml` and `--locked` builds; the production compiler identity for `exact-source` and `release-binding` | regeneration of extracted models and detection of stale generated files (see `/setup-rust-extraction`); build provenance |
| `/setup-rust-lint` (`no-std`, `crate-deps`, `deny`) | evidence that the core builds without `std`, that crate dependencies follow the declared allow-list, and that dependencies pass the advisory and source policy | evidence about the meaning of the code or about correspondence with a specification |
| `/setup-lean-lint` (base) | a warnings-as-failures build of the default targets on the version pinned in `lean-toolchain` and `lake-manifest.json` | any statement about which theorems must exist |
| `/setup-lean-lint` (proof gate) | for `proof-validation`: every theorem in `verification/lean-theorems.txt` exists, is accepted by the kernel, and depends only on axioms in the allow-list; `sorryAx` is rejected | a check that the statements are the intended ones; correspondence with the Rust code; resistance to deliberately manipulated build output |
| `/setup-lean-lint` (independent validation) | for `proof-validation` and `negative-controls`: kernel replay (`leanchecker`), a sandboxed rebuild limited to the standard axioms (`lake check`), and comparison of statements with a trusted challenge (`lake comparator`) | a result on macOS (the sandboxed commands run only on Linux; exit status 2 there means nothing was checked); a challenge file, which a person must own |
| `/setup-kani` | for `boundaries`: bounded checks of arithmetic, conversion, and panic obligations for the harnesses in `verification/kani-harnesses.txt`, on the version in `verification/kani-version.txt`, with per-harness assumption records | results outside the recorded bounds, stubs, and features; concurrency evidence; the digest of the solver bundle the setup command installs (record it in the trial's `Verifier bundle digests` from the `kani-check: Kani bundle <dir> sha256 <digest>` line of `./scripts/kani-check.sh verify`; the Rust nightly that the setup command installs is not in that digest, so give it its own tool-identity row) |
| `/setup-rust-extraction` | for `exact-source`: the committed Lean model is byte-identical to what the Charon and Aeneas revisions in `verification/extraction.txt` regenerate from the current crate source, `Cargo.lock`, and the recorded options; the tools reported no item they could not translate; every `require_def` function is a definition; every `axiom` and `opaque` in the model and in hand-written external models is listed; the Lean project pins the matching Aeneas library | soundness of Charon or Aeneas; proofs and their axioms (`/setup-lean-lint` proof gate); faithfulness of hand-written external models; code outside the listed scope or under other targets, features, or `cfg` settings; tool binary digests (record them in the trial) |
| `/setup-tlaplus-lint` | for `boundaries`: TLC runs of the models in `tla-models.txt` with recorded bounds and fairness assumptions | a proof for arbitrary sizes; any result about the implementation |
| `/setup-tamarin-lint` | for `boundaries`: lemma results on the symbolic protocol model, with executability lemmas proved first | results about cryptographic implementations, key storage, entropy, or side channels; a version pin file (the version comes from the environment, so record it in the trial) |
| `/setup-assurance-governance` (`negative-controls`) | for `negative-controls`: a gate that runs the known-bad inputs in `docs/assurance/negative-controls.txt` through each checker and requires the expected diagnostic | the choice of controls, which is the user's; known-valid controls, which the trial records separately |
| `/setup-assurance-governance` (`protected-inputs`, `spec-examples`) | identities of the inputs a trial ran against, checked by `scripts/protected-inputs-check.sh`; recorded accepted, rejected, and boundary examples for `meaning` | the review of the specification by a person |
| `/setup-release-provenance` | for `release-binding`: a GitHub artifact attestation of each release artifact and of its configuration file, signed by the release workflow on a GitHub-hosted runner; a check that the commit in the signing certificate is the verified source revision, that both files come from one run, and that the configuration digest is the one the evidence covers | reproducibility of the build; the treatment of a configuration difference; a Claim status for the release; correspondence of compiler, platform, and deployment conditions; the release decision |

Gates with no skill: `meaning` and `independent-reproduction` need a person;
`maintenance` needs executed exercises. For `release-binding`,
`/setup-release-provenance` produces provenance and a binding check whose
output is evidence; the basis for each configuration difference and the
release decision remain a person's. Report them as such.

## Pin files

A trial names, for each tool, the repository file that pins it. The check
compares the version recorded in the trial with that file:

- Rust: `rust-toolchain.toml`, and `Cargo.lock` for dependencies
- Lean: `lean-toolchain`, and `lake-manifest.json` for dependencies
- Kani: `verification/kani-version.txt`
- Charon and Aeneas: `verification/extraction.txt` (`charon_rev`, `aeneas_rev`,
  `rust_toolchain`), and `flake.lock` when they come from the Aeneas flake
- Nix-provided tools: `flake.lock` (record the locked revision, not a branch)
- Tools without a pin file: record the version and digest the tool reported,
  and leave the pin file column as `-`; `check` reports the tool as
  `unpinned` and cannot detect a change then

A dependency lock as a whole (`Cargo.lock`, `lake-manifest.json`,
`flake.lock`) is not a tool row. Record it in the "Inputs" table with its
SHA-256, so that `check` reports any change to it. A tool row names a lock
as its `Pin file` only for one tool whose version string appears in that
lock, such as a proof library at its locked revision; `check` looks for
that string in the file, so a version of `-` is reported as `stale`.

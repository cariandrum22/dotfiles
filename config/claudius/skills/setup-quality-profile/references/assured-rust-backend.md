# Assured Rust Backend Quality Profile

Use this profile for a Rust backend whose critical decisions are to be stated
as claims and backed by specifications, proofs, and bounded checks: a Cargo
workspace with a small core, Lean specifications and proofs, and optionally
TLA+ or Tamarin models.

Applying this profile produces scaffolding and gates, not an assured system.
It creates record formats, check scripts, hooks, and CI wiring. It qualifies
no verification route, establishes no claim, and approves nothing. Each of
those is a recorded decision of a person, made on evidence that the project
still has to produce.

## Composition Order

Apply the skills in this order. Each one keeps its own existing configuration
policy and asks before changing existing files.

1. `/setup-repository-baseline`, with the owner and security-contact values
   of the profile argument
2. `/setup-architecture-template source=<dir> manifest=<file>`: only when the
   user has an approved template and supplies both paths. Run it before step
   5 so that the template's own ADR conventions, invariant register, and agent
   procedures are in place; `/setup-assurance-governance` then keeps them as
   project-owned.
3. `/setup-nix-flake`, when the repository has no root `flake.nix`.
   `/setup-local-quality-loop` stops without one.
4. `/setup-local-quality-loop assured-rust-backend`: the shared hooks and
   commitlint with the scopes of this reference. It defers the lint workflow
   to step 12, because steps 5 to 11 still add hooks.
5. `/setup-assurance-governance
   components=protected-inputs,effect-boundaries,assumptions,spec-examples,negative-controls`.
   Its hooks need the git-hooks.nix wiring of step 4. Create the
   protected-input manifest and its check here, but leave the manifest
   without entries until step 15, and add its hook only then: an empty
   manifest fails every commit.
6. `/setup-rust-lint components=deny,no-std,crate-deps`, and
   `dynamic-analysis` when the code has `unsafe`, custom synchronization, or
   parsers of untrusted input. The user names the core crates and the
   dependency allow-list.
7. `/setup-lean-lint proof_gate=true`. Offer the independent validation
   component as well; it runs only on Linux.
8. `/setup-rust-extraction`: only for a project that extracts a Lean model
   from Rust with Charon and Aeneas. Run it after `/setup-lean-lint`, because
   the gate checks the Lean project's `lake-manifest.json`. The user pins the
   tool revisions and names the functions in scope and the accepted axioms.
9. `/setup-kani`
10. `/setup-tlaplus-lint`: only for a project with `.tla` models of
    concurrency, failure, or recovery.
11. `/setup-tamarin-lint`: only for a project with `.spthy` protocol models.
12. `/setup-nix-flake components=ci-lint`: the `CI - Lint` workflow, generated
    from the final hook configuration. The protected-inputs hook of step 15
    needs no preparation step, so the workflow stays valid after it.
13. Start the records: `/qualify-toolchain new-trial <route>` for each
    verification route the project intends to rely on, and `/claim new` for
    each critical property. Both stay drafts until a person decides.
14. `/setup-release-provenance`: when the project publishes an artifact.
    Its release workflow and `scripts/release-binding-check.sh` are protected
    inputs; include them in the identities of step 15.
15. Propose the protected-input identities: the specifications, the theorem,
    harness, and model manifests, the axiom allow-list, the extraction
    manifest and the hand-written models of external definitions, the gate
    scripts, the CI workflows, and the template files. Do this last, after
    every gate exists, as a separate change for human review.
16. `/setup-github-guardrails assured-rust-backend`: the naming and required
    checks of this reference.

`/setup-local-quality-loop` and `/setup-github-guardrails` accept
`assured-rust-backend` as a profile. They treat it as `polyglot-oss` plus the
scopes, names, and required checks of this reference.

## Order Constraints

- Expand an approved template before any skill that creates `AGENTS.md`,
  `docs/adr/README.md`, or `docs/invariants.md`. The expansion refuses to
  overwrite existing files.
- Create `flake.nix` before `/setup-local-quality-loop`, and add hooks only
  after its git-hooks.nix wiring exists. Generate `CI - Lint` after the last
  hook that needs a preparation step.
- Propose the protected-input manifest entries after the gates they protect
  exist, in a change of their own. Never add entries in the same change as the
  files they protect.
- Keep specification changes (Lean specifications, theorem statements and the
  definitions they use, TLA+ and Tamarin models, the theorem, harness, and
  model manifests, the axiom allow-list) in pull requests separate from
  implementation and proof changes.
- A change to a gate script, a CI workflow, or the required-check list is a
  change to a protected input. Make it in its own pull request.
- Regenerate the extracted model only with the pinned tools; never edit
  generated files. Change the extraction manifest or hand-written external
  models in a pull request of their own.
- Pin the Rust toolchain, the Lean toolchain, the Kani version, the Charon and
  Aeneas revisions, and the Nix inputs before the first trial; a trial records
  those pins.

## Commit Scope Taxonomy

Shared baseline scopes:

- `ci`
- `config`
- `deps`
- `docs`
- `nix`
- `release`
- `scripts`
- `security`
- `tests`
- `tooling`

Assurance scopes:

- `spec` for specification changes, so that they are visible in history
- `proofs` for proof changes that keep every statement
- `models` for TLA+ and Tamarin models
- `verification` for manifests, assumption records, and gate configuration
- `assurance` for claim, decision, and qualification records
- `adr`

Add durable code domains such as `core`, `ports`, `adapters`, or `app` only
when they match the workspace layout.

## Workflow Naming

- `CI - Lint` for repo-wide policy and low-cost validation
- `CI - Rust`
- `CI - Lean`
- `CI - Kani`
- `CI - TLA+` (when models exist)
- `CI - Tamarin` (when theories exist)
- `CI - Assurance` for the protected-input check and the negative-controls
  gate
- `Release - <Target>`

## Job Naming

Job names are unique across workflows because required checks select jobs by
name.

| Workflow | Job | Runs |
| --- | --- | --- |
| `CI - Lint` | `Lint` | all hooks |
| `CI - Rust` | `Rust Lint` | the `base`, `deny`, `no-std`, and `crate-deps` gates of `/setup-rust-lint` |
| `CI - Lean` | `Lean Lint` | `./scripts/lean-lint-check.sh` |
| `CI - Lean` | `Lean Proof Gate` | `./scripts/lean-proof-gate.sh` |
| `CI - Lean` | `Lean Independent Validation` | the recipe the user chose, on Linux |
| `CI - Lean` | `Rust Extraction` | `./scripts/extraction-check.sh` |
| `CI - Kani` | `Kani Verify` | `./scripts/kani-check.sh verify` |
| `CI - TLA+` | `TLA+ Model Check` | `./scripts/tlaplus-check.sh model` |
| `CI - Tamarin` | `Tamarin Prove` | `./scripts/tamarin-check.sh prove` |
| `CI - Assurance` | `Protected Inputs` | `./scripts/protected-inputs-check.sh` with the anchored manifest digest |
| `CI - Assurance` | `Negative Controls` | `./scripts/negative-controls-check.sh` |
| `Release - <Target>` | `Build Release Artifact` | the build, `release-configuration.txt`, and checksums, without signing permissions |
| `Release - <Target>` | `Attest and Draft Release` | the artifact attestation and a draft release, in the `release` environment |

Give each expensive job its own timeout, longer than the time limit of its
script, so that the script reports the timeout.

## Step Naming

Use `Verb + target`, for example `Run Lean proof gate`,
`Verify Kani harnesses`, `Check protected inputs`.

## Local Hook Naming

Keep the hook IDs of the component skills:

- `workspace-lints-check`, `cargo-fmt-check`, `cargo-clippy-strict`
- `cargo-deny-check`, `no-std-check`, `crate-deps-check` (when set up as hooks)
- `lean-lint`
- `kani-manifest`
- `extraction-check` (pre-push)
- `tlaplus-parse`
- `tamarin-wellformed`
- `protected-inputs-check`
- `negative-controls-check` (pre-push)
- `commitlint`, `commitlint-pre-push`

Proof gates, Kani runs, TLC runs, and Tamarin proving stay out of commit
hooks.

## CI Policy

- Use `fetch-depth: 0` in lint workflows.
- Keep every gate check-only and fail-closed; a timeout or an unknown result
  is a failure.
- Run the protected-input check with the manifest digest anchored outside the
  pull request, as `/setup-assurance-governance` describes.
- Run record checks (`/claim check`, `/qualify-toolchain check`) on request
  or on a schedule. They report missing fields of draft records and are not
  required checks by default.

## Required Checks

Candidates, once each job is stable and always runs:

- `Lint`
- `Rust Lint`
- `Lean Lint`
- `Lean Proof Gate`
- `Kani Verify`
- `Protected Inputs`
- `Negative Controls`

Add `TLA+ Model Check`, `Tamarin Prove`, `Lean Independent Validation`, and
`Rust Extraction` when the project has those models, recipes, or extraction
and one run on the actual runner has succeeded. The list of required checks
is itself a protected input: change it in its own pull request.

Release jobs are not required checks. A release proceeds only on a recorded
release decision that cites the binding record of `/setup-release-provenance`.

A green set of required checks shows that the gates ran and passed. It does
not qualify a toolchain, activate a claim, or authorize a release.

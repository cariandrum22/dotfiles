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

## Hosting Prerequisites

Some steps rely on host features that depend on the plan and on the
visibility of the repository. On some plans, a private repository owned by a
user account cannot store artifact attestations, cannot require reviewers on
an environment, and cannot use a merge queue.

Before step 13 and step 16, check whether the host offers these features for
this repository. When the host rejects one, the dependent step fails closed:

- Keep the step that needs the feature, and let it fail. Do not remove the
  attestation step, the environment, or the `merge_group` trigger to make a
  run green, and do not report the release binding as established.
- Do not change the visibility of the repository, the plan, or the ruleset
  to get around the rejection.
- Report the rejection to the user with the host's message, and name what is
  left unprotected, for example "the attest job runs without an approval
  gate". Whether to accept the gap, change the plan, or change the
  visibility is the user's decision.

## Empty Repository

A repository without commits needs three things before the composition order
works:

1. **A first commit on the default branch.** Pull requests need a base, so
   step 1 is the exception: the baseline files of
   `/setup-repository-baseline` form the first commit, pushed to the default
   branch directly. Ask the user before pushing it. Every later step goes
   through a pull request.
2. **Minimal code before the steps that need it.** Steps 5 to 11 inspect
   existing code. Before step 5, ask the user for the names of the core and
   application crates and of the Lean package. Then create a minimal Cargo
   workspace, with `Cargo.lock` committed and the toolchain pinned in
   `rust-toolchain.toml`, and a minimal Lake project with `lean-toolchain`,
   in a pull request of their own. Ask the user for the license, and set it
   as the SPDX `license` field of `[workspace.package]` (each crate takes
   `license.workspace = true`): the `deny` component of step 6 checks
   licenses and fails on a crate without one. Create `.tla` or `.spthy` files only when
   the user asks for models, before step 10 or 11. Do not invent crate
   names, specifications, theorems, or models: what the code states is the
   user's.
3. **Records that wait for content.** Step 5 creates the record formats.
   Records that need a specification, a model, or a list of controls keep
   their `TODO(user)` fields until that content exists; see the deferred
   gates of step 5.

## Composition Order

Apply the skills in this order. Each one keeps its own existing configuration
policy and asks before changing existing files. In a repository without
commits, read "Empty Repository" first.

The stack skills of steps 6, 7, 9, 10, and 11 each take the `ci`
component, which creates the workflow of that stack with the names of this
reference: `ci-rust.yml` (`CI - Rust`), `ci-lean.yml` (`CI - Lean`),
`ci-kani.yml` (`CI - Kani`), `ci-tlaplus.yml` (`CI - TLA+`), and
`ci-tamarin.yml` (`CI - Tamarin`). `.github/workflows/ci-assurance.yml`
(`CI - Assurance`) comes later, from the `ci` component of
`/setup-assurance-governance`, one job at a time: see step 5.

1. `/setup-repository-baseline`, with the owner and security-contact values
   of the profile argument. Without a security contact, `SECURITY.md` keeps
   a `TODO(user)` marker; report it.
2. `/setup-architecture-template source=<dir> manifest=<file>`: only when the
   user has an approved template and supplies both paths. Run it before step
   5 so that the template's own ADR conventions, invariant register, and agent
   procedures are in place; `/setup-assurance-governance` then keeps them as
   project-owned.
3. `/setup-nix-flake`, when the repository has no root `flake.nix`.
   `/setup-local-quality-loop` stops without one. The dev shell of this
   profile includes `pkgs.python315`, which the record and gate scripts
   need, and `pkgs.yq-go`, which the credential separation check of step 16
   needs.
4. `/setup-local-quality-loop assured-rust-backend`: the shared hooks and
   commitlint with the scopes of this reference. It defers the lint workflow
   to step 12, because steps 5 to 11 still add hooks.
5. `/setup-assurance-governance
   components=protected-inputs,effect-boundaries,assumptions,spec-examples,negative-controls`.
   Its hooks need the git-hooks.nix wiring of step 4. This step creates no
   workflow and wires no hook of the two gates below: each fails while its
   list is empty, so its hook, its job in `CI - Assurance`, and its required
   check are deferred until the list has entries:
   - Negative controls: create `docs/assurance/negative-controls.txt` and
     its gate here. The change that adds the first controls the user
     approved also adds the `negative-controls-check` hook and, with
     `/setup-assurance-governance components=ci`, the `Negative Controls`
     job; that change creates `CI - Assurance`. Make the job a required
     check only after it has passed.
   - Protected inputs: create the manifest and its check here, but leave the
     manifest without entries until step 15. Step 15 proposes the entries
     only; step 15b adds the `protected-inputs-check` hook and, with the
     `ci` component, the `Protected Inputs` job. Make it a required check
     only after it has passed there.

   A gate whose record still has `TODO(user)` fields, such as the assumption
   record of a Kani harness or a TLA+ model, fails by design until a person
   fills them. The pull request that adds such a job, and every pull
   request after it, shows that job failing until a person fills the
   records; with no ruleset yet, the job is not required and does not block
   merging. Report the failure as pending user input in each of those pull
   requests and in the summary, naming the records. Do not fill a decision
   field to make it pass, and do not make that job a required check before
   it passes.
6. `/setup-rust-lint components=deny,no-std,crate-deps,ci`, and
   `dynamic-analysis` when the code has `unsafe`, custom synchronization, or
   parsers of untrusted input. The user names the core crates and the
   dependency allow-list.
7. `/setup-lean-lint proof_gate=true components=ci`. Offer the independent
   validation component as well; it runs only on Linux.
8. `/setup-rust-extraction`: only for a project that extracts a Lean model
   from Rust with Charon and Aeneas. Run it after `/setup-lean-lint`, because
   the gate checks the Lean project's `lake-manifest.json`. The user pins the
   tool revisions and names the functions in scope and the accepted axioms.
9. `/setup-kani components=ci`. Kani runs under its own pinned nightly
   toolchain and the `dev` profile, so the configuration digest of a Kani
   run never equals the release configuration's; see step 13.
10. `/setup-tlaplus-lint components=ci`: only for a project with `.tla`
    models of concurrency, failure, or recovery.
11. `/setup-tamarin-lint components=ci`: only for a project with `.spthy`
    protocol models.
12. `/setup-nix-flake components=ci-lint`: the `CI - Lint` workflow, generated
    from the final hook configuration, after the last hook that needs a
    preparation step. Before it, check that `flake.nix` has every hook of
    "Hooks Expected Before Step 12"; report a missing one and add it through
    its skill first. The deferred hooks (`negative-controls-check` with the
    first controls, `protected-inputs-check` in step 15b) need no
    preparation step, so the workflow stays valid after them.
13. `/setup-release-provenance`: when the project publishes an artifact.
    Check the "Hosting Prerequisites" first. Its release workflow and
    `scripts/release-binding-check.sh` are protected inputs; include them in
    the identities of step 15. It comes before the trials of step 14,
    because a release is bound to the commit its evidence was produced at,
    and the tag runs the release workflow as it is at that commit. A trial
    run before the release workflow exists is not at a commit that can be
    released: the release then re-runs the verification at the release
    commit and records a new trial (see "Binding to the tagged commit" in
    its `references/release-binding.md`).
    A verification route whose configuration cannot equal the release
    configuration, such as Kani (step 9), binds a release only through one
    of the two paths of "When the configuration differs" in that reference:
    a configuration-difference basis a person records, or evidence produced
    under the release configuration. Report which routes need one.
14. Start the records: `/qualify-toolchain new-trial <route>` for each
    verification route the project intends to rely on, and `/claim new` for
    each critical property. Both stay drafts until a person decides. A trial
    that a release will cite is run at the commit to be tagged.
15. Propose the protected-input identities: the specifications, the theorem,
    harness, and model manifests, the axiom allow-list, the extraction
    manifest and the hand-written models of external definitions, the gate
    scripts, the CI workflows, and the template files. Do this after every
    gate exists, as a pull request that only adds the manifest entries,
    with the digests marked as those of an unapproved working tree. Leave it
    open and unmerged: the acceptance authority reviews each file, decides,
    and merges it. The agent never merges it.
    - 15b. After that merge, add the `protected-inputs-check` hook and the
      `Protected Inputs` job (`/setup-assurance-governance components=ci`,
      which merges the job into `CI - Assurance`, or creates that workflow
      if no controls exist yet) in a pull request of their own. They change
      listed files such as `flake.nix` and a workflow, so the same pull
      request updates their digests in the manifest (see Order
      Constraints). The acceptance authority then sets the anchored
      repository variables from the reviewed head of that pull request, as
      the protected-inputs reference of `/setup-assurance-governance`
      describes, and merges it. Until then the job fails closed.
16. `/setup-github-guardrails assured-rust-backend`: the naming and required
    checks of this reference. Check the "Hosting Prerequisites" first for
    required reviewers on the `release` environment and for a merge queue.
    When step 13 ran, it proposes the `release` environment and the tag
    ruleset that the release workflow relies on; create them before the
    first release tag. Its credential separation check needs `yq-go` and
    `python315` in the dev shell; add them to `flake.nix` when this step
    proposes the check.
17. Run the automated-checks part of step 2 of `/setup-repository-baseline`
    again (the `__AUTOMATED_CHECKS__` list in `CONTRIBUTING.md`), now that
    every workflow exists. In step 1 the list could only name the workflows
    that existed then.

`/setup-local-quality-loop` and `/setup-github-guardrails` accept
`assured-rust-backend` as a profile. They treat it as `polyglot-oss` plus the
scopes, names, and required checks of this reference.

## Hooks Expected Before Step 12

`CI - Lint` runs the hooks that `flake.nix` has when the workflow is
generated, and nothing in it notices a hook that was never added. Before step
12, check that these hook IDs exist:

- the shared hooks of step 4, including `commitlint` and
  `commitlint-pre-push`
- `workspace-lints-check`, `cargo-fmt-check`, `cargo-clippy-strict`
- `cargo-deny-check`, `no-std-check`, `crate-deps-check`, for each of those
  components that was set up with its hook
- `lean-lint`
- `extraction-check`, when step 8 ran
- `kani-manifest`
- `tlaplus-parse`, when step 10 ran
- `tamarin-wellformed`, when step 11 ran

Deferred, and not expected yet: `negative-controls-check` (until the first
approved controls) and `protected-inputs-check` (step 15b).

## Order Constraints

- Expand an approved template before any skill that creates `AGENTS.md`,
  `docs/adr/README.md`, or `docs/invariants.md`. The expansion refuses to
  overwrite existing files.
- In a repository without commits, the baseline is the first commit of the
  default branch. Start the steps that work through pull requests only after
  it.
- Create `flake.nix` before `/setup-local-quality-loop`, and add hooks only
  after its git-hooks.nix wiring exists. Generate `CI - Lint` after the last
  hook that needs a preparation step.
- Adding entries: propose the first protected-input manifest entries after
  the gates they protect exist, in a change of their own. Never add entries
  in the same change as the files they protect.
- Updating a listed file: once a file is listed, a change to it updates its
  digest in the manifest in the same change, or the protected-inputs hook
  fails. That also changes the digest of the manifest, so the acceptance
  authority updates the anchored repository variables as the protected-inputs
  reference of `/setup-assurance-governance` describes. The first rule is
  about adding an entry; this one is about keeping a listed entry current.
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
- `Protected Inputs`, after step 15b, once the anchored repository variables
  are set and the job has passed on the default branch
- `Negative Controls`, once the list has approved controls and the job has
  passed

A required check that cannot pass yet blocks every pull request. Leave a
deferred job out of the required set until it passes, and report it as
pending.

Add `TLA+ Model Check`, `Tamarin Prove`, `Lean Independent Validation`, and
`Rust Extraction` when the project has those models, recipes, or extraction
and one run on the actual runner has succeeded. The list of required checks
is itself a protected input: change it in its own pull request.

Release jobs are not required checks. A release proceeds only on a recorded
release decision that cites the binding record of `/setup-release-provenance`.

A green set of required checks shows that the gates ran and passed. It does
not qualify a toolchain, activate a claim, or authorize a release.

# Setup Rust Extraction

Add the exact-source gate of a Rust → Charon → Aeneas → Lean verification
route. Charon translates the crate into LLBC, Aeneas translates LLBC into a
Lean model, and proofs about that model are written by hand. The gate
regenerates the model with the pinned tools in a temporary directory and
compares it, file by file, with the committed model.

The gate is check-only: it never writes into the repository, never installs a
tool or a Rust toolchain, and never regenerates the committed files for the
user. It is slow (it compiles the crate), so it runs in CI and at the
`pre-push` stage, never at `pre-commit`.

This skill produces evidence and a list of open items. It records no
approval, qualifies no tool, and changes no claim; every decision field it
creates stays `TODO(user)`.

| Topic | Details |
| --- | --- |
| Obtaining pinned Charon and Aeneas | [toolchain.md](references/toolchain.md) |
| Manifest, checks, unsupported items | [gate.md](references/gate.md) |

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

## Prerequisites

- A Cargo crate with a committed `Cargo.lock` (the gate builds with
  `--locked`) and a Lean project whose `lake-manifest.json` requires the
  Aeneas Lean library (`backends/lean` of the Aeneas repository).
- Charon and Aeneas at one pair of revisions that belong together: an Aeneas
  revision names its Charon revision in `charon-pin` and `flake.lock`. Do NOT
  pair revisions yourself. See [toolchain.md](references/toolchain.md) for
  the release archive and the Nix flake routes and for what each prints.
- The Rust nightly that the Charon revision pins. A Charon built by the Aeneas
  Nix flake carries it; any other Charon runs it through `rustup` and would
  install it on first use, which the gate refuses to do.
- `timeout` or `gtimeout`. The gate refuses to run without a time limit.
- `jq`, which reads `lake-manifest.json`. The gate fails without it.
- Do NOT run installation commands automatically. Tell the user the commands
  from [toolchain.md](references/toolchain.md).

If the project has its own procedure for regenerating the model (a script,
a Makefile target, or an agent procedure under `.agents/skills/` or
`.claude/skills/`), follow it, report the overlap, and do not edit it.

## Steps

### 1. Choose where the model lives

Ask the user for the crate directory and for a directory that holds only the
extracted model: the files the tools generate and the hand-written files that
model external definitions. The gate fails on any other file there, so do
NOT point it at the Lean project root. Aeneas names the files after the LLBC
file (`llbc_name=demo` gives `Demo.lean`, or `Types.lean`, `Funs.lean`, and
templates with `-split-files`); the Lean library must find them under that
module name.

### 2. Create the gate and its manifest

Create each missing file from its template. If a file exists, inspect it and
ask before changing it.

| File | Template |
| --- | --- |
| `scripts/extraction-check.sh` (executable) | [extraction-check.sh.template](assets/extraction-check.sh.template) |
| `verification/extraction.txt` | [extraction.txt.template](assets/extraction.txt.template) |

Fill in the manifest only with values the user confirms. Report what you
find as candidates: the revisions that `charon version` and
`aeneas -version` print, the toolchain from `charon toolchain-version`, the
files a first regeneration produces, every `axiom` or `opaque` declaration
in it, and the public functions of the crate as `require_def` candidates.
Which functions are in scope, which axioms are accepted model boundaries, and
which tool revisions are pinned are the user's decisions. Leave `TODO(user)`
where they have not decided; the gate fails until then.

The first committed model comes from the user running the tools (the
commands are in [toolchain.md](references/toolchain.md)) in a change of its
own. Later, a change to the Rust source carries the model regenerated with
exactly those commands and the pinned tools. Do NOT write or edit generated
files by hand.

### 3. Hooks and CI

The gate compiles the crate and can take minutes. Add it at the `pre-push`
stage only if the user asks, and propose a CI step.

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: follow Path A (Nix `git-hooks.nix`).
- If no: follow Path B (pre-commit local hooks).

Do NOT apply both paths.

#### Path A: Nix git-hooks.nix

Add the hook from
[pre-push-hooks.nix.template](assets/pre-push-hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. It needs
`mkHookWithStages` from `/setup-local-quality-loop components=git-hooks`. Do
NOT duplicate it if it already exists.

#### Path B: Pre-commit local hooks

Add the hook from
[pre-push-hooks.yaml.template](assets/pre-push-hooks.yaml.template) to the
`repos` list of `.pre-commit-config.yaml`, and tell the user to run
`pre-commit install --hook-type pre-push`.

#### CI

The `ci` component of `/setup-lean-lint` creates `CI - Lean` with a
`Rust Extraction` job when `scripts/extraction-check.sh` exists; run it after
this skill when the project has no Lean workflow yet. Otherwise propose
[ci-steps.yml.template](assets/ci-steps.yml.template) as a step of the job
that has the pinned tools, as its own change, and ask before changing the
workflow. The job timeout must be longer than `EXTRACTION_TIMEOUT_SECONDS` so
the script, not the runner, reports the timeout. If the project has no CI and
the user does not want one, tell the user the gate then runs only by hand.

### 4. Protected inputs

List these as candidates for `/setup-assurance-governance
components=protected-inputs`, with their current digests, in the summary:

- `verification/extraction.txt` (tool revisions, options, scope, accepted
  axioms) and `scripts/extraction-check.sh`
- every `handwritten=` file: hand-written models of external definitions are
  assumptions the proofs rely on
- the hand-written specification and the theorem statements about the model,
  with the definitions they use, and `lean-toolchain` and
  `lake-manifest.json` of the Lean project
- `[package.metadata.charon]` in `Cargo.toml`, if present: Charon reads
  options from it
- the hook and CI definitions that run the gate

Propose them as a separate change for human review, after the gate exists.
Do NOT add entries to the protected-input manifest yourself.

### 5. Validate

Run `./scripts/extraction-check.sh`, or tell the user to run it. Report a
failure caused by `TODO(user)` or a missing tool as pending input, not as a
result. When it fails on a difference, report the file and the diff. To make
it pass, do NOT:

- edit a generated file by hand, or regenerate it with tools, revisions, or
  options other than those in the manifest
- change the manifest, a hand-written model, or the gate in the same change
  as the source or the model
- add an `allow_axiom` entry, drop a `require_def` entry, add a Charon
  `--opaque` or `--exclude` option, or remove a function from scope
- change a pinned revision, the toolchain, or the time limit
- weaken the script

Each of these changes what the model covers or which tools produced it. They
are decisions for the user, made in a reviewed change of their own.

## What a Pass Shows

A pass shows that the committed model is byte-identical to the one the pinned
Charon and Aeneas produce from the current crate source, `Cargo.lock`, and the
manifest options; that the tools reported no item they could not translate;
that every function in `require_def` became a Lean definition in a generated
file; that every `axiom` and `opaque` in the model and in the hand-written
files is listed; and that the Lean project pins the matching Aeneas Lean
library. It is
evidence for an exact-source argument.

It does not show:

- that the translation is sound. Charon and Aeneas are trusted here; whether
  their output can be relied on is a qualification question
  (`/qualify-toolchain`).
- that the proofs exist, are accepted, or depend on no unapproved axiom; that
  is the proof gate of `/setup-lean-lint proof_gate=true`.
- that theorems state the intended property, or that the hand-written models
  of external definitions are faithful. Both need a person's review.
- anything about code outside `require_def`, about the excluded or opaque
  items, about other targets, features, or `cfg` settings than the one built,
  or about the binary that is released.

## Important Notes

- The gate was run on macOS (arm64, bash 3.2 and bash 5) and Linux (aarch64,
  bash 5) with the release archive of Aeneas `nightly-2026.12.07-7d2dc39`
  (Charon `e24d7237`, Rust `nightly-2026-11-25`), and on Linux with the same
  revisions built by the Aeneas Nix flake. Regenerating twice gave identical
  Lean files; the macOS archive, the Linux archive, and the Nix build produced
  the same Lean files, and `lake build` of them succeeded. The LLBC files
  differ between platforms, so the gate compares only Lean files. See
  [toolchain.md](references/toolchain.md) for what was not run.
- Generated files carry source line numbers. Any edit to the crate, even a
  comment, makes the committed model stale.
- Aeneas writes a translation it could not complete as `sorry` or `axiom` and
  still writes the file. The gate fails on both unless an axiom is listed;
  see [gate.md](references/gate.md).
- Paths in the manifest must be relative and must not contain spaces.

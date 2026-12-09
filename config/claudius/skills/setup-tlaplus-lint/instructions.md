# Setup TLA+ Lint

Add TLA+ quality checks for a project that contains TLA+ specifications. This
skill implements the TLA+ linter policy rule (`linter-policy-tlaplus.md`): a
fast SANY parse and semantic check in hooks and a separate, fail-closed TLC
model-checking gate for CI. Keep every check check-only.

The hook/CI split is explicit:

- Hooks run only `./scripts/tlaplus-check.sh parse` (SANY parsing and semantic
  analysis). It is fast and does not explore any state space.
- CI, or a manual run, executes `./scripts/tlaplus-check.sh model` (TLC on the
  models listed in `tla-models.txt`). Model checking can be expensive and does
  NOT belong in a commit hook.

The skill arguments may contain `components=ci`, the only opt-in component: the
`CI - TLA+` workflow of step 5. Report any other component name and ask.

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

- The project must contain at least one `.tla` file.
- The TLA+ tools must be available in the environment, either as the `tlasany`
  and `tlc` wrapper commands on `PATH` or as a `tla2tools.jar` plus `java`,
  selected with `TLA2TOOLS_JAR=/path/to/tla2tools.jar`.
- The model gate needs `timeout` (GNU coreutils; `gtimeout` is also accepted).
- The tools version is pinned by the dev shell or by the committed location
  and checksum of `tla2tools.jar`. Do NOT download an unpinned "latest" jar in
  CI.
- For Nix Flake projects: ensure the dev shell provides the TLA+ tools and
  coreutils. In nixpkgs the `tlaplus` package provides the `tlasany`, `tlc`,
  and `pcal` wrappers; confirm the attribute against the project's pinned
  nixpkgs.
- For non-Nix projects: tell the user to install a JDK and `tla2tools.jar` with
  their existing workflow. Do NOT run installation commands automatically.

## Steps

### 1. Determine hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: follow Path A (Nix `git-hooks.nix`).
- If no: follow Path B (pre-commit local hooks).

Do NOT apply both paths.

---

### Path A: Nix git-hooks.nix

#### A-1. Add hooks to `flake.nix`

Add the hook from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
if it already exists.

Hook added:

- `tlaplus-parse` - runs the SANY parse and semantic check

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hook from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate if it already exists.

Hook added:

- `tlaplus-parse` - runs the SANY parse and semantic check

### 2. Create `scripts/tlaplus-check.sh`

If `scripts/tlaplus-check.sh` does not exist, create it from
[tlaplus-check.sh.template](assets/tlaplus-check.sh.template) and make it
executable.

If the script already exists, inspect it, report the differences, and ask the
user before changing it. Merge missing checks without replacing
project-specific tool invocations or model lists unless approved.

The script has two modes. Both fail closed: a zero exit code from a tool is not
treated as a pass on its own.

`./scripts/tlaplus-check.sh parse` (hook and CI):

- runs SANY on every `.tla` file that is tracked or untracked-but-not-ignored
- fails when no `.tla` file is found or the SANY command is missing
- fails when SANY exits non-zero or its output reports errors; SANY can exit
  with status 0 after reporting semantic errors, so the output is inspected
- fails when the output does not show semantic processing of the module

`./scripts/tlaplus-check.sh model` (CI or manual, not a hook):

- runs TLC once per `<spec.tla> <model.cfg>` line in `tla-models.txt`
- fails when the manifest is missing or lists no executions
- fails when a model's assumptions record is missing or still contains
  `TODO(user)`
- runs TLC under a time limit (`TLAPLUS_TLC_TIMEOUT_SECONDS`, default `600`)
  and fails on timeout, reporting the result as unknown
- fails on any non-zero TLC exit status
- fails when TLC exits with status 0 but the output lacks
  `Model checking completed. No error has been found.`, as happens for
  simulation or otherwise incomplete runs
- fails when TLC reports `0 distinct states found`: an `Init` that no state
  satisfies completes "without error" having checked nothing

Environment overrides: `TLA2TOOLS_JAR`, `TLAPLUS_MODELS_FILE`,
`TLAPLUS_TLC_TIMEOUT_SECONDS`.

### 3. Register model configurations

List the project's TLC model configurations (`.cfg` files) and the
specification module each one checks. Use `<Name>MC.tla` instead of
`<Name>.tla` when the project has a dedicated model-checking module.

If `tla-models.txt` does not exist, create it from
[tla-models.txt.template](assets/tla-models.txt.template). Add one
`<spec.tla> <model.cfg>` line per model the user wants gated. If the pairing of
a `.cfg` with a module is ambiguous, ask the user. Do NOT create or edit `.cfg`
files or specifications to make a model runnable.

### 4. Record bounds and fairness assumptions per model

For each model configuration listed in `tla-models.txt`, create
`<model.cfg>.assumptions.md` next to the `.cfg` file from
[model-assumptions.md.template](assets/model-assumptions.md.template),
replacing `__SPEC_FILE__` and `__MODEL_CFG__` with the repository-relative
paths. Skip records that already exist.

Leave every `TODO(user)` entry in place. The finite bounds (populations, queue
sizes, exploration restrictions) and the fairness assumptions are for the user
to fill in. Do NOT invent them, and do NOT infer them from the `.cfg` or the
specification and write them down as if the user had stated them. You may point
the user at the `CONSTANTS`, `CONSTRAINT`, `SYMMETRY`, `VIEW`, and fairness
conjuncts you found so they can complete the record.

The model gate fails until the user has replaced every `TODO(user)`. Report the
list of records that still need input.

### 5. Wire the model gate into CI

Find the target first: a workflow named `CI - TLA+`, else
`.github/workflows/ci-tlaplus.yml`, else another workflow that already runs
`./scripts/tlaplus-check.sh model`.

- **A target exists.** Inspect it and propose, as a change plan, the missing
  steps `./scripts/tlaplus-check.sh parse` and
  `./scripts/tlaplus-check.sh model` or the `TLA+ Model Check` job of
  [ci-tlaplus.yml.template](assets/ci/ci-tlaplus.yml.template). Ask the user
  before editing the workflow.
- **No target, `ci` selected.** Create `.github/workflows/ci-tlaplus.yml`
  from [ci-tlaplus.yml.template](assets/ci/ci-tlaplus.yml.template). Replace
  `__DEFAULT_BRANCH__` with the default branch
  (`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`;
  ask if it cannot be determined). The template provides the name
  `CI - TLA+`, the job `TLA+ Model Check`, `permissions: contents: read`,
  and actions pinned to full commit SHAs, and runs both modes in the Nix dev
  shell, which must provide the TLA+ tools and coreutils. Without a flake,
  replace `nix develop -c` and the Nix steps with the project's JDK and
  `tla2tools.jar` installation, and keep the names, permissions, and timeout.
- **No target, `ci` not selected.** Tell the user that the model gate
  currently runs only when invoked manually, and that `components=ci`
  creates the workflow. Do NOT create a workflow file outside the `ci`
  component, and do NOT add the `model` mode to commit hooks to compensate.

Ask the user for a realistic `TLAPLUS_TLC_TIMEOUT_SECONDS`. The job timeout
must be longer than the number of models in `tla-models.txt` times that limit,
so the script, not the runner, reports the timeout.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/tlaplus-check.sh parse`
2. `./scripts/tlaplus-check.sh model`

If the parse check fails, fix the specification. If the model gate fails
because assumptions records are incomplete, report that as pending user input,
not as a passing or failing model. Do NOT weaken the script, shrink a model, or
remove an invariant or property from a `.cfg` just to get the gate green.

## Important Notes

- A passing parse check or a completed TLC run on a bounded model is not a
  proof for arbitrary sizes. Safety properties, liveness properties, and a
  successful trace are separate obligations; passing one says nothing about the
  others. Report results as "checked for the recorded bounds", never as
  verified.
- Do NOT run `pcal` (the PlusCal translator) or any formatter from a hook; both
  rewrite files. This skill does not wire a TLA+ formatter; add one under a
  separate hook name only if the repository already has a check-only formatter
  command.
- Liveness results depend on the fairness assumptions in the checked
  specification, and `CONSTRAINT`, `SYMMETRY`, and `VIEW` restrict what TLC
  explores. That is why they are recorded per model.
- Paths in `tla-models.txt` must not contain spaces.
- The script was run against TLC 2.19 (nixpkgs `tlaplus`) on macOS and Linux.
  It depends on SANY's `Semantic processing of module` line and error
  headings, and on TLC's `Model checking completed. No error has been found.`
  and `<n> states generated, <m> distinct states found` lines, so re-run step 6 after changing the tools version.
- TLC writes its state files under a temporary directory that the script
  removes. A model that needs more disk or memory than the runner has fails
  the gate; do NOT shrink the model to fit.
- Apalache is optional and is not wired by this skill; the policy rule states
  when it is appropriate. If the project already uses it,
  `apalache-mc typecheck <spec.tla>` is a candidate fast check (it fails on a
  specification without type annotations) and
  `apalache-mc check --length=<n> --inv=<Invariant> <spec.tla>` is a bounded
  check that reports no error only up to `<n>` steps. That bound belongs in
  the assumptions record, and the `_apalache-out/` directory it writes
  belongs in `.gitignore`. Confirm the flags against the project's Apalache
  version before adding either.
- TLAPS proofs are out of scope for this skill.

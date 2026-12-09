# Setup Tamarin Lint

Add Tamarin prover quality checks for a project with `.spthy` theories. This
skill implements the Tamarin linter policy rule (`linter-policy-tamarin.md`):
one check script with a fast well-formedness mode for hooks and a separate
lemma-run mode for CI. Keep every check read-only: the script never edits
theories, lemmas, or restrictions.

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

- The project must contain at least one tracked `.spthy` theory.
- `tamarin-prover` and its `maude` backend must be available. Confirm with
  `tamarin-prover --version` and `tamarin-prover test`.
- GNU `timeout` (`timeout`, or `gtimeout` on macOS) must be available. The
  script refuses to start Tamarin in any mode without a time limit.
- GraphViz is needed only for interactive visualization, not for these checks.
- For Nix Flake projects: ensure the dev shell exposes `tamarin-prover`, `maude`,
  and `coreutils`.
- For non-Nix projects: tell the user to install the missing tools following
  the Tamarin manual. Do NOT run installation commands automatically.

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

- `tamarin-wellformed` - runs the check script in `wellformed` mode

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hook from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate if it already exists.

Hook added:

- `tamarin-wellformed` - runs the check script in `wellformed` mode

### 2. Create `scripts/tamarin-check.sh`

If `scripts/tamarin-check.sh` does not exist, create it from
[tamarin-check.sh.template](assets/tamarin-check.sh.template) and make it
executable.

If the script already exists, inspect it and ask the user before changing it.
Merge missing Tamarin checks without replacing project-specific theory
selection, prover flags, or oracle handling unless approved.

The script takes a mode and optional theory paths. Without paths it checks every
tracked `.spthy` file.

| Mode | Command run per theory | Where it belongs |
| --- | --- | --- |
| `parse` | `tamarin-prover --parse-only` | hooks, syntax only |
| `wellformed` | `tamarin-prover --quit-on-warning` | hooks (default) |
| `prove` | `tamarin-prover --quit-on-warning --prove` | CI or a manual run |

Hooks run only the fast checks: parsing and well-formedness. Proving lemmas can
take minutes or hours, so `prove` mode is NOT a hook. Run it separately in CI.

The hook uses `wellformed` mode unless the user passes `hook_mode=parse`; in
that case change only the mode word in the hook entry.

`wellformed` mode loads each theory fully, including precomputation. If that is
too slow for a commit hook in this project, tell the user and offer
`hook_mode=parse` for the hook, with `wellformed` kept in CI. Do NOT make that
switch without the user's decision, because `parse` mode skips the
well-formedness checks.

A check fails when any of the following holds. A zero exit code alone is never
treated as a pass.

- Tamarin exits non-zero, including parse errors.
- The output reports a well-formedness warning.
- The run exceeds its time limit (`TAMARIN_LOAD_TIMEOUT`, default 120 seconds;
  `TAMARIN_PROVE_TIMEOUT`, default 600 seconds per run).
- The output has no result summary, or `prove` mode reports no lemma results.
- A lemma result is anything other than `verified`, such as
  `falsified - found trace`, `falsified - no trace found`, or
  `analysis incomplete`.
- A lemma declared in the theory source is missing from the results, for
  example because a preprocessor flag removed it.
- A lemma or restriction mentions an action fact that no rule produces
  (every mode, including `prove` for a theory recorded with `-` in the
  executability list). Tamarin verifies an all-traces lemma about
  such an action vacuously and prints no warning, so a misspelled action name
  passes every other check. The script reads the theory as Tamarin prints it
  back, after includes, macros, and preprocessor flags are resolved.
- No `.spthy` file is found, `git ls-files` fails, or `tamarin-prover` or a
  `timeout` command is missing.

Optional environment variables:

- `TAMARIN_CHECK_EXCLUDE` - extended regex of tracked paths to skip, such as
  include-only fragments
- `TAMARIN_EXTRA_ARGS` - extra `tamarin-prover` arguments, such as `-D=FLAG`
- `TAMARIN_ALLOW_UNPRODUCED_ACTIONS` - space-separated action names that a
  lemma or restriction may mention although no rule produces them. Set it in
  the hook entry only for a reviewed case, such as a shared restriction whose
  action the current rules do not use yet; never to pass a lemma
- `TAMARIN_EXECUTABILITY_FILE` - path of the executability lemma list
- `TAMARIN_PROVER` - name or path of the `tamarin-prover` binary

### 3. Record the executability lemmas

In `prove` mode the script first proves the representative `exists-trace`
(executability) lemmas of each theory and only then runs all lemmas. An
`all-traces` lemma can hold vacuously when the protocol cannot run at all, so
`all-traces` results are not relied on until an executability lemma is verified.

List the `exists-trace` lemmas found in each theory and ask the user which ones
show that the protocol can complete. Do NOT choose them yourself and do NOT
write new lemmas to fill this role.

If `tamarin-executability-lemmas.txt` does not exist, create it from
[tamarin-executability-lemmas.txt.template](assets/tamarin-executability-lemmas.txt.template)
and add one `<theory path> <lemma name>` line per lemma the user named. Use the
path exactly as `git ls-files` prints it.

If the file already exists, inspect it and ask the user before changing it.

If the user states that a theory deliberately has no executability lemma, record
`<theory path> -` as its only entry. A theory with no entry, a lemma listed
twice, `-` next to a lemma, or a line that is not `<theory path> <lemma name>`
fails `prove` mode. Report theories
that have no `exists-trace` lemma at all, and leave the decision to the user.

### 4. List helper lemmas and restrictions for review

Search the theories and report to the user, with file and line:

- every `restriction`
- every lemma annotated `sources`, `reuse`, or `use_induction`
- every rule annotated `no_derivcheck`
- every preprocessor flag that guards a lemma
- every action fact name that a lemma or restriction uses and no rule produces

These items shape what the other lemmas mean: a restriction removes traces from
consideration, and a `reuse` or `sources` lemma is assumed when proving later
lemmas. The user reviews whether each one is justified.

The last item is a likely mistake, not a design choice. A lemma about an action
that never occurs is verified vacuously, and Tamarin 1.12.0 prints no warning
for it even with `--quit-on-warning`. The check script fails on it by comparing
action names; it does not compare arguments or reachability, so still read each
lemma against the rules.

Do NOT add, remove, weaken, or strengthen restrictions or helper lemmas, and do
NOT add the `--auto-sources` flag, as part of this setup.

### 5. Wire the lemma run into CI

The lemma run command is `./scripts/tamarin-check.sh prove`. The skill arguments
may
contain `components=ci`, the only opt-in component: the `CI - Tamarin`
workflow. Report any other component name and ask.

Find the target first: a workflow named `CI - Tamarin`, else
`.github/workflows/ci-tamarin.yml`, else another workflow that already runs
`./scripts/tamarin-check.sh prove`.

- **A target exists.** Inspect it and propose, as a change plan, a separate
  `Tamarin Prove` job from
  [ci-tamarin.yml.template](assets/ci/ci-tamarin.yml.template) or the
  missing steps, and ask the user before changing the workflow.
- **No target, `ci` selected.** Create `.github/workflows/ci-tamarin.yml`
  from [ci-tamarin.yml.template](assets/ci/ci-tamarin.yml.template). Replace
  `__DEFAULT_BRANCH__` with the default branch
  (`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`;
  ask if it cannot be determined). The template provides the name
  `CI - Tamarin`, the job `Tamarin Prove`, `permissions: contents: read`,
  and actions pinned to full commit SHAs, and runs `wellformed` and `prove`
  in the Nix dev shell, which must provide `tamarin-prover`, `maude`, and
  coreutils. Without a flake, replace `nix develop -c` and the Nix steps with
  the project's Tamarin installation, and keep the names, permissions, and
  timeout.
- **No target, `ci` not selected.** Tell the user the command, that it must
  run outside hooks, and that `components=ci` creates the workflow. Do NOT
  create a workflow file outside the `ci` component.
- Ask the user for a realistic `TAMARIN_PROVE_TIMEOUT`. Do NOT raise it silently
  to get a run green; a timeout is a failed check. The job timeout must be
  longer than the load and prove runs of every theory together, so the
  script, not the runner, reports the timeout.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/tamarin-check.sh wellformed`
2. `./scripts/tamarin-check.sh prove`

If a well-formedness check fails, fix the theory. Do NOT drop
`--quit-on-warning`, set `--derivcheck-timeout=0`, or exclude the theory just to
get the hook green.

If a lemma is falsified, incomplete, or times out, report the lemma name and the
status to the user. Do NOT delete the lemma, add a restriction, or mark it
`reuse` to change the outcome.

## Important Notes

- A passing run is a result about the symbolic model only. It does not cover
  cryptographic implementations, entropy, key storage, or side channels, and
  this skill does not verify the protocol.
- The script was run against Tamarin 1.12.0 with Maude 3.5.1 on macOS and
  Linux. It reads the `summary of summaries` block, so tell the user to
  confirm the flags with `tamarin-prover --help` and re-run step 6 after a
  Tamarin upgrade.
- Tamarin prints Unicode symbols and aborts with
  `commitBuffer: invalid argument (cannot encode character ...)` when the
  locale is not UTF-8, which is the default in a minimal Linux container. The
  script sets `LC_ALL=C.UTF-8` for its own run when no UTF-8 locale is
  configured. Do NOT treat that abort as a theory error when running Tamarin
  by hand.
- Observational-equivalence theories that need `--diff` are not handled by the
  script. Exclude them with `TAMARIN_CHECK_EXCLUDE` and tell the user they need
  a separate check.
- Theories that need an oracle or a specific heuristic to terminate keep those
  settings in the theory or in `TAMARIN_EXTRA_ARGS`. Do NOT change proof
  strategy settings as part of this setup.
- The source scan for declared lemmas is line-based. A lemma inside a block
  comment is reported as unprocessed; remove or line-comment it instead of
  relaxing the check.

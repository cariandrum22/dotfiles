# CI workflow

Opt-in component `ci` of `/setup-assurance-governance`. It wires the gates of
the `protected-inputs` and `negative-controls` components into the
`CI - Assurance` workflow, `.github/workflows/ci-assurance.yml`:

| Job | Component | Runs |
| --- | --- | --- |
| `Protected Inputs` | `protected-inputs` | the script identity check, `./scripts/protected-inputs-check.sh` with the anchored manifest digest, and the mixed-change check |
| `Negative Controls` | `negative-controls` | `./scripts/negative-controls-check.sh` |

The job names are required-check names; keep them unique across workflows.

Each job fails while its list is empty, so each is added when its gate has
entries, not when the component is first set up:

- `Negative Controls`: in the change that adds the first controls the user
  approved, together with the pre-push hook
  ([negative-controls.md](negative-controls.md)).
- `Protected Inputs`: in the wiring pull request after the first manifest
  entries are merged, together with the hook ("Adding the first entries"
  in [protected-inputs.md](protected-inputs.md)).

The first of these changes creates the workflow; the second merges its job
into it (step 2). When neither gate has entries yet, create no workflow:
report which change will add each job, and stop. Apply this component only
together with, or after, at least one of the two components. With neither,
report that there is nothing to wire and stop.

## Steps

### 1. Find the target

Look for a workflow named `CI - Assurance`, else
`.github/workflows/ci-assurance.yml`, else another workflow that already runs
`protected-inputs-check.sh` or `negative-controls-check.sh`.

### 2. A target exists: propose a merge

Inspect it and present a change plan with the jobs or steps it lacks: the
`Protected Inputs` and `Negative Controls` jobs of
[ci-assurance.yml.template](../assets/ci/ci-assurance.yml.template), or the
steps of [protected-inputs/ci-steps.yml.template](../assets/protected-inputs/ci-steps.yml.template)
and [negative-controls/ci-steps.yml.template](../assets/negative-controls/ci-steps.yml.template)
for an existing job. Both step templates are indented for the `steps:` list
of a job. Ask the user before changing the workflow, keep its
project-specific triggers, runners, and steps, and do NOT duplicate a step
that already runs the same command. Report a job name that differs from the
table above when a quality profile requires that name.

### 3. No target: create the workflow

Create `.github/workflows/ci-assurance.yml` from
[ci-assurance.yml.template](../assets/ci/ci-assurance.yml.template). Replace
`__DEFAULT_BRANCH__` with the default branch
(`git symbolic-ref --short refs/remotes/origin/HEAD` without `origin/`; ask
if it cannot be determined). Then:

- Drop the job of a component that is not set up, and the job of a gate
  whose list has no entries yet (see above).
- `Protected Inputs` fails until the acceptance authority has set
  `PROTECTED_INPUTS_CHECK_SHA256` and `PROTECTED_INPUTS_MANIFEST_SHA256`
  from the head of the pull request that adds the job. Do NOT set the
  variables.
- Add `merge_group:` to the triggers when the repository uses a merge queue;
  the mixed-change step reads the group's base and head from that event.
- Ask the user for `NEGATIVE_CONTROLS_TIMEOUT` and keep the job timeout
  longer than the number of controls times that limit, so that the script,
  not the runner, reports a timeout.

The template provides `permissions: contents: read`, a timeout per job, a
checkout with `persist-credentials: false` (and `fetch-depth: 0` for the
mixed-change check), and actions pinned to full commit SHAs with the version
in a comment. Keep every `uses:` pinned; to change a version, resolve the tag
to its commit and update the comment in the same change. Do not write a SHA
from memory.

`Negative Controls` runs in the Nix dev shell, because the controls run the
project's checkers. Without a flake, replace `nix develop -c` and the Nix
steps with the installation of those checkers, and keep the names,
permissions, and timeout. `Protected Inputs` needs only `bash`, `git`, and
`sha256sum` of the runner.

### 4. Without the `ci` component

If the project has a workflow, propose the step templates as in step 2. If it
has none, tell the user that the gates run only locally, that the
protected-input check then runs without an anchor, and that `components=ci`
creates the workflow. Do NOT create a workflow file outside this component.

## Protected input

The workflow selects which checks run, so it is a protected input. Propose
the new workflow, and every later change to it, as its own pull request for
human review, never together with the work it checks. List it in the
protected-input candidates of the `protected-inputs` component.

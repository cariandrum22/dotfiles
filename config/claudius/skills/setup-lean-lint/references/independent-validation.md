# Independent Proof Validation

Opt-in component of `/setup-lean-lint`. Skip it unless the user asked for it. It
is separate from the proof gate script. The user chooses the recipe; do NOT
choose one for them and do NOT add one to CI without approval. In CI the
recipe runs as the `Lean Independent Validation` job of the `ci` component;
replace `__LEAN_VALIDATION_COMMAND__` in its template with the command the
user chose.

The recipes are ordered from weakest to strongest. The behavior below was
observed with Lean 4.36.0 (Lake 5.0.0) on Linux. Read `lake help check` and
`lake help comparator` from the project's own toolchain before proposing
commands, because both commands are recent and their options may change.

Tell the user which of these commands you could not run in the current
environment. Do NOT report a recipe as passing unless it ran and exited 0.

## Kernel replay of the build output

Lean toolchains from 4.33.0 on ship `leanchecker` (the earlier external tool is
named `lean4checker`). After `lake build`, run:

```sh
lake env leanchecker TODO(user)  # module names to replay
```

It replays the stored declarations of those modules through the kernel. It
trusts that the `.olean` files are structurally well formed, and it accepts
axioms: a module whose theorem uses `sorry` or a custom `axiom` still exits 0.
It does not replace the axiom audit of the proof gate.

## `lake check` (Lean 4.35.0 and later, Linux only)

```sh
lake check
```

It takes no targets. It builds the package's default targets inside a sandbox,
exports them, replays the export through the kernel, and rejects every axiom
other than `propext`, `Quot.sound`, and `Classical.choice`. That list is fixed.

| Situation | Exit status |
| --- | --- |
| Every declaration accepted, only the three standard axioms used | 0 |
| A theorem uses `sorry` (`Axiom 'sorryAx' is not permitted; it is used by ...`) | 1 |
| A theorem uses a custom `axiom` | 1 |
| A theorem uses `native_decide` (its `_native` axiom is not permitted) | 1 |
| The sandbox could not be created (a `bwrap:` message, then `Child exited with 1`) | 1 |
| `lake-manifest.json` is missing, or `bwrap` is not found | 2 |

- It checks only what the default targets build. A module that no default
  target reaches is never checked. With no default targets at all, Lean 4.36.0
  exited 0 and reported `Uses no axioms` although the help text promises
  status 2, so run `lake check-build` first and treat its failure as a failed
  check.
- Read the exit status, not the log. A rejected run still prints
  `Lean default kernel accepts the solution` after the axiom error.
- Exit status 1 with a `bwrap:` line means nothing was checked. Report it as
  "could not run", not as a rejected proof.
- `lake check --paranoid` also runs the other checkers bundled with the
  toolchain: `leanchecker-paranoid`, `lean4lean`, `nanoda`, `con-leche`, and
  `con-ron`. Every one of them must accept.
- It exports the whole environment, including Lean's own library. A project
  with one small module took over a minute; give the step its own time limit.
- It has no theorem list and no statement to compare against. It shows that
  what was built is accepted by the kernel with standard axioms only. It does
  NOT show that a theorem states what a trusted party intended; that is the
  comparator recipe.
- Do NOT pass `--inadvisably-no-sandbox` to make it run.

## `lake comparator` (Lean 4.35.0 and later, Linux only)

```sh
lake comparator                      # reads ./comparator.json
lake comparator --config TODO(user)  # another configuration file
```

It judges a solution module against a trusted challenge module. Both are
modules of the project. The challenge is a Lean file that states each theorem
with `sorry` as its proof; the solution states and proves the same theorems.
Every name in `theorem_names` must have exactly the challenge's statement in
the solution, depend only on the permitted axioms, and be accepted by the
kernel.

```json
{
  "challenge_module": "TODO(user)",
  "solution_module": "TODO(user)",
  "theorem_names": ["TODO(user)"],
  "permitted_axioms": ["TODO(user)"]
}
```

All four keys are required, and `permitted_axioms` has no default: leaving it
out is a configuration error. `definition_names` and `external_kernels` are
optional; see `lake help comparator`.

| Situation | Exit status |
| --- | --- |
| Accepted (the last line is `Your solution is okay!`) | 0 |
| The solution's statement differs (`Challenge and solution theorem statement do not match: '<name>'`) | 1 |
| The solution uses `sorry`, a custom `axiom`, or `native_decide`, also through a helper lemma (`Illegal axiom detected: '<name>'`) | 1 |
| A name in `theorem_names` does not exist in the challenge (the exporter aborts) | 1 |
| The sandbox could not be created (a `bwrap:` message) | 1 |
| The configuration is missing, unreadable, or lacks a required key; `lake-manifest.json` or `bwrap` is missing | 2 |

- `--paranoid` runs the same additional checkers as `lake check --paranoid`.
  Use it whenever the proof may be adversarial.
- It exports only what the named theorems depend on, so it is much faster than
  `lake check`.
- The user supplies every value in `comparator.json` and decides who owns the
  challenge file and where it is kept. Do NOT derive the challenge from the
  solution; a challenge copied from the code under test compares the code with
  itself.

## Sandbox requirements

Both commands run the build inside `bubblewrap` (`bwrap`), which needs Linux
user namespaces. On macOS they exit with status 2 without checking anything.
That is a failed check, not a pass.

- Install `bubblewrap` from the system package manager. `COMPARATOR_BWRAP`
  names a different executable.
- `lake-manifest.json` must exist before the run, because the sandbox cannot
  write to the project directory. Commit it.
- Only `.lake` is writable inside the sandbox, and only dependency resolution
  has network access.
- Inside a container the default settings are usually not enough. With Docker,
  `bwrap` failed with `No permissions to create new namespace` under the
  default profile, and with `pivot_root: Operation not permitted` when only
  `--cap-add SYS_ADMIN` was added. The narrowest setting that worked was:

  ```sh
  docker run --security-opt seccomp=unconfined --security-opt systempaths=unconfined ...
  ```

  `--privileged` was not needed. The directory `/run/user` must also exist in
  the image; `bwrap` cannot create it on the read-only root.
- These options weaken the container's own isolation. Whether that is
  acceptable on a CI runner is the user's decision. Do NOT add them to a
  workflow without approval, and do NOT fall back to
  `--inadvisably-no-sandbox`.
- A host that restricts unprivileged user namespaces needs the equivalent
  permission for `bwrap`. Confirm with one run on the actual runner before
  relying on the step.

### GitHub-hosted `ubuntu-24.04` runners

Ubuntu 24.04 restricts unprivileged user namespaces through AppArmor. A
`bwrap` that is not installed setuid, such as the one from nixpkgs, then fails
with `bwrap: setting up uid map: Permission denied`, followed by
`error: Child exited with 1`. Nothing was checked; report it as "could not
run". The run passed once the restriction was lifted for the job:

```sh
sudo sysctl -w kernel.apparmor_restrict_unprivileged_userns=0
```

This weakens the isolation of the runner: every later step of the job may
create user namespaces. Whether that is acceptable is the user's decision.

- Ask the user before adding the step, and say what it weakens. Do NOT add it
  silently, and do NOT add it to make a red job green.
- The workflow template of the `ci` component carries the step commented out.
  Uncomment it only after the user approved, and record in the comment who
  approved it. Until then, leave a `TODO(user)` line in the summary: "Lift
  the user-namespace restriction for the Lean Independent Validation job?"
- Put the step in the validation job only, directly before the recipe, so
  that no other job runs with the weaker setting.
- The alternatives are a self-hosted runner whose policy allows `bwrap`, or
  not running the recipe in CI. Never `--inadvisably-no-sandbox`.

# Qualify Toolchain

Keep the records that a verification route needs before anyone relies on it.
A route is the chain of tools that turns source into a checked result, for
example a Rust-to-proof-assistant extraction with its proof checker, or a
bounded model checker with its solver.

`$ARGUMENTS` selects the mode:

- `new-trial <route>` drafts `docs/qualification/<route>/trial-NNN.md`.
- `check [<route>]` reports, per gate, which evidence is recorded, missing,
  or stale. Without a route, it covers every route under
  `docs/qualification/`.
- `compare <route-a> <route-b>` drafts a measured comparison of two routes
  for an ADR.
- With no argument, run `check`.

`<route>` is a lowercase slug such as `rust-extraction-lean` or `kani`.

## Authority and limits

- Qualification of a route for a stated scope is a decision of the person who
  holds that authority in the project. It is recorded with
  `/decision-record` in `docs/decisions/`. This skill drafts trial records and
  reports facts. It never writes a verdict, never changes the state of a
  route, and never fills a `TODO(user)` field from inference.
- A trial record is evidence, not a decision. A passing lint, gate, or tool
  run is not qualification, and a zero exit status alone is not a pass.
- Separate the roles in every record: who ran the trial (a person, or an AI
  system or tool and the person who directed it), who reviewed it, and the
  limits of that reviewer's independence. Work you produce is attributed to
  the AI system and to the person who directed you. It is not a review.
- Re-running results with a tool or an AI system can support a record. It is
  never the reproduction by another person that a route needs.
- If the repository carries its own qualification procedure (look under
  `.agents/skills/`, `.claude/skills/`, and `docs/`), that copy governs.
  Follow it and do not edit it.
- Pin files, gate scripts, manifests of required theorems, harnesses, or
  models, and CI definitions are protected inputs. Propose a change to one as
  a separate, clearly labeled change. Never change one to make a trial pass.

## Locate the records

1. If `docs/qualification/README.md` is missing, propose creating it from
   [qualification-README.md.template](assets/qualification-README.md.template)
   and ask before writing it. Replace no `TODO(user)` field yourself.
2. Read [gates.md](references/gates.md) for the gate list, what counts as
   evidence for each gate, and what each existing gate skill does and does not
   provide.

## Mode: new-trial

1. Ask for the purpose of the trial and the gates it is meant to provide
   evidence for. Do not pick them yourself.
2. Number the trial with the next unused `NNN` for that route. Never reuse a
   number, including the number of a failed or abandoned trial.
3. Create the file from [trial.md.template](assets/trial.md.template),
   replacing `__ROUTE__` and `__TRIAL__`. Keep every section and table
   header; the check reads them.
4. Fill only facts you can read from the repository or tool output: source
   revision, pin files and the versions they hold, digests you computed, the
   commands you ran, and their full results. Resolve every mutable tag or
   branch name to an immutable identity, and every downloaded artifact to a
   digest, including a solver or backend bundle a verifier installs at run
   time (`Verifier bundle digests`). When the project binds releases with
   `/setup-release-provenance`, compute the `Verified configuration digest`
   for the configuration this run used, as its
   `references/release-binding.md` describes; otherwise write `-`. Leave
   the rest as `TODO(user)`.
5. Write a URL as an autolink (`<https://...>`). For a negative control or
   exit condition that cannot apply to the route, write
   `n/a — <reason>` in its observed column; the check reports it as `n/a`
   for a reviewer, never as a pass. Do not mark a row n/a to avoid running
   a control the route can run.
6. Record failures, timeouts, unknown results, and every exclusion as
   observed. Do not rerun with weaker settings, broader assumptions, or fewer
   obligations to obtain a pass. If a setting must change, that is a new trial
   with its own record, and the change is listed under "Deviations".
7. If earlier trials of the route failed, list their barriers under
   "Earlier failures carried as regression cases" and say for each whether it
   is resolved, retained as a reviewed assumption, or still open.
8. Report the path, the gates the trial provides evidence for, and the
   fields left for a person.

## Mode: check

1. Run the mechanical check from the repository root (Python 3.15 or newer):

   ```sh
   python3 <skill-dir>/assets/qualification-check.py.template [<route> ...]
   ```

   `<skill-dir>` is the directory this `instructions.md` was loaded from.
   If you cannot read or run files there (a sandbox limited to the
   workspace), do not work around it: print the command, with that path,
   for the user to run, or propose copying the script into the repository
   as below.

   It verifies required fields, evidence paths, input digests, and recorded
   tool versions against the named pin files, and reports an exit condition
   observed `yes` or a negative control with an unexpected outcome as
   `blocked`. It prints one line per fact and a per-gate summary. Exit
   status: 0 no finding, 1 findings, 2 nothing could be checked. Read
   [gates.md](references/gates.md) for what each status means. If the user
   wants the check in the repository, propose
   `scripts/qualification-check.py` as a separate change.
2. Add what the script cannot see. For each gate, report as facts:
   - the trials that provide evidence, and whether that evidence is present,
     missing, stale, or held outside the repository
   - whether a change since the trial touches the route's pins, inputs,
     source, or configuration (`git log` on those paths)
   - the decision records under `docs/decisions/` that reference the route,
     or "none found"
3. Present the result as a table of facts. Do not write "qualified", "passes",
   or any other verdict, and do not classify a gate as carried forward. That
   classification needs an impact argument and belongs to the decision.

## Mode: compare

1. Confirm the obligation the comparison serves and the production slice both
   routes are measured on. A comparison on a small mirror of the code does not
   justify a route.
2. Draft `docs/qualification/comparisons/<route-a>-vs-<route-b>.md` from
   [comparison.md.template](assets/comparison.md.template), replacing
   `__ROUTE_A__` and `__ROUTE_B__`. Link the trial
   records of each route; write "not measured" where no trial exists.
3. Point the user to `/adr new` for the choice itself. The ADR answers the
   questions in the verification-route checklist of `/adr`
   (`references/verification-route.md` in that skill) and cites this
   comparison as its evidence. Do not copy that checklist here.

## Report

Finish with:

- the files drafted, with paths
- per gate: evidence recorded, missing, stale, or outside the repository
- what was not run or could not be read
- the fields and decisions that remain with a person

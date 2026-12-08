# Protected inputs identity check

The `protected-inputs` component of `/setup-assurance-governance`. Templates
are in `assets/protected-inputs/`.

Accepted work is judged against inputs that a person fixed before the work
was evaluated: requirements and specifications, approved theorem
statements and the definitions they use, manifests of required theorems,
harnesses and models, expected results, allow-lists, gate scripts, CI
definitions, and the agent procedures that select which checks run. This
component records the approved identity of each such file and checks, at
evaluation time, that the files evaluated still have that identity.

## What the setup creates

- `docs/assurance/protected-inputs.sha256` from
  [protected-inputs.sha256.template](../assets/protected-inputs/protected-inputs.sha256.template),
  with no entries. The check fails until the user adds entries.
- `scripts/protected-inputs-check.sh` from
  [protected-inputs-check.sh.template](../assets/protected-inputs/protected-inputs-check.sh.template),
  made executable.
- A hook and CI steps (below).

If either file exists, inspect it and ask before changing it. If the project
already keeps approved identities elsewhere (a sealed manifest, a signed
list), that record governs; report the overlap and do not create a second
one.

## The manifest is a human record; the skill only proposes

The skill never adds an entry to the manifest on its own authority: an
entry exists only when the acceptance authority merges it (see "The form of
a proposal" below). The skill reports a **candidate list** in its summary,
one line per file:

```text
<path>  <current sha256>  <why it is a candidate>  <unknowns>
```

Build the candidate list from:

- specification directories and files, invariant and Claim records that state
  required properties, expected-result fixtures, oracles
- manifests of required theorems, harnesses, models, or controls (for example
  `kani-harnesses.txt`, `tla-models.txt`, `docs/assurance/negative-controls.txt`)
- allow-lists and policy files (`deny.toml`, `crate-deps.toml`, axiom or
  lint allow-lists)
- gate scripts under `scripts/`, hook definitions, `flake.nix` hook wiring,
  `.github/workflows/`, and other CI definitions
- project agent procedures under `.agents/skills/` or `.claude/skills/` that
  choose checks
- `scripts/protected-inputs-check.sh` itself

Propose a `#@protected-dir` line for each directory where an added file
would change which checks run or what they accept. State that the digests
are those of the current working tree, which nobody has approved yet.

The user reviews the content of each file, decides which are approved, and
adds the entries, for example with
`sha256sum <files> >>docs/assurance/protected-inputs.sha256`. Recording the
approval (who, when, under which authority) belongs in the project's
decision record (`/decision-record`) or the Claim record (`/claim`); leave
those fields `TODO(user)`.

### The form of a proposal

When the user asks for the proposal as a change rather than as a list, the
skill may prepare it as a **pull request that is never merged by the skill
or by the person who directed it**:

- It changes only the manifest. Every file it touches is listed at its
  head, so the mixed-change check passes with its notice.
- Its title and description say that it is a proposal: the digests are
  those of the files at its head commit, nobody has approved them, and
  merging it is the approval.
- It is opened as a draft or labeled so that it is not merged by accident.
  The skill never merges it, approves it, enables auto-merge on it, or sets
  the repository variables.
- Only the acceptance authority merges it, after reviewing the content of
  every listed file and recording the decision, by the sequence in
  "Updating the anchored digests for an approved change" below.

An entry exists only once that pull request is merged. Until then the
manifest on the base branch has no entries and the check fails closed.

### Adding the first entries

The hook and the CI job of this component fail while the manifest has no
entries, so neither is wired before the first entries are merged. The
sequence has two pull requests:

1. **Before.** Every gate script, manifest of required items, allow-list,
   hook definition, and CI workflow that the manifest will list is already
   on the base branch. The `protected-inputs-check` hook and the
   `Protected Inputs` job are not.
2. **The proposal.** A pull request that adds only the entries, with the
   digests of the files at its head commit, in the form above. The
   acceptance authority reviews it and merges it; that merge is the
   approval. No CI job checks the manifest yet, so no repository variable
   is needed for it.
3. **The wiring.** After that merge, a pull request of its own adds the
   hook (the `flake.nix` or `.pre-commit-config.yaml` change below) and the
   `Protected Inputs` job (the `ci` component; see [ci.md](ci.md)). Both
   files are listed, so the same pull request updates their entries, as
   "Updating the entries of listed files" below describes. The acceptance
   authority computes both digests from its head commit, sets the
   repository variables, re-runs the job, and merges it. Until then the
   job fails closed.
4. Only then is the job proposed as a required status check
   (`/setup-github-guardrails`), as its own change.

A quality profile that numbers these steps (for example steps 15 and 15b of
`assured-rust-backend`) describes the same sequence. A project whose
workflow already runs the check before the first entries (an existing
setup) keeps it: the job fails until the authority sets the variables from
the head of the proposal, and the proposal then changes only the manifest.

### Updating the entries of listed files

Once the hook is wired, a commit that changes a listed file fails the hook
(`<path> does not match the manifest`) unless the same commit also updates
that file's entry. This is the intended form of a protected-input change,
not a violation of the separation rule:

- The change to a listed file and the update of its entry go in the same
  commit. The change contains no other file; the work that the input is
  used to accept goes in a separate pull request, so the mixed-change check
  passes with its notice.
- The new manifest has a new digest, so `PROTECTED_INPUTS_MANIFEST_SHA256`
  must be updated by the acceptance authority before that pull request can
  pass, by the sequence in "Updating the anchored digests for an approved
  change" below. A change to the check script itself also needs
  `PROTECTED_INPUTS_CHECK_SHA256` updated.
- The entry is updated with the digest of the reviewed content, never
  regenerated for the whole manifest, and never to make a failing check
  pass on content nobody reviewed.

The rule "never in the same change as the files they protect" applies to
the first entries only: an approval of identities is not mixed with the
creation of the files it approves. An update of an entry always travels
with the change to its file.

## Check behavior

`scripts/protected-inputs-check.sh` runs from the repository root. It uses
`sha256sum`, or `shasum -a 256` where `sha256sum` is missing, and works with
bash 3.2 and newer. Set `PROTECTED_INPUTS_MANIFEST` to use another manifest
path.

It fails, and says that the inputs are not verified, when:

- no hash tool is found, or the manifest is missing, a symbolic link, or not
  a regular file
- the manifest lists no entries
- a line is malformed (not `<64 lowercase hex><space><space or *><path>`),
  has a carriage return, or uses an unknown `#@` directive
- a path is absolute, contains `.` or `..` segments, begins with `-`,
  resolves through a symbolic link to a place outside the repository, or is
  itself a symbolic link
- a path is listed twice, or the manifest lists itself
- a listed file is missing or its digest differs
- a declared protected directory is missing, or contains a file that has no
  entry (including untracked files in a local checkout), or a file whose name
  contains a newline (the directory is listed NUL-separated, so no name can
  hide behind another)
- `--expect-manifest-sha256` is given and is empty, malformed, or differs
  from the manifest's digest

## Mixed-change check

A change to a protected input is reviewed on its own, never together with
the work it is used to accept. `--changed-since <base-rev> [--head <rev>]`
checks this for a range of commits. It lists the files changed from the merge
base of `<base-rev>` and `<rev>` (default `HEAD`) up to `<rev>`, with
`git diff --name-status -M`, and sorts each into protected and other:

- **Protected** means the manifest file itself, a path with an entry, or a
  path under a `#@protected-dir` directory, in the manifest at the merge base
  **or** at the head. Using both means a change cannot unprotect a file by
  dropping its entry in the same range.
- A **rename** (or a copy git reports) counts its old and its new path
  independently. Moving a file across the protection boundary, in either
  direction, therefore changes a protected path and another path, and fails
  as a mixed change. To move a file out of protection, first remove it from
  the manifest (a protected-input change of its own), then move it.
- A **deletion** of a protected path is a protected change.
- The manifest at each revision is read with the checks of the identity
  mode: it must be a regular file in that commit (not a symbolic link);
  every entry and `#@protected-dir` path must be canonical and relative (a
  trailing `/` is rejected, as in the identity mode); every entry must be a
  regular file and every declared directory a directory in that commit; no
  entry may repeat or name the manifest. The two manifests together must
  list at least one file. A manifest with no entries at the merge base is
  accepted only because the head's entries then define the protected set
  (the change that adds the first entries).

Results:

- protected and other files both changed: it fails and says that the two must
  be reviewed as separate changes, listing both groups
- only protected inputs changed: it passes with a notice that the change
  needs the protected-input review and the decision that approves it
- only other files changed, or nothing changed: it passes

It fails closed, and says that nothing was verified, when git is missing, the
directory is not a repository, the clone is shallow (a merge base computed
from a truncated history can be wrong), either revision is not a commit in
the clone, there is no merge base, the manifest exists at neither revision,
the manifest at either revision is malformed or fails a check above, both
manifests list no file, or a changed path contains a newline. It reads
only the local clone and never fetches. It compares
commits only: uncommitted files are not part of the range. It needs no hash
tool and is a separate run from the identity check, so it does not accept
`--expect-manifest-sha256`.

In CI it runs for `pull_request` and `merge_group` events, with the base
and head taken from the event (`github.event.pull_request.base.sha` and
`.head.sha`; `github.event.merge_group.base_sha` and `.head_sha`). Any other
event that reaches the step fails it. GitHub tests a pull request on a merge
commit whose first parent can be a newer base tip than the event's base;
comparing against that merge commit would count the base's own newer commits
as part of the change. With the event's head, the range is exactly the pull
request's commits. The checkout must use `fetch-depth: 0`, and the workflow
must list `merge_group` among its triggers when the repository uses a merge
queue.

In a merge queue the step sees the group, not the pull request. A group
that holds a protected-input pull request together with another pull
request (or, if `base_sha` is not the parent of the pull requests ahead in
the queue, which this skill has not verified, a group behind another
pull request) fails as a mixed change, even though each pull request alone
passed. Merge protected-input pull requests when nothing else is queued, or
set the queue's maximum group size to 1; the failure is closed, not open.

What it does not show: that the protected-input change was reviewed or
approved (only review and the decision record show that), or anything about
a file that is neither listed nor under a declared directory. A pull request
that edits the CI steps themselves runs its own edited steps; that change is
itself a protected-input change if the workflow is listed.

### Why directory directives

Coverage is declared with `#@protected-dir <directory>` comment lines:

- They keep the file in `sha256sum` format; `sha256sum -c` skips them, so
  the entries can be checked with standard tools too.
- A directory rule denies additions by default: a new gate script or
  workflow placed there fails until someone adds its entry in a reviewed
  change. A list of files alone cannot detect an addition.
- Directories avoid glob semantics, which differ between shells (bash 3.2 has
  no `**`) and tools, and which would make the protected set depend on the
  matcher.

Declare narrow directories. A directory that also holds generated or
unrelated files makes the check fail on each of them.

## Anchoring the manifest and the script

A check cannot vouch for itself. A changed script can skip any test, and a
changed manifest can record any digest. The identities of the manifest and
the script must therefore be held somewhere the producer of the change
cannot alter in that change:

1. **Repository variables.** [ci-steps.yml.template](../assets/protected-inputs/ci-steps.yml.template)
   reads `PROTECTED_INPUTS_CHECK_SHA256` and
   `PROTECTED_INPUTS_MANIFEST_SHA256` from repository variables. CI verifies
   the script with `sha256sum -c` before running it, then passes the
   manifest digest to `--expect-manifest-sha256`. A commit cannot change a
   repository variable, so updating it after review is the acceptance
   authority's act of approving a new manifest. An empty variable fails.
   How a reviewed change to the manifest or the script gets through is
   described below.
2. **Required review.** CODEOWNERS entries for the manifest, the script, the
   declared directories, and `.github/workflows/`, with required code-owner
   review and the check as a required status check. Propose these through
   `/setup-github-guardrails`.

### Updating the anchored digests for an approved change

A pull request that changes the manifest or the check script fails the
identity step, because its digest differs from the repository variable.
This is intended: the variable is the approval. The sequence that does not
deadlock:

1. The pull request changes only protected inputs (the mixed-change step
   passes with its notice) and gets the protected-input review.
2. The acceptance authority computes the new digest from the reviewed
   commit itself, records the decision, and sets the variable to it:

   ```sh
   sha=<reviewed head commit>
   git show "${sha}:docs/assurance/protected-inputs.sha256" | sha256sum
   git show "${sha}:scripts/protected-inputs-check.sh" | sha256sum
   ```

   Keep the braces and the quotes: in zsh, `$sha:s...` is read as a
   modifier of `$sha`, and `git show` then prints nothing, whose digest
   (`e3b0c442...`) is the digest of empty input.
3. Re-run the failed job of that pull request; it now passes. Merge it at
   once (or let the merge queue take it alone).

Trade-off, stated plainly: from step 2 until the merge, the base branch
and every other open pull request fail the identity step, because they
still carry the old manifest. A re-run does not help them: a re-run reuses
the merge commit of the original event, so each needs a new event (a push,
or updating the branch) after the merge. Keep the window short. The
alternative, accepting both the old and the new digest for a while, is not
offered: it would let a change that restores the old content pass during
that time, and the script takes exactly one expected digest. A person who
can change repository variables can approve any manifest this way; where
that person also produces the work, say so in the Claim record.

Do not pin the digests as literals in a workflow file that the manifest also
lists: each file's digest would depend on the other's. If the project insists
on literal pins, that workflow file cannot be in the manifest and its
protection rests on review alone; say so.

## What a pass shows and does not show

Report each run in these terms:

- It shows that the listed files have the digests recorded in the manifest
  that was read, and that the declared directories contain no unlisted file.
  With the CI anchor, it also shows that the manifest and the script match
  the digests held in the repository variables.
- It does not show that the content of any file is correct or approved. It
  checks identity only.
- It does not cover files that are neither listed nor under a declared
  directory, such as a definition a protected specification imports from
  elsewhere. List those too.
- For a pull request, CI runs the workflow from the change itself. A change
  that removes or edits the CI steps disables them; only review of that
  change and the required status check catch it.
- A person who can change repository variables, CODEOWNERS, or branch
  protection can bypass all of this. Where that person also produces the
  work, protection against them is procedural and their assessment of their
  own work is not independent; the Claim record must say so.
- The local hook runs without an anchor and says so. It catches accidents
  early; it is not the acceptance check.

## When the check fails

Report the files that differ and show the diff against the last approved
revision. Then either restore the approved content, or prepare a separate
change that updates the input and its manifest entry and names the decision
it needs. Never regenerate the manifest, delete an entry, or remove a
`#@protected-dir` line to make the check pass, and never do it in the same
change as the work the inputs are used to accept.

## Hooks and CI

- Path A (`git-hooks.nix`): [hooks.nix.template](../assets/protected-inputs/hooks.nix.template).
  It needs the `mkHook` helper from `/setup-local-quality-loop components=git-hooks`.
- Path B (pre-commit): [pre-commit-hooks.yaml.template](../assets/protected-inputs/pre-commit-hooks.yaml.template).
- While the manifest has no entries the hook fails every commit. Do not
  wire it before the first entries are merged: propose it in the wiring
  pull request of "Adding the first entries" above.
- CI: the `ci` component creates or merges the `Protected Inputs` job of
  `CI - Assurance`; see [ci.md](ci.md). Without it, propose the steps of
  [ci-steps.yml.template](../assets/protected-inputs/ci-steps.yml.template)
  for the existing workflow and ask before changing it. They verify the
  script, run the identity check, and, for pull requests and merge queue
  groups, the mixed-change check. Confirm the checkout uses
  `fetch-depth: 0` and do not add a `git fetch`. The workflow is itself a
  protected input: propose the change as its own pull request, the wiring
  pull request of "Adding the first entries". Do not propose the job as a
  required status check until the first entries are merged and the
  repository variables are set. If the
  project has no CI, say that the check then runs only locally and without
  an anchor.

Tell the user to set both repository variables only after reviewing the
manifest and the script; do not set them on the user's behalf.

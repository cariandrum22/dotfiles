# `commitlint` component

Enforce Conventional Commits with
[commitlint](https://commitlint.js.org/): one configuration, a `commit-msg`
hook, a `pre-push` hook, and the CI steps for commit messages and the pull
request title.

In this file, `$ARGUMENTS` means the commitlint scope list in the skill
arguments, without the profile name and the `components=...` token. It is
optional, for example `api,web,ci,deps,docs,nix,scripts,tooling`.

Component `commitlint` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`, with the `mkHookWithStages`
  helper. If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.

The hooks take `commitlint` from `pkgs.commitlint` by store path, and that
package bundles `@commitlint/config-conventional`. The project needs no
`package.json` and no Node installation for this component. Do not add
`commitlint` to `devShells.default.packages` by hand: the hooks declare it as
their `package`, so `enabledPackages` puts it into the dev shell.

## How the gate fails

Every command names the configuration with
`--config commitlint.config.cjs`, so a configuration in a parent directory or
a missing file cannot change the result.

| Situation | Result |
|---|---|
| The configuration file is missing | commitlint exits non-zero |
| A preset in `extends` cannot be resolved | commitlint exits non-zero |
| The configuration has no rules | commitlint exits 9 |
| The commit range is empty | commitlint exits 0 without linting anything |
| The message file is empty | commitlint exits 0 without linting anything |

The last two are why the pre-push script and the CI steps count the commits
and test the title themselves before they call commitlint.

## Steps

### 1. Determine the scope list

Read [commitlint/scope-taxonomy.md](commitlint/scope-taxonomy.md) and build
the final scope list before writing any file.

- If `commitlint.config.cjs` exists, its `scope-enum` is the continuity
  baseline.
- If `$ARGUMENTS` is given, it is the desired baseline: normalize spelling
  and duplicates, and warn about scopes that map to no repository area.
- Otherwise infer the scopes from the repository structure as the taxonomy
  reference describes.

The list must not be empty. commitlint accepts every scope when `scope-enum`
has an empty list.

### 2. Create or update `commitlint.config.cjs`

Create the file in the project root from
[commitlint.config.cjs.template](../assets/commitlint/commitlint.config.cjs.template).
Replace `__SCOPES__` with the scopes as JavaScript array entries.

If the file already exists:

- inspect the current rules and `scope-enum`
- report the proposed scope/rule delta and ask the user before changing it
- preserve the current non-scope rules unless the user approves tightening them
- update only the scope list and any approved, clearly missing baseline rules
- preserve scope ordering where possible

All rules of the template are errors. A rule at warning level does not fail
the hook, so the template has none.

### 3. Create `scripts/commitlint-pre-push.sh`

If the script does not exist, create it from
[commitlint-pre-push.sh.template](../assets/commitlint/commitlint-pre-push.sh.template)
and make it executable.

The script reads the pushed range from `PRE_COMMIT_FROM_REF` and
`PRE_COMMIT_TO_REF`. pre-commit and prek set these variables for a `pre-push`
hook; they do not forward the ref lines that git writes to the hook's stdin.
When the runner gives no range (a push that includes a root commit), the
script starts at the merge base with the remote's default branch, or else
lints every pushed commit that is on no remote-tracking ref. It never lints
only the tip, and a missing or half range is an error.

If the script already exists, inspect it and ask the user before changing it.
A script that reads the range in a `while read` loop from stdin lints
nothing under pre-commit or prek and always passes: report that as a defect.
Merge the missing range detection without replacing project-specific logic
unless the user approves.

### 4. Add the hooks to `flake.nix`

Add the hooks from
[hooks.nix.template](../assets/commitlint/hooks.nix.template) to the
`hooks = { ... }` block of `git-hooks.lib.${system}.run`:

- `commitlint` runs on `commit-msg` and lints the message file.
- `commitlint-pre-push` runs on `pre-push` and lints every commit in the
  pushed range. `always_run` keeps it from being skipped when the commits
  change no files.

Do NOT duplicate hooks that already exist. If they exist in a different
style, inspect the current implementation and ask the user before
replacing or rewriting it. Hooks that call a bare `commitlint` depend on the
caller's `PATH` and on a `commitlint.config.cjs` lookup; propose the template
form.

### 5. Hand the CI steps to the lint workflow

[ci-steps.yml.template](../assets/commitlint/ci-steps.yml.template) defines
three steps: commit messages on push, commit messages on pull requests, and
the pull request title. The title is linted with the same configuration
because it becomes the subject of a squash merge. GitHub appends ` (#<number>)`
to that subject, so the step lints the title with that suffix: a title that
fits `header-max-length` only without the suffix fails here, instead of
leaving an over-long subject on the default branch.

- The `commitlint-pre-push` hook skips commits that are already on a
  remote-tracking ref, such as the squash merges of the default branch
  merged into a feature branch. They were checked where they were made; the
  hook still lints every new commit of the push.

- The steps read only the local clone and make no network call. They need
  the checkout to use `fetch-depth: 0` and fail on a shallow clone; the
  checkout can use `persist-credentials: false`.
- The pull request step lints the commits between the base branch and the
  merge commit that GitHub checks out. It fails when that range is empty.
- The title and a single pushed commit are piped to commitlint on stdin, not
  passed with `--edit`. `--edit` drops every line that starts with `#`, so a
  title such as `#12 fix login` would pass without being linted.
- A message that matches an `ignores` entry of the configuration or a
  commitlint default ignore, such as `Merge ...`, passes without being
  linted. This also holds for a pull request title.

This component does not create or edit workflows.
`/setup-nix-flake components=ci-lint` inserts the steps into the lint
workflow when the commitlint hooks are present; tell the user to run it if
this run does not. `pre-commit run --all-files` in CI runs only `pre-commit`
stage hooks, so these steps are the only CI check of commit messages.

## Important Notes

- Scopes reflect stable repository domains, not transient implementation
  details. Prefer omitting a low-signal scope over adding an unstable one.
- `scope-empty` is disabled, so a scope is optional.
- Prefer continuity over churn: optimize an existing taxonomy incrementally.
- `/setup-github-guardrails` checks that the commit message and pull request
  title steps are still present. It does not write them.

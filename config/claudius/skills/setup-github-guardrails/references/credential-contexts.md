# Credentials per execution context

Step 7 of `/setup-github-guardrails`. Work in a repository runs in three
kinds of context:

- **evidence**: jobs and workers that build, test, prove, or scan the change.
  This includes unreviewed code from a pull request, automated workers, and
  AI agents.
- **acceptance**: the checks that compare that evidence with the protected
  inputs (gate scripts, the protected-input identity check, record checks).
- **release**: the job that publishes, deploys, or signs.

The contexts must not share credentials. A credential that can publish,
deploy, or sign must be reachable only from the release context, and never
from a worker that runs unreviewed code, including an AI agent and this
skill's own session. Each context runs as its own job, with its own token
and only the secrets that job needs.

## What the script checks

`scripts/workflow-credentials-check.py`, copied from
[workflow-credentials-check.py.template](../assets/workflow-credentials-check.py.template),
reads `.github/workflows/*.yml` and `*.yaml` and fails on:

| Finding | Why |
| --- | --- |
| A job started by `pull_request_target`, `workflow_run`, or `issue_comment` that checks out or runs pull request code or artifacts and can read a secret or holds a write token | These events run with the base repository's secrets and token, also for a fork |
| A job reachable from `pull_request`, `pull_request_review`, or `pull_request_review_comment` that reads a secret other than `GITHUB_TOKEN` | Pull request code runs in that job and can read the secret |
| A release secret read outside a declared release environment | Only environment protection rules keep other jobs away from it |
| A release-environment job that also runs a declared evidence or acceptance step, or that an event other than `push`, `release`, `schedule`, `workflow_call`, or `workflow_dispatch` can start | The contexts must be separate jobs; an allow-list also covers events added later |
| No top-level `permissions`; `permissions:` that is null (no value), a scalar other than `read-all`, a value other than `read`, `write`, or `none`, or `write-all` | The token defaults to the repository setting, which can be write |
| `id-token: write` outside a release environment | An OIDC token can be exchanged for cloud or registry credentials |
| A call to a local reusable workflow that is not among the checked files | Its jobs would go unchecked |

It also prints a `NOTE` for every job on a self-hosted runner, for the
checklist below.

Rules of reading, chosen to fail closed:

- Names are compared without case, as GitHub does: context, function, and
  property names in expressions (`Secrets.X`, `toJSON(SECRETS)`), action
  owners and names (`Actions/Checkout`), event names, environment names, and
  `secrets: inherit`. Index access (`github.event['pull_request']`) is read
  like property access.
- Expressions are found both by the first `}}` and by a reading that skips
  `}}` inside a string literal; an unterminated `${{` runs to the end of the
  value. An `if:` value is also read as a whole, including text outside
  `${{ }}`. YAML anchors and aliases are expanded before reading.
- A local reusable workflow (`uses: ./.github/workflows/<file>`) is checked
  with the events of every caller; the path is normalised (`./`, `../`).
- `secrets: inherit`, `toJSON(secrets)`, and `secrets[<expression>]` count
  as every secret, including release secrets.
- A secret whose name contains `RELEASE`, `PUBLISH`, `DEPLOY`, `SIGNING`,
  `NPM_TOKEN`, `CARGO_REGISTRY_TOKEN`, or `PYPI` (case-insensitive) is a
  release secret. The configuration can add patterns, not remove these.
- An environment given as an expression is not a release environment.
- A job is reachable from every event of its workflow; an `if:` condition is
  not evaluated. Put pull request work and release work in separate
  workflows.
- Pull request content is:
  - a checkout `ref` or `repository` given by any expression other than a
    base reference (`github.sha`, `github.ref`, `github.ref_name`,
    `github.base_ref`, `github.event.pull_request.base.sha` or `.base.ref`;
    for `repository`, `github.repository` or
    `github.event.pull_request.base.repo.full_name`). A step output, job
    output, matrix value, input, or `env` value counts as the head, because
    it can hold one. `with:` input names are compared without case (`Ref`),
    as Actions does;
  - a `git` command that fetches or switches revisions (`fetch`, `pull`,
    `clone`, `checkout`, `switch`, `worktree`, `reset`, `merge`, `rebase`,
    `cherry-pick`, `restore`, `submodule`) or `gh repo clone`, when an
    expression other than a base reference, run identifier, or single
    secret steers it, directly or through an `env:` variable of the step,
    job, or workflow;
  - an artifact download by any action whose name contains
    `download-artifact`, under `workflow_run`, or under any privileged
    event when its inputs select another run (`run-id`, `github-token`,
    `workflow`, `pr`, `commit`, `branch`, `repo`);
  - head references (`github.event.pull_request.head.*`, `github.head_ref`,
    `GITHUB_HEAD_REF`, `github.event.workflow_run.head_*` or
    `.pull_requests`, `context.payload.pull_request.head.*` and
    `context.payload.workflow_run.*` in `actions/github-script`, `.head.sha`
    as read from the API, `downloadArtifact`, `refs/pull/`,
    `pull/<n>/head`, `gh pr checkout`, `gh run download`) in any string
    under a job, including `strategy`, `outputs`, `with:`, and `env:`, and
    in the workflow-level `env` and `defaults`. Only `if`, `name`, and
    `concurrency` of a job or step are not read: they cannot bring content
    into the run. A condition such as
    `github.event.pull_request.head.repo.full_name == github.repository` is
    therefore not a finding.
- A call to this repository's own reusable workflow by its full name
  (`OWNER/REPO/.github/workflows/<file>@<ref>`) is followed like a local
  call when `--repo OWNER/REPO` is given; it is checked against the file in
  this tree, whatever `<ref>` names. Without `--repo`, such a call is not
  followed.

Exit codes: 0 no error, 1 errors, 2 nothing was checked (no workflow file,
missing or invalid configuration, a workflow that does not parse, has
duplicate keys or several documents, missing `yq`, Python older than 3.15,
a bad argument such as a `--repo` that is not `OWNER/REPO`).

## Parsing YAML

The Python standard library has no YAML parser, and a hand-written parser
would read some files differently from GitHub. The script therefore requires
[mikefarah yq](https://github.com/mikefarah/yq) v4 and stops when it is
missing or another `yq` is found. yq converts each file to JSON with anchors
and aliases expanded; the script rejects duplicate keys, which yq passes
through. yq follows YAML 1.2, so `on:` stays a key, as GitHub reads it.
Provide both tools from the dev shell, so that the versions are pinned by
`flake.lock` (a quality profile that runs this check adds them in its
`flake.nix` step):

```nix
packages = [ pkgs.yq-go pkgs.python315 ];
```

`actionlint` validates workflows but does not print the parsed structure,
and `gh` does not parse local files.

## The configuration: `.github/credential-contexts.json`

Template:
[credential-contexts.json.template](../assets/credential-contexts.json.template).

```json
{
  "version": 1,
  "release_environments": ["release"],
  "additional_release_secret_patterns": [],
  "evidence_steps": ["\\bcargo (test|nextest)\\b", "pre-commit run"],
  "acceptance_steps": ["protected-inputs-check\\.sh"]
}
```

- `release_environments`: names of the GitHub environments that hold release
  credentials. May be empty when the repository releases nothing; then any
  release secret is a finding.
- `additional_release_secret_patterns` (optional): regular expressions added
  to the default release-secret names.
- `evidence_steps`, `acceptance_steps`: regular expressions matched against
  the `run:` and `uses:` text of each step of a release-environment job. At
  least one pattern in total.

The template has empty lists, so the check exits 2 until the user fills in
at least one evidence or acceptance pattern.

JSON, because the standard library reads it strictly; unknown keys,
duplicate keys, a wrong type, or an invalid pattern stop the run.

**The configuration is a protected input.** It decides which jobs count as
release and which steps count as evidence or acceptance, so it selects what
the check accepts. Propose it, and every change to it, as a separate change
for human review, never in the change that edits a workflow it judges. The
user fills in the environment names and patterns; do not infer them from the
workflows and present them as decided. Record its identity with
`/setup-assurance-governance components=protected-inputs`, together with the
script itself.

## Wiring it as a gate

Do not wire the gate from this skill. Report the proposal: a hook that runs
`${pkgs.python315}/bin/python3 scripts/workflow-credentials-check.py --repo OWNER/REPO`
(in `flake.nix`, so that it does not depend on the `python3` of `PATH`) on
changes to
`^\.github/(workflows/|credential-contexts\.json$)`, which `CI - Lint` then
runs. Adding the hook is a change to the checks that run, so it is a
separate, reviewed change to a protected input.

## What the script cannot see: report, do not change

Read these, report them in the summary, and change nothing. Use read-only
calls; if `gh` is missing or not authenticated, list the item as not
checked.

1. **Environment protection.** For each environment:

   ```shell
   gh api repos/{owner}/{repo}/environments \
     --jq '.environments[] | {name, protection_rules, deployment_branch_policy}'
   ```

   Report, for each release environment, whether it has required reviewers,
   whether the person who starts the run can approve it
   (`prevent_self_review`), and the deployment branch or tag policy. A release
   environment without required reviewers and without a branch policy lets
   any workflow on any branch reach its secrets. Report an environment named
   in the configuration that does not exist.

2. **Secrets that are not environment-scoped.** Names only, never values:

   ```shell
   gh api repos/{owner}/{repo}/actions/secrets --jq '.secrets[].name'
   gh api repos/{owner}/{repo}/environments/{env}/secrets --jq '.secrets[].name'
   gh api orgs/{org}/actions/secrets --jq '.secrets[] | {name, visibility}'
   ```

   A release secret stored at repository or organization level is readable by
   every workflow of the repository, whatever the workflow files say. Report
   it and propose moving it into the release environment. The organization
   call needs admin access; report it as not checked otherwise.

3. **Self-hosted runners.** For each `NOTE` from the script, and with
   `gh api repos/{owner}/{repo}/actions/runners`, report whether release jobs
   and pull request jobs can land on the same runner (shared labels, the same
   runner group, a persistent machine). A runner that keeps state between
   jobs carries one context's credentials into the next.

4. **This session's own credentials.** State which credentials the agent's
   own session can reach: `gh auth status` (account and token scopes), the
   names of credential environment variables (names only, for example with
   `python3 -c 'import os; print(*sorted(os.environ), sep="\n")'`; look for
   `GH_TOKEN`, `GITHUB_TOKEN`, `NPM_TOKEN`, `CARGO_REGISTRY_TOKEN`, and
   cloud provider variables), and credential files such as `~/.npmrc`,
   `~/.cargo/credentials.toml`, `~/.pypirc` (existence only, never content).
   An agent session is an evidence context. It must not use a release
   credential, even when one is reachable; report a reachable release
   credential as a finding for the user to remove from the session. A token
   that can push branches and workflow files (`repo` and `workflow` scopes,
   or contents and workflows write) can add a workflow that reads every
   repository-level secret; only environment-scoped secrets behind required
   reviewers and a deployment branch policy stay out of its reach. Report
   such a token as reaching every repository-level secret.

5. **Commit authorship.** GitHub cannot enforce that a commit was written by
   a particular person: author and committer fields are free text. The
   available control is signed commits, required with a ruleset rule
   `required_signatures` or the branch protection setting
   (`gh api repos/{owner}/{repo}/rulesets`, read only). A verified signature
   shows that the holder of a registered key signed the commit. It does not
   show who wrote the change, that the signer had authority to approve it, or
   that the key was not used by an agent holding it. Report whether
   signatures are required and say what they do and do not show.

## What a pass does and does not show

A pass shows that the workflow files, as written, keep secrets and write
tokens out of pull request contexts and release secrets inside the declared
environments. It does not show that the environments are protected, that
secrets are scoped to them, that the credentials of different contexts are
different values, that runners are isolated, or that any local session is
free of release credentials. It is evidence for a review, not an approval.

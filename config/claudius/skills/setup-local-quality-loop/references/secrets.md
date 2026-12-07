# `secrets` component

Scan for committed secrets with [gitleaks](https://github.com/gitleaks/gitleaks):
staged changes in the hook, the full history in CI.

Component `secrets` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- `git-hooks.nix` is integrated in `flake.nix`. If not, tell the user to run
  `/setup-local-quality-loop components=git-hooks` first.

## Scope

One scanner, two scopes:

| Where | Command | Scans |
|---|---|---|
| `gitleaks` hook | `gitleaks git --pre-commit --staged --redact` | the staged diff only |
| CI step | `gitleaks git --redact` | every commit in the history |

The hook is fast because it reads only the staged diff. That also means it
finds nothing in `pre-commit run --all-files`, where nothing is staged: the
CI step, not the hook, is the gate for the repository as a whole.

## Steps

### 1. Add the hook

Add the hook from [hooks.nix.template](../assets/secrets/hooks.nix.template)
to the `hooks = { ... }` block of `git-hooks.lib.${system}.run`. It enables
the `gitleaks` hook that git-hooks.nix ships. If the option does not exist,
the locked git-hooks.nix is too old: propose `nix flake update git-hooks`.

If a `gitleaks` hook already exists with a custom entry that uses
`gitleaks protect` or `gitleaks detect`, report it and ask before replacing
it. Both commands are deprecated; `gitleaks git` and `gitleaks dir` replace
them.

### 2. Report redundant scanners

If `flake.nix` enables `gitleaks-full-scan`, `ripsecrets`,
`detect-aws-credentials`, or `detect-private-keys`, list them and propose
their removal; ask the user before changing it.

- `gitleaks-full-scan` rescans the whole working tree on every commit. The CI
  step replaces it.
- `detect-aws-credentials` compares files with the keys in the local AWS
  credentials file and passes when that file is absent, as it is in CI.
- `ripsecrets` and `detect-private-keys` overlap with the default gitleaks
  rules and add a second ignore mechanism to maintain.

### 3. Use the project configuration

gitleaks loads `.gitleaks.toml` from the repository root by itself, and a
broken file makes it fail. Do NOT add a `--config` flag for that path. If
the project keeps its configuration elsewhere, ask the user before changing
it, then set `args` of the hook to the built-in arguments plus
`--config <path>`, and add the same flag to the CI step.

Do not create a `.gitleaks.toml`. Use an allowlist only for a finding the
user has confirmed to be a false positive.

### 4. Hand the CI step to the lint workflow

[ci-steps.yml.template](../assets/secrets/ci-steps.yml.template) is the full
history scan. This component does not edit workflows.
`/setup-nix-flake components=ci-lint` inserts the step when the `gitleaks`
hook is enabled; tell the user to run it if this run does not.

The step fails on a shallow clone. A shallow clone hides the history from
the scan, and `gitleaks git` exits 0 when it finds no commits to scan.

## Important Notes

- Do NOT remove or change other hooks.
- `--redact` keeps secret values out of hook and CI logs. Keep it.
- A secret that the history scan finds stays in the history after the file is
  fixed. Tell the user to rotate it; do not rewrite history unasked.

# Setup Go Lint

Add a format check and a strict `golangci-lint` gate for a Go module. Both
read one `.golangci.yml`: `goimports` runs as a golangci-lint v2 formatter, so
no standalone `goimports` binary is needed. This skill standardizes on an
all-linters-on baseline with check-only hooks.

**The argument `$ARGUMENTS` is optional** and may provide
`local_prefix=<module path>` to override the import grouping prefix. By default
the prefix is the module path declared in `go.mod`.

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

- The project must have a root `go.mod`.
- `go` and `golangci-lint` v2 must be available. `gopls` is the required
  language server for editors, but no hook depends on it.
- The `.golangci.yml` template targets the golangci-lint v2 configuration
  format (`version: "2"`). Run `golangci-lint version` and confirm the major
  version before creating or merging the config.
- Pin every tool; never use `@latest`. Use one golangci-lint release in the
  dev shell and CI (see `linter-policy-go.md`, "Version Pinning").
- For Nix Flake projects: ensure `devShells.default.packages` exposes `go`,
  `golangci-lint`, and `gopls`; `flake.lock` pins them.
- For non-Nix projects: tell the user to install the missing tools. Do NOT run
  installation commands automatically. Give the pinned upstream commands:
  - golangci-lint: a released binary, for example the upstream install script
    with an explicit version
    (`curl -sSfL https://golangci-lint.run/install.sh | sh -s -- -b <dir> v<version>`).
    Upstream discourages `go install` and `go tool` for golangci-lint.
  - gopls: `go install golang.org/x/tools/gopls@v<version>`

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

Add the hooks from [hooks.nix.template](assets/hooks.nix.template) into the
`hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate
hooks that already exist.

Hooks added:

- `go-format-check` - runs the format check script
- `golangci-lint-run` - runs `golangci-lint run` for the whole module

#### A-2. Ensure the Go toolchain is in the dev shell

Verify the project's dev shell provides `go` and `golangci-lint`. If the
toolchain is already managed via overlays or a pinned Go version, preserve the
existing pattern and only fill gaps.

---

### Path B: Pre-commit local hooks

#### B-1. Add hooks to `.pre-commit-config.yaml`

If `.pre-commit-config.yaml` does not exist, create it.

Add the hooks from
[pre-commit-hooks.yaml.template](assets/pre-commit-hooks.yaml.template) to the
`repos` list. Do NOT duplicate hooks that already exist.

Hooks added:

- `go-format-check` - runs the format check script
- `golangci-lint-run` - runs `golangci-lint run` for the whole module

### 2. Create `scripts/go-format-check.sh`

If `scripts/go-format-check.sh` does not exist, create it from
[go-format-check.sh.template](assets/go-format-check.sh.template) and make it
executable.

If the script already exists, inspect it and ask the user before changing it.
Merge missing check behavior without replacing project-specific file selection
or flags unless approved.

The script:

- lists tracked and untracked, non-ignored `*.go` files, skipping `vendor/` and
  `testdata/` directories, and fails when there is none or `git` fails
- fails unless the golangci-lint configuration enables `goimports` under
  `formatters`
- runs `golangci-lint fmt --diff` on the files and fails on any output or a
  non-zero exit: a diff, a file that does not parse (logged as a warning with
  exit 0), or an error
- never rewrites files

`golangci-lint run` also reports `goimports` drift, but only for files in the
packages it loads: a file excluded by a build constraint (`//go:build
windows`) is not checked there. That is why the separate hook stays. Both
take the import prefix from `.golangci.yml` only.

### 3. Create or update the golangci-lint configuration

Look for an existing configuration: `.golangci.yml`, `.golangci.yaml`,
`.golangci.toml`, or `.golangci.json`.

If none exists, create `.golangci.yml` from
[.golangci.yml.template](assets/.golangci.yml.template) and replace
`github.com/yourorg/yourproject` with the module path from `go.mod`, or with
`local_prefix` when it was given. Both hooks read the prefix from this file
only.

If a configuration already exists, preserve it. Compare it with the template,
report the differences, and propose only missing baseline settings through the
change plan:

- all linters enabled by default, with an explicit, commented `disable` list
- the linter settings from the template (`gocyclo`, `dupl`, `goconst`,
  `misspell`, `lll`, `gocritic`, `govet`)
- `goimports` enabled as a formatter with the module path as local prefix
- `vendor` and `testdata` path exclusions
- the `_test.go` exclusions for `dupl`, `gosec`, and `goconst`

Do NOT remove existing project-specific settings or exclusions, and do NOT
create a second configuration file next to an existing one.

If the existing file has no `version: "2"` key, it uses the golangci-lint v1
format. Do NOT merge v2 keys into it. Report this to the user and suggest
`golangci-lint migrate`, which converts a v1 configuration to v2, as a separate
approved step.

If the installed golangci-lint does not know a linter named in the `disable`
list (for example `wsl_v5` or `exhaustruct_v5` on an older v2 release), remove
only that entry rather than changing the baseline. If it enables a renamed
successor of a disabled linter, disable the successor for the same reason.

### 4. Validate

Run the following commands, or tell the user to run them:

1. `golangci-lint config verify`
2. `./scripts/go-format-check.sh`
3. `golangci-lint run`

If the format check reports drift, tell the user to run `golangci-lint fmt`
manually and review the diff.

If golangci-lint reports violations, keep the linter set intact and fix the
code. Do NOT disable linters, add broad `exclusions`, or scatter `//nolint`
directives just to make the hook pass. A narrow `//nolint:<linter>` with an
explanation is acceptable only where the finding is a deliberate, reviewed
exception.

### 5. Report follow-up integration

The linter policy also expects editor and CI integration. Do NOT edit these
files as part of this skill unless the user asks; report what is missing:

- CI: a job that installs the same tool versions and runs
  `golangci-lint config verify`, `./scripts/go-format-check.sh`,
  `golangci-lint run`, and `go test -race ./...`. The GitHub Actions example
  is in `linter-policy-go.md`.
- Editor: `gopls` as the language server, formatting on save with
  `golangci-lint fmt --stdin` so the editor uses `.golangci.yml`
- Documentation: the commands from step 4 listed in the README or agent
  instructions file

## Important Notes

- Keep hooks and CI check-only. Do NOT add `goimports -w`, `golangci-lint fmt`
  without `--diff`, or `golangci-lint run --fix` to hooks. Run them manually, or from an explicit
  `make fmt`-style target, and review the diff.
- `staticcheck`, `errcheck`, `ineffassign`, `govet`, and `gocritic` are part of
  golangci-lint. Do NOT add them as separate hooks.
- With every linter enabled, a golangci-lint upgrade can introduce new
  findings. Pin the golangci-lint version in the dev shell and CI, and treat
  upgrades as deliberate changes.
- Generated files are skipped by golangci-lint when they carry the standard
  `// Code generated ... DO NOT EDIT.` header. Prefer that header over adding
  path exclusions for generated code.
- If a module is too large for one lint job, split the CI surface by package,
  but keep the same configuration everywhere.

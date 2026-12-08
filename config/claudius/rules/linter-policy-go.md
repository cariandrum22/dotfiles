## Linter and Formatter Configuration Policy - Go

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-go-lint` skill; this file states what is required and why.

### Required Tools

1. **golangci-lint v2** (REQUIRED - Linter and Formatter Runner)
   - Runs the linters and the formatters from one configuration file
   - Lint: `golangci-lint run`
   - Format check: `golangci-lint fmt --diff` (exits non-zero when a file would change, but
     exits 0 with a warning for a file it cannot parse, so the check script fails on any
     output)
   - Format: `golangci-lint fmt`
   - Validate the configuration: `golangci-lint config verify`
   - golangci-lint v1 configuration files are rejected by v2. Convert them with
     `golangci-lint migrate`; do not maintain a v1 file.
   - `staticcheck`, `govet`, `errcheck`, `ineffassign`, `unused`, `gocritic`, `gosec` and
     `revive` run inside golangci-lint. Do NOT install or hook them separately.

2. **goimports** (REQUIRED - Formatter)
   - `gofmt` formatting plus import grouping, with module-local imports in their own group
   - Enabled through the `formatters` section of `.golangci.yml`. `golangci-lint run`
     reports drift only in files of the packages it loads; a file excluded by a build
     constraint is not checked there. The format check therefore runs
     `golangci-lint fmt --diff` on every tracked Go file (`/setup-go-lint` provides
     `scripts/go-format-check.sh`).
   - No standalone `goimports` binary or hook is needed. A tool that calls the binary
     directly MUST use the same `-local` prefix as `.golangci.yml`

3. **gopls** (REQUIRED - Language Server)
   - Official Go language server, for editors only; no hook or CI job depends on it

### Version Pinning

- Pin one golangci-lint release for the dev shell and CI, and upgrade it as a deliberate
  change. With `default: all`, a new release can add linters and fail a build that did not
  change.
- The configuration below needs golangci-lint 2.13 or newer, because it names `wsl_v5`,
  `gomodguard_v2` and `exhaustruct_v5`.
- Install a released binary (Nix dev shell, or the upstream install script with an explicit
  version). Upstream discourages `go install` for golangci-lint; if it is used anyway, the
  module path is `github.com/golangci/golangci-lint/v2/cmd/golangci-lint@v<version>`.
- Never use `@latest` for any Go tool, locally or in CI. Install `gopls` with an explicit
  version (`go install golang.org/x/tools/gopls@v<version>`) or from the dev shell.

### Configuration

Create `.golangci.yml` in the repository root:

```yaml
# golangci-lint v2 configuration (requires golangci-lint >= 2.13).
# Policy: start from every linter and disable only with a stated reason.
version: "2"

run:
  timeout: 5m

linters:
  default: all
  disable:
    # Deliberate relaxations.
    - depguard # Needs a project-specific allow list; enable once one is defined
    - exhaustruct_v5 # Forces every struct field to be set; zero values are idiomatic
    - godox # TODO/FIXME comments are allowed; track them in the issue tracker
    - mnd # Magic-number detection is too noisy as a blanket rule
    - nlreturn # Blank-line style rule with no correctness value
    - wsl_v5 # Blank-line style rule with no correctness value
    # Deprecated names that `default: all` still enables. The successors
    # stay enabled unless listed above.
    - exhaustruct # Replaced by exhaustruct_v5
    - gomodguard # Replaced by gomodguard_v2
    - wsl # Replaced by wsl_v5
  settings:
    gocyclo:
      min-complexity: 15
    dupl:
      threshold: 100
    goconst:
      min-len: 3
      min-occurrences: 3
    misspell:
      locale: US
    lll:
      line-length: 120
    gocritic:
      enabled-tags:
        - diagnostic
        - experimental
        - opinionated
        - performance
        - style
    govet:
      # Includes the shadow analyzer.
      enable-all: true
  exclusions:
    paths:
      - vendor
      - testdata
    rules:
      - path: _test\.go
        linters:
          - dupl
          - goconst
          - gosec

formatters:
  enable:
    - goimports
  settings:
    goimports:
      # Replace with the module path from go.mod.
      local-prefixes:
        - github.com/yourorg/yourproject
  exclusions:
    paths:
      - vendor
      - testdata
```

Rules for this file:

1. **`version: "2"` is mandatory.** A file without it is a v1 file and does not load.
2. **`default: all` is the baseline.** Every entry in `disable` carries a comment with the
   reason. Adding an entry is a policy change and needs the same justification in review.
3. **Deprecated linters are disabled by name.** `default: all` enables deprecated linters
   too, and each one prints a warning on every run. When an upgrade deprecates a linter,
   add the old name to `disable` and keep the successor enabled, or disable the successor
   for a stated reason.
4. **Formatters live under `formatters`, not `linters`.** `gofumpt` is not enabled: `gofmt`
   style with `goimports` grouping is the community standard. A project may add `gofumpt`
   to `formatters.enable`; it may not drop `goimports`.
5. **Generated code is recognized by its header.** Files that carry the standard
   `// Code generated ... DO NOT EDIT.` line are skipped. Prefer that header over path
   exclusions.
6. **Suppressions are narrow and explained.** `//nolint:<linter> // reason` on one line is
   acceptable for a reviewed exception; `nolintlint` is enabled and rejects malformed
   directives. Bare `//nolint`, new `exclusions.rules` and `exclusions.presets` are not a
   way to make a failing run pass.

### Hooks and CI Are Check-Only

Hooks and CI report problems; they never rewrite files.

| Purpose | Command | Where |
| --- | --- | --- |
| Validate configuration | `golangci-lint config verify` | CI |
| Lint | `golangci-lint run` | pre-commit hook, CI |
| Format check, every Go file | `./scripts/go-format-check.sh` | pre-commit hook, CI |
| Tests | `go test -race ./...` | CI |
| Format | `golangci-lint fmt` | developer only |
| Apply linter fixes | `golangci-lint run --fix` | developer only |

- Do NOT put `golangci-lint fmt` (without `--diff`), `golangci-lint run --fix`, `goimports -w` or
  `go mod tidy` in a hook or a CI step. Run them from an explicit task and review the diff.
- Do NOT pass `--fast-only`, `--new`, `--new-from-rev` or `--enable-only` in hooks or CI.
  They narrow the gate.
- Expose the commands as tasks (see `build-tool-just.md`) so that local and CI runs use the
  same entry points:

```just
# Check-only: the same gate CI runs.
lint:
    golangci-lint config verify
    ./scripts/go-format-check.sh
    golangci-lint run

# Rewrites files. Never called from a hook or CI.
fmt:
    golangci-lint fmt

test:
    go test -race ./...
```

### CI/CD Integration

GitHub Actions:

```yaml
- name: Check out
  uses: actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1
  with:
    persist-credentials: false

- name: Set up Go
  uses: actions/setup-go@d8cbb8045d7f43706b9177cceb36c1f91a6644d5 # v7.1.0
  with:
    go-version-file: go.mod

- name: Lint and format check
  uses: golangci/golangci-lint-action@ba0d7d2ec06a0ea1cb5fa41b2e4a3ab91d21278a # v9.3.0
  with:
    version: v2.15.0

- name: Format check, every Go file
  run: ./scripts/go-format-check.sh

- name: Test
  run: go test -race ./...
```

- The action runs `golangci-lint config verify` before the linters; an unknown key in
  `.golangci.yml` fails the step.
- `golangci-lint run` reports `goimports` drift only in files of the loaded packages. Also
  run `./scripts/go-format-check.sh` with the same pinned golangci-lint on `PATH`; it checks
  every Go file, build-constrained ones included.
- `go test -race` needs cgo and a C compiler on the runner.
- Keep `version` equal to the release pinned in the dev shell.
- Do NOT set `only-new-issues`; the gate covers the whole module.

### Editor Integration

**VSCode** (Go extension), using the repository configuration for both linting and formatting:

```json
{
  "go.lintTool": "golangci-lint-v2",
  "go.lintFlags": ["--path-mode=abs", "--fast-only"],
  "go.formatTool": "custom",
  "go.alternateTools": {
    "customFormatter": "golangci-lint-v2"
  },
  "go.formatFlags": ["fmt", "--stdin"],
  "[go]": {
    "editor.formatOnSave": true
  }
}
```

- `--fast-only` is for editor responsiveness only. The hook and CI run the full set.
- Format on save is a developer action and is allowed; it does not replace the check.

**Neovim**:
- Use `gopls` through the built-in LSP client
- Format with `golangci-lint fmt --stdin` so that the editor honors `.golangci.yml`

### Programming Paradigm Note

Go has **limited functional support** by design (see `linter-policy-common.md`). Write clear,
explicit Go; do not force functional abstractions onto it.

1. **Errors are values.** Return them, wrap them with `%w`, and compare with `errors.Is` /
   `errors.As`. Declare sentinel errors as package variables instead of building error
   strings at the call site.
2. **Early returns over nesting.** Handle the failure case first and keep the main path
   unindented.
3. **Loops are idiomatic.** Use `for ... range`. Use the standard `slices` and `maps`
   packages where they state the intent; do not build map/filter/reduce helper layers.
4. **Small functions and small interfaces.** Accept interfaces, return concrete types, and
   define an interface where it is consumed.
5. **Functional patterns that fit Go:** comparator callbacks, HTTP middleware chains, and
   functional options for configuration.
6. **Composition over inheritance.** Embed or hold a value; do not emulate class hierarchies.
7. **Table-driven tests** with `t.Run` subtests.

The following passes the configuration above without suppressions:

```go
// Package order shows the Go style this policy expects.
package order

import (
	"errors"
	"fmt"
)

// Errors returned by Total.
var (
	ErrEmpty         = errors.New("order has no lines")
	ErrNegativePrice = errors.New("negative price")
)

// Line is one priced line of an order.
type Line struct {
	SKU   string
	Cents int
}

// Total sums the lines of an order.
func Total(lines []Line) (int, error) {
	if len(lines) == 0 {
		return 0, ErrEmpty
	}

	total := 0

	for _, line := range lines {
		if line.Cents < 0 {
			return 0, fmt.Errorf("line %q: %w", line.SKU, ErrNegativePrice)
		}

		total += line.Cents
	}

	return total, nil
}
```

**Recommendation**: Write Go that looks like Go, not like Haskell or Scala. The language's
simplicity is a feature, not a limitation.

# Setup C/C++ Lint

Add check-only gates to a C or C++ project: `clang-format` in check mode,
`clang-tidy` with a compilation database and every finding an error, and the
compiler's own warnings as errors in the build. The LLVM tools are pinned to
one major release. It implements the C and C++ linter policy rule
(`linter-policy-c.md`).

On request the skill also explains sanitizer builds. Every gate is check-only
and fails closed.

Passing these gates is not a proof of any property of the code. Each gate
detects one named class of defect, in the one build configuration it was given.

**The argument `$ARGUMENTS` is an optional list of `key=value` pairs**:

- `build_dir`: Directory that contains `compile_commands.json` (default: `build`)
- `language`: `c` or `c++`; selects the `.clang-tidy` template (default: `c++`
  when a `.cc`, `.cpp`, `.cxx`, `.hh`, `.hpp`, or `.hxx` file is tracked,
  otherwise `c`)

If no argument is given, use the defaults above.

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

- The project must be a git work tree. The check scripts take their file lists
  from `git ls-files`.
- `clang-format` and `clang-tidy` of the same LLVM major release must be
  available where hooks and CI run.
- The build system must be able to write `compile_commands.json`.
- For Nix Flake projects: `git-hooks.nix` must be integrated in `flake.nix`,
  and `devShells.default.packages` must contain the LLVM tools from a versioned
  attribute such as `pkgs.llvmPackages_21.clang-tools`. If the hooks wiring is
  missing, tell the user to run `/setup-local-quality-loop components=git-hooks`
  first.
- For non-Nix projects: `pre-commit` must be installed, or the user handles
  hook integration manually.
- Do NOT run installation commands automatically. Tell the user which packages
  are missing.

## Parts

| Part | Sets up | Gate | Procedure |
| --- | --- | --- | --- |
| base (always) | the LLVM pin, `.clang-format`, `.clang-tidy`, two check scripts, hooks `clang-format-check` and `clang-tidy-check` | `./scripts/clang-format-check.sh`, `./scripts/clang-tidy-check.sh` | [base.md](references/base.md) |
| compiler warnings (always) | warning flags and the warnings-as-errors option of the build system | a fresh build with warnings as errors | [warnings.md](references/warnings.md) |
| CI (always) | the steps above, in order | the CI job | [ci.md](references/ci.md) |
| sanitizers (on request) | guidance only; no files | none | [sanitizers.md](references/sanitizers.md) |

Templates live in `assets/`.

## Steps

### 1. Determine the hook integration method

Check whether `flake.nix` exists in the project root and already contains a
`git-hooks` or `pre-commit-hooks` input.

- If yes: use Path A (Nix `git-hooks.nix`) wherever a reference offers two
  paths.
- If no: use Path B (pre-commit local hooks).

Do NOT apply both paths.

### 2. Set up the base gates

Follow [base.md](references/base.md). In short:

1. Pin the LLVM major release and ask the user to confirm it.
2. Create `.clang-format` and `.clang-tidy` from the templates, or propose the
   missing settings for existing files.
3. Create `scripts/clang-format-check.sh` and `scripts/clang-tidy-check.sh`.
4. Make the build write `compile_commands.json`.
5. Add the two hooks.

If the repository still has the hooks that passed the staged files to
`clang-format` and `clang-tidy`, follow "Migrating from the staged-files hooks"
in [base.md](references/base.md).

### 3. Enable the compiler warning gate

Follow [warnings.md](references/warnings.md). The flags and the
warnings-as-errors option go into the project's build files, so present the
plan and ask before editing them. If the user declines, say that compiler
warnings are then checked by no gate.

### 4. Wire the gates into CI

Follow [ci.md](references/ci.md).

### 5. Sanitizer builds, only on request

If the user asked for sanitizers, follow
[sanitizers.md](references/sanitizers.md). Do NOT add sanitizer flags, build
configurations, or CI jobs otherwise.

### 6. Validate

Run the following commands, or tell the user to run them:

1. `./scripts/clang-format-check.sh`
2. the project's configure command and a build in a fresh build directory,
   with warnings as errors
3. `./scripts/clang-tidy-check.sh`

If a command cannot be run, say so; do NOT describe the gate as verified.

If the formatting check reports drift, tell the user to run
`clang-format -i <files>` and review the diff.

If `clang-tidy` or the compiler reports findings, keep the configuration and
fix the code. Do NOT add `// NOLINT` comments or disable checks to make the
gate pass. Where one finding is accepted, use `// NOLINT(check-name)` on that
line and ask the user for the reason.

A gate that fails because a source file is not in `compile_commands.json` is
pending a user decision: reconfigure the build, or leave the file out. Report
it; do NOT fill the `exclude` array yourself.

## Important Notes

- Keep hooks and CI check-only. Do NOT add `clang-format -i`,
  `clang-tidy --fix`, or `run-clang-tidy -fix` to hooks or CI.
- `clang-tidy` without a compilation database guesses the compiler flags. Do
  NOT run it that way, and do NOT pass flags after `--` to get past a missing
  database.
- Do NOT weaken a gate to make it pass: no removed check groups, no
  `DisableFormat: true` in the root `.clang-format`, no `exclude` entries
  without the user's decision, no warning flag removed from the build.
- A new LLVM release changes formatting and adds checks. Raise the pinned
  major release in its own change and fix the new findings there.
- The gates cover the tracked files and one build configuration. A header that
  no source includes, and code behind a preprocessor branch that the build
  does not take, are analysed by no gate. Report such gaps instead of assuming
  they are covered.

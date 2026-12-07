## Code Coverage Policy

### Purpose

Coverage shows which code the tests never execute. It does not show that the tests assert
anything useful. This policy sets one threshold, makes the test command enforce it, and
keeps the gate from passing when nothing was measured.

### Thresholds

| Metric | Minimum |
| --- | --- |
| Line coverage | 90% |
| Branch coverage | 85% |

- The thresholds apply to the whole test suite of a project, measured over all production
  source files, including files that no test loads.
- Where the tool cannot measure branches on a stable release, the line threshold alone is
  the gate. Say so in the project documentation; do not report a branch number that was
  not measured.
- Code whose failure is costly (authentication, authorization, payment, data migration)
  is covered completely, line and branch. Enforce this with a per-file or per-directory
  threshold where the tool has one; otherwise check it in review.
- A project may set higher thresholds. It may not set lower ones without an exception
  (below).

### The Test Command Is the Gate

- The coverage tool is configured so that the normal test command fails below a
  threshold. CI has no separate coverage job and no script that parses a report.
- The thresholds live in the committed configuration of the tool, not in CI variables
  and not in a hosted service. The local run and the CI run give the same verdict.
- CI runs the full suite. A partial run (one file, one package) fails the thresholds;
  that is expected and is not a reason to lower them.
- An upload to a coverage service is optional reporting. It must not be the gate, and a
  failed upload must not be hidden with a "continue on error" setting if the project
  relies on it.

### Fail Closed

A coverage gate that measured nothing must not pass.

- Start the measurement before any application code is loaded. Code that was loaded
  earlier is not measured.
- Count source files that no test loaded as uncovered. Otherwise a project without tests
  reports 100% of nothing.
- A run that executes no test, or produces no coverage data, fails.
- Do not run the gate through a preloader or a cache that keeps application code loaded
  between runs.
- When tests run in several processes, the tool must merge the results before it applies
  the thresholds.

### Exclusions

Only these are excluded from measurement, in the configuration of the tool:

- generated code
- vendored third-party code
- test files and test helpers
- migrations and declarative configuration

Do not exclude a file because it is hard to test. An inline "no cover" marker needs a
comment that gives the reason.

### Tools

Each language rule names its tool and shows the canonical configuration. The settings
below are the ones that carry the thresholds.

| Language | Tool | Threshold setting | Behavior below the threshold |
| --- | --- | --- | --- |
| Ruby | SimpleCov | `enable_coverage :branch` and `minimum_coverage line: 90, branch: 85` in the test helper | the test command exits 2 |
| JavaScript, TypeScript | Vitest with `@vitest/coverage-v8` | `test.coverage.thresholds: { lines: 90, branches: 85 }` and `test.coverage.include` | `vitest run --coverage` exits 1 |
| Python | coverage.py | `[tool.coverage.run] branch = true` and `[tool.coverage.report] fail_under = 90` | `coverage report` exits 2 |
| Rust | cargo-llvm-cov | `cargo llvm-cov --workspace --fail-under-lines 90` | the command exits non-zero |
| Go | `go test -coverprofile` | none built in | see below |

Notes per tool:

- **SimpleCov.** Use `SimpleCov.start 'rails'` in a Rails application; the profile also
  counts files under `app/` and `lib/` that no test loaded. `/setup-rails-project
  components=testing` writes this block. SimpleCov merges the results of parallel test
  workers.
- **Vitest.** Set `coverage.include` to the source globs. With it, files that no test
  imports are reported at 0% and count against the thresholds. The thresholds are keys
  of `coverage.thresholds`, not of `coverage` itself.
- **coverage.py.** With `branch = true` the tool reports one combined total of lines and
  branches, and `fail_under` applies to that total. It has no separate branch threshold;
  use `fail_under = 90`. `coverage report` exits 1 when there is no data. Set `source`
  so that modules that were never imported are included.
- **cargo-llvm-cov.** Its branch coverage option (`--branch`) is marked unstable, so the
  gate on a pinned stable toolchain is the line threshold.
- **Go.** `go test -coverprofile=coverage.out ./...` measures statements, not lines or
  branches, and has no threshold option. The gate is a script that reads the total from
  `go tool cover -func=coverage.out` and fails below 90, and fails when the profile is
  missing. A package without test files is in the profile at 0% and lowers the total.

### Mutation Testing

Mutation testing checks that the tests fail when the code is wrong. It is recommended
for the costly-failure code named above and is not a merge gate. Do not quote a mutation
score that no tool run produced.

### Exceptions

A threshold below the minimum, or an exclusion outside the list above, needs a recorded
exception next to the configuration:

- the file or directory it covers
- the reason
- the person who approved it
- a date after which it is reviewed again

Never lower a threshold in the same change that drops the coverage. Raise the coverage,
or record the exception in a separate, reviewed change.

### Reports

- The test command prints the totals and the files below the threshold; that output is
  the record in CI. Uploading the full report as an artifact is optional.
- Add `coverage/` (or the report directory of the tool) to `.gitignore`. Reports are not
  committed.

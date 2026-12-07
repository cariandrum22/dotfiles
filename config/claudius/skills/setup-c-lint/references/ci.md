# CI wiring

Part of `/setup-c-lint`. The template is
[ci-steps.yml.template](../assets/ci-steps.yml.template).

## CI baseline

| Step | Command | Fails on |
| --- | --- | --- |
| format | `./scripts/clang-format-check.sh` | formatting drift, a missing `.clang-format`, another LLVM major release |
| configure | the project's configure command, with the compilation database and warnings as errors switched on | a configuration error |
| build | the project's build command, in a fresh build directory | any compiler warning or error |
| analysis | `./scripts/clang-tidy-check.sh` | any `clang-tidy` finding, an invalid `.clang-tidy`, a source file outside the database |

Notes:

- The order matters. The analysis step reads `compile_commands.json`, which
  the configure step writes. If the build generates headers, they exist only
  after the build step.
- The format and analysis steps call the scripts directly. Do NOT replace them
  with `pre-commit run --all-files` alone: that command runs the `pre-commit`
  stage, and `clang-tidy-check` is a `pre-push` hook.
- The template has only `run:` steps, so it adds no third-party action. If the
  project's workflow uses an action to install LLVM or the build system, keep
  it pinned to a full commit SHA and make it install the pinned major release.
- The job must not restore object files or the build directory from a cache;
  see "The build must compile every file" in [warnings.md](warnings.md).
- A project that builds with GCC and Clang needs one build step per compiler.
  The analysis step runs once.

## Steps

- If the project already has a CI workflow, propose the steps that are
  missing and ask the user before changing the workflow. Do NOT duplicate
  steps that already run the same command. Replace the CMake commands of the
  template with the project's own configure and build commands.
- If the project has no CI, tell the user the commands and that the build and
  analysis gates then run only where a developer runs them. Do NOT invent a
  workflow file.

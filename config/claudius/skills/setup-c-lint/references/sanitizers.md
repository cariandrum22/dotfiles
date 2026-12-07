# Sanitizer builds (guidance only)

Part of `/setup-c-lint`, on request. This reference adds no hook and no file.
Sanitizers find defects only on the code paths that the tests execute, so they
are a property of the test job, not a lint gate. Add a sanitizer build to the
build files or to CI only when the user asks for it, and go through the
Existing Configuration Policy in the skill's `instructions.md`.

## Flags

```text
-fsanitize=address,undefined -fno-sanitize-recover=all -fno-omit-frame-pointer -g
```

Pass the `-fsanitize` options to the compiler and to the linker.

- `-fsanitize=address` (AddressSanitizer) reports out-of-bounds accesses and
  use after free. The process exits with a non-zero status at the first report.
- `-fsanitize=undefined` (UndefinedBehaviorSanitizer) reports, among others,
  signed overflow and invalid shifts. By default it prints `runtime error:` and
  the program continues and exits with its normal status. A test run then
  passes with the report in its output. `-fno-sanitize-recover=all` turns each
  report into a non-zero exit. Do NOT leave it out.
- The sanitizer runtime must be installed for the compiler. Without it the
  link step fails; that is a failure of the job, not a reason to drop the flag.

## Where it runs

- A separate build configuration and CI job that builds with the flags and
  runs the test suite. Do NOT add the flags to the release build.
- Not in a hook: the job needs a full build and a test run.
- A passing sanitizer job says nothing about code that no test executes, and
  nothing when the project has no tests. Report that to the user instead of
  describing the code as free of memory errors.

## Out of scope

`-fsanitize=thread` needs a build of its own: GCC and Clang reject it together
with `-fsanitize=address`. This reference does not describe it or
`-fsanitize=memory`. Set one of them up only when the user asks for it by name.

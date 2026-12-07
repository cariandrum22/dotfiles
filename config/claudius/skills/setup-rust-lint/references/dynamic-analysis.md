# Dynamic analysis guidance

The `dynamic-analysis` component of `/setup-rust-lint`. It is guidance on when
to add Miri, Loom, property tests, and fuzzing to a Rust project, and it
creates no files. None of these tools is a hook. Each one runs code, so it
belongs in the test suite, a CI job, or a scheduled job that the project owner
sizes.

Report to the user which of these tools fit the code, with the file or module
that motivates each one. Do NOT add dependencies, test files, fuzz targets, or
CI jobs unless the user asks for a specific tool.

Every tool below reports on the executions it actually ran. A clean run means
no problem was found in those executions. It is not a proof that the code is
free of that problem.

## Miri

Upstream: <https://github.com/rust-lang/miri>

- Add it when: the crate contains `unsafe` code, or depends on raw pointers,
  `MaybeUninit`, `transmute`, custom allocators, or hand-written `Send`/`Sync`
  implementations, and has tests that exercise that code.
- Run: `cargo miri test`. Miri needs a nightly toolchain with the `miri`
  component (`rustup +nightly component add miri`).
- A pass shows: the test executions that ran did not trigger the undefined
  behavior Miri checks for, such as out-of-bounds access, use-after-free, use
  of uninitialized data, misaligned access, invalid values, and data races.
- A pass does not show: anything about code paths the tests did not execute,
  or about other inputs and other thread interleavings. Miri does not detect
  every kind of undefined behavior, its aliasing checks (Stacked Borrows, Tree
  Borrows) are experimental, and it cannot run most foreign functions and
  platform APIs, so tests that need them fail under Miri unless they are
  excluded from the Miri run.
- Note: `MIRIFLAGS="-Zmiri-many-seeds"` reruns tests under several seeds to
  vary scheduling and allocation addresses. It samples more executions; it
  does not enumerate them.

## Loom

Upstream: <https://docs.rs/loom>

- Add it when: the crate implements its own concurrency primitive or lock-free
  structure on top of atomics, `UnsafeCell`, or manual synchronization. Code
  that only uses existing, well-tested primitives rarely needs it.
- Run: write tests inside `loom::model(|| { ... })`, switch the code under
  test to the `loom` replacements of the `std` types behind `cfg(loom)`, then
  run `RUSTFLAGS="--cfg loom" cargo test --release`.
- A pass shows: the assertions held for every thread interleaving Loom
  explored for that test body, with its thread count and its preemption bound.
- A pass does not show: correctness for more threads or larger inputs than
  the model used, or for code that does not go through Loom's types. Loom
  cannot model all behaviors that `Relaxed` ordering permits. A bounded run
  (`LOOM_MAX_PREEMPTIONS`) skips interleavings beyond the bound. Tests must be
  deterministic apart from scheduling.

## Property tests (`proptest`)

Upstream: <https://proptest-rs.github.io/proptest/>

- Add it when: a function has a property that can be stated over all inputs,
  such as an encode/decode round trip, an ordering or idempotence law, an
  invariant kept by a state transition, or agreement with a simpler reference
  implementation.
- Run: add `proptest` as a dev-dependency and write `proptest!` tests; they
  run under `cargo test`. Commit the `proptest-regressions` files so that
  recorded failures are replayed.
- A pass shows: the property held for the randomly generated cases of that
  run, plus the recorded regression cases.
- A pass does not show: that the property holds for all inputs. Only a sample
  of the input space is explored, and a rare special value is unlikely to be
  generated unless the strategy is written to produce it. Keep hand-picked
  unit tests for known edge cases.

## Fuzzing (`cargo-fuzz`)

Upstream: <https://rust-fuzz.github.io/book/cargo-fuzz.html>

- Add it when: the code parses or decodes data from outside the trust
  boundary, such as file formats, network messages, or user-supplied text.
- Run: `cargo fuzz init`, write a target under `fuzz/fuzz_targets/`, then
  `cargo fuzz run <target>`. `cargo-fuzz` drives libFuzzer and needs a nightly
  toolchain and a C++ compiler. Install with `cargo install cargo-fuzz`.
- A pass shows: no panic, crash, or sanitizer report occurred for the inputs
  generated during that run.
- A pass does not show: that no failing input exists. A fuzz run has no
  natural end; its coverage depends on the run time, the corpus, and how the
  target is written. It finds crashes and failed assertions, not wrong results
  that the target does not check.
- Note: fuzzing runs until stopped or until a failure, so it does not fit a
  commit hook. Use a time-boxed CI job or a scheduled job, and keep the corpus
  and any crashing inputs as regression tests.

## Choosing

| Concern in the code | First tool to consider |
| --- | --- |
| `unsafe` blocks and raw pointers | Miri |
| Custom synchronization or lock-free code | Loom, plus Miri |
| Properties over a large input space | `proptest` |
| Parsing of untrusted input | `cargo-fuzz`, plus `proptest` |

The tools overlap little. Adding one does not remove the need for another
where both concerns are present.

# Migrating from the earlier setup

Part of `/setup-haskell-lint`. The Existing Configuration Policy in the
skill's `instructions.md` applies to every step below.

Earlier versions of this setup used Fourmolu, the hook id `fourmolu-check`,
and a strict-check script that carried the warning flags itself. Present this
plan and ask before applying it:

1. Move the warning set into `cabal.project` or `stack.yaml` (step 3) and
   replace `scripts/haskell-strict-check.sh` with the current template. The
   variable `HASKELL_STRICT_GHC_OPTIONS` is no longer read.
2. Replace the `fourmolu-check` hook with `ormolu-check`. Ormolu and
   Fourmolu produce different layouts, so the first `ormolu --mode inplace`
   run reformats the code base; make that its own change.
3. Tell the user what changes in behavior: test suites and benchmarks are
   now built by the gate, `-Widentities`, `-Wpartial-fields`, and
   `-Wunused-packages` are new in the set, and a warm build directory no
   longer hides warnings.

If the repository formats with Fourmolu on purpose (a committed
`fourmolu.yaml`), report that the policy formatter is Ormolu and ask. If the
user keeps Fourmolu, leave their formatter gate as it is, do NOT add
`ormolu-check`, and tell them that `fourmolu --mode check .` exits 0 when it
finds no Haskell file.

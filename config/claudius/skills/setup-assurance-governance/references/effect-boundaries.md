# Effect boundary inventory

The `effect-boundaries` component of `/setup-assurance-governance`. The
template is
[effect-boundaries.md.template](../assets/effect-boundaries/effect-boundaries.md.template).

## Create the record

If `docs/assurance/effect-boundaries.md` does not exist, create it from the
template with empty tables and every `TODO(user)` field left in place. If it
exists, keep its rows and columns; report only what it lacks.

## Build inventory candidates from the code

Ask the user which component is the verified core. Then search the code and
collect candidates. Each candidate row gets status `candidate` and a note
saying how it was found (the search, file, and line). Search for:

- **Entry points:** `main` functions, HTTP routes and handlers, CLI commands,
  message and queue consumers, scheduled jobs, webhooks, RPC services.
- **Effects and I/O:** file system, network, database clients and raw SQL,
  process spawning, environment reads, clocks, random sources, logging that
  carries decisions, outbox or event publication.
- **Paths that skip the operation flow:** administrative commands and
  consoles, migrations, backup restoration, seed and fix-up scripts, other
  services or jobs holding credentials for the same data store.
- **Foreign code:** `extern` blocks and FFI bindings, `unsafe` blocks, code
  generated at build time, build scripts, procedural macros.
- **Configuration that changes meaning:** feature flags, conditional
  compilation, target-specific code, build profiles (overflow checks, panic
  strategy), runtime flags that select an implementation.
- **Restatements:** the same rule implemented again in clients, SQL
  constraints or triggers, policy files, or another service.

For a Rust workspace, useful starting points are `cargo metadata`,
`cargo tree -e features`, and searches for `extern "C"`, `unsafe`,
`#[cfg(`, `std::process`, `std::fs`, `std::net`, and the database client
crate. Adapt the searches to the language.

Fill only the columns the code shows: the path, its kind, and what it
reaches. Leave "Passes through the verified decision" as `unknown` unless
the call chain shows it, and say which call chain. Never mark a row
`reviewed`, never fill bypass prevention or closure from assumption, and
never decide that the inventory is complete.

## Report gaps

List for the user:

- candidates found in the code that the record does not list
- rows with `unknown` treatment, or `no` without evidence or an assumption
- outbound kinds with no rows at all (no administrative, migration, or
  restoration path listed) and whether the code suggests one exists
- operations with no production invocation evidence
- configuration differences without a basis
- areas not searched (generated code, other repositories, infrastructure)

These are candidates for review, not findings that the inventory is wrong
or complete. If a path that can produce the effect is missing from an
inventory a Claim relies on, recommend the Claim reassessment form.

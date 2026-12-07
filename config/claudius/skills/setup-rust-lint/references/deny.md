# Dependency policy with cargo-deny

The `deny` component of `/setup-rust-lint`. Templates are in `assets/deny/`.

`cargo deny --locked check` is the one owner of these findings: security
advisories, yanked crates, unmaintained and unsound crates, duplicate
versions, wildcard requirements, licenses, and crate sources. Do NOT add
`cargo audit` next to it; both read the same advisory database, so every
advisory would be reported twice. If the project already runs `cargo audit`,
report the overlap and ask the user whether to remove it.

## Prerequisites

- `cargo-deny`. Upstream install command:
  `cargo install --locked cargo-deny --version <version>`. In Nix dev shells
  the package is `cargo-deny`. The template was checked against cargo-deny
  0.22.2; confirm the installed version with `cargo deny --version`.
- Network access where the gate runs. It fetches the advisory database.
- A committed `Cargo.lock`.

## Steps

### 1. Create or merge `deny.toml`

If `deny.toml` does not exist, create it from
[deny.toml.template](../assets/deny/deny.toml.template).

If `deny.toml` (or `.cargo/deny.toml`) already exists, inspect it and ask the
user before changing it. Merge missing settings without replacing
project-specific exceptions, skips, or license decisions unless approved.

The template sets:

- `[advisories]`: yanked crates fail; unmaintained and unsound advisories apply
  to the whole dependency graph. Vulnerability advisories always fail.
- `[bans]`: duplicate versions of a crate fail (`multiple-versions = "deny"`)
  and wildcard version requirements fail (`wildcards = "deny"`). Path
  dependencies without a version are accepted only between unpublished
  workspace crates (`allow-wildcard-paths = true`).
- `[licenses]`: `allow = []` with a `TODO(user)` marker. cargo-deny denies every
  license that is not listed, so the gate fails until the list is filled in.
  Workspace crates are checked too, so each needs a `license` field.
- `[sources]`: only the crates.io registry is allowed; unknown registries and
  git sources fail.

### 2. Ask for the decisions that belong to the user

Ask the user for the accepted SPDX license identifiers and write exactly the
list they give. Do NOT choose a license policy for them, and do NOT copy the
licenses currently found in the dependency graph into `allow` just to get the
gate green. Report that the gate fails until the user has replaced the
`TODO(user)` marker.

If the project depends on another registry or on git repositories, ask the user
which ones are accepted and add them to `allow-registry` or `allow-git`.

Exceptions (`ignore`, `skip`, `exceptions`) carry a reason. Ask the user for
the reason instead of writing one for them.

### 3. Check the key names against the installed version

Before creating or merging the file, compare the key names with the cargo-deny
documentation for the installed version
(<https://embarkstudios.github.io/cargo-deny/checks/cfg.html>). The schema has
changed across versions: `vulnerability`, `notice`, and `severity-threshold` in
`[advisories]` and `deny`, `copyleft`, `unlicensed`, `allow-osi-fsf-free`, and
`default` in `[licenses]` were removed and are now reported as errors. Do NOT
add them. If an existing file uses them, report it and propose the migration.

## Gate behavior

The gate command is `cargo deny --locked check`. It runs the advisories, bans,
licenses, and sources checks and exits non-zero when any of them reports an
error.

- `--locked` makes the gate fail when `Cargo.lock` is missing or outdated.
  Without it, cargo-deny creates or updates the lock file and checks the
  result, which is neither check-only nor the dependency set under review.
- If the advisory database cannot be fetched, and also if no local copy
  exists, the gate fails. Do NOT add `--offline` to get past a network
  failure: it reuses the local copy of the database, and the gate then only
  fails once that copy is older than `maximum-db-staleness` (90 days by
  default).
- cargo-deny does not treat a missing `deny.toml` as an error. It prints a
  warning and uses its default configuration, which allows no license, so the
  gate fails on the licenses check with a message that does not name the
  missing file. Check that `deny.toml` exists when the gate fails that way.

## Relation to the Clippy gate

`clippy::multiple_crate_versions` and `clippy::wildcard_dependencies` report
what `[bans]` reports. The base component sets both to `allow` in
`[workspace.lints.clippy]`. Keep them off while this component is in place.

## Hooks and CI

The gate needs the network, so it runs in CI ([ci.md](ci.md)) and, if the user
asks, at the `pre-push` stage:

- Path A: [pre-push-hooks.nix.template](../assets/deny/pre-push-hooks.nix.template)
- Path B: [pre-push-hooks.yaml.template](../assets/deny/pre-push-hooks.yaml.template)

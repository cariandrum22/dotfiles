# Crate dependency-direction check

The `crate-deps` component of `/setup-rust-lint`. Templates are in
`assets/crate-deps/`.

The check reads `cargo metadata --format-version 1 --no-deps` and fails when a
workspace crate declares a dependency outside its allow-list.

## Prerequisites

- `python3` 3.15 or newer (the script refuses to run on older versions).

## Steps

1. Show the user the current dependencies of each workspace crate and ask for
   the intended allow-list per crate, for example a core crate that is allowed
   nothing and a ports crate that is allowed only the core.
2. If `crate-deps.toml` does not exist, create it from
   [crate-deps.toml.template](../assets/crate-deps/crate-deps.toml.template)
   and add one `[crates.<package name>]` table per crate, as the user stated.
   If the file exists, inspect it and ask before changing it.
3. If `scripts/crate-deps-check.py` does not exist, create it from
   [crate-deps-check.py.template](../assets/crate-deps/crate-deps-check.py.template)
   and make it executable. If it exists, inspect it and ask before changing it.

## Manifest

Keys per crate:

| Key | Meaning |
| --- | --- |
| `workspace` | workspace crates this crate may depend on (required) |
| `external` | crates from outside the workspace it may depend on (required) |
| `dev_workspace` | extra workspace crates allowed as dev-dependencies |
| `dev_external` | extra external crates allowed as dev-dependencies |

Use `[]` to allow nothing and `["*"]` to allow any crate of that kind. Names
are package names, not renamed aliases.

How dependencies are treated:

- Normal and build dependencies are always checked, including optional and
  target-specific ones.
- Dev-dependencies are NOT checked unless the crate's entry has `dev_workspace`
  or `dev_external`. They are not part of the built crate, and test-only crates
  are commonly wanted in a core crate. When either key is present, each
  dev-dependency must be in the normal list or the matching dev list.
- Only declared (direct) dependencies are checked. Transitive dependencies of
  external crates are out of scope; the `deny` component covers those.

## Gate behavior

The check fails when any of the following holds:

- `crate-deps.toml` is missing, is not valid TOML, has no `[crates.<name>]`
  table, lacks `version = 1`, or has unknown keys or wrong value types.
- A crate listed in the manifest is not a workspace member.
- An allow-list names a workspace crate that does not exist.
- A workspace crate has no entry, unless the manifest sets
  `unlisted_crates = "allow"`. Ask the user before setting it.
- `cargo metadata` fails.
- A checked dependency is not in the allow-list.

If the check reports a violation, report the crate and the dependency. Do NOT
widen the allow-list or add `"*"` to get the check green; changing the
allow-list is the user's decision.

The check compares declared dependencies by package name. It does not inspect
source code, so it does not detect a layering violation made through an
allowed crate.

## Hooks and CI

The gate runs in CI ([ci.md](ci.md)) and, if the user asks, at the `pre-push`
stage:

- Path A: [pre-push-hooks.nix.template](../assets/crate-deps/pre-push-hooks.nix.template)
- Path B: [pre-push-hooks.yaml.template](../assets/crate-deps/pre-push-hooks.yaml.template)

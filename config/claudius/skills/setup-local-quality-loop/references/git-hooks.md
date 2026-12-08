# `git-hooks` component

Wire [cachix/git-hooks.nix](https://github.com/cachix/git-hooks.nix) into the
root `flake.nix`: the input, the hook helpers, the `pre-commit-check` binding,
and the dev shell.

Component `git-hooks` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## What git-hooks.nix provides

- `git-hooks.lib.${system}.run { src; hooks; }` builds the hook set for one
  system. Its result carries `shellHook` and `enabledPackages`.
- `lib` exists only for `x86_64-linux`, `aarch64-linux`, and `aarch64-darwin`.
  A flake that evaluates another system fails on `git-hooks.lib.${system}`.
- The default hook runner is `prek`, shipped with a `pre-commit` command, so
  `pre-commit run ...` works in the dev shell. Set `package = pkgs.pre-commit;`
  in the `run` call only if the project needs upstream pre-commit.
- `shellHook` links the generated `.pre-commit-config.yaml` into the working
  tree, puts the runner on `PATH`, and installs a git hook for every stage
  that an enabled hook uses.
- `enabledPackages` is the list of `package` values of the enabled hooks. A
  tool that a hook only names in its `entry` string is not in it.
- Stage names are `pre-commit`, `commit-msg`, and `pre-push` (among others).
  The short forms `commit` and `push` are deprecated.
- A custom hook is an attribute set with `enable` and `entry`. `language`
  defaults to the value the runner expects; do not set it.

## Steps

1. Read `flake.nix`. Find the per-system function (the `system:` lambda of
   `flake-utils.lib.eachSystem`, or the project's own equivalent) and its
   `let` block. Confirm that the system list contains only systems that
   git-hooks.nix supports. If it uses `eachDefaultSystem` or lists another
   system, report it and ask before narrowing the list.

2. **Add the `git-hooks` input** (if not already present):

   ```nix
   git-hooks = {
     url = "github:cachix/git-hooks.nix";
     inputs.nixpkgs.follows = "nixpkgs";
   };
   ```

   If the project uses the old name `pre-commit-hooks` (i.e.
   `github:cachix/pre-commit-hooks.nix`), inspect all references first, report
   the proposed rename from `pre-commit-hooks` to `git-hooks`, and ask the user
   before changing it. When approved, update all references consistently in the
   same change.

3. **Add `git-hooks` to the parameters of the `outputs` function** (if not
   already present).

4. **Add the hook helpers** to the per-system `let` block (if not already
   present):

   ```nix
   mkHook = name: entry: {
     enable = true;
     inherit name entry;
     pass_filenames = false;
   };
   mkHookWithStages =
     name: entry: stages:
     (mkHook name entry) // { inherit stages; };
   ```

   `mkHook name entry` declares a hook that runs `entry` once on the
   `pre-commit` stage without file arguments. `mkHookWithStages` does the
   same for the listed stages. Extend a result with `// { ... }` for options
   such as `package`, `files`, or `always_run`.

   A hook that runs a Python script names the interpreter from Nix, such as
   `"${pkgs.python315}/bin/python3 ./scripts/<name>.py"`, instead of relying
   on the script's `#!/usr/bin/env python3` line. A commit made outside the
   dev shell then still runs the script with Python 3.15, not with an older
   `python3` from `PATH`.

5. **Add the `pre-commit-check` binding** (if not already present):

   ```nix
   pre-commit-check = git-hooks.lib.${system}.run {
     src = ./.;
     hooks = {
       # hooks go here
     };
   };
   ```

6. **Wire it into `devShells.default`**:
   - Append `pre-commit-check.enabledPackages` to `packages`
     (`packages = [ ... ] ++ pre-commit-check.enabledPackages;`). When the
     list has no entries, write `packages = pre-commit-check.enabledPackages;`
     instead: statix rejects `[ ] ++ ...` (W23, `empty_list_concat`), so the
     first lint run of a fresh project would fail.
   - Put `${pre-commit-check.shellHook}` into the `shellHook` string.

7. **Ignore the generated config.** Add `/.pre-commit-config.yaml` to
   `.gitignore`. The file is a link into the Nix store and must not be
   committed. If git tracks it today, that is the Preflight case of an
   existing hook manager.

8. **Pin the revision.** `flake.lock` is the pin. Run `nix flake lock`, check
   that `flake.lock` has a `git-hooks` node, and tell the user to commit it.
   Later upgrades are explicit: `nix flake update git-hooks`.

9. **Expose the check only when it can run in the sandbox.**
   `nix flake check` runs the hooks without network access and without the
   `.git` directory, so hooks that call `git` or download data fail there.
   Add this only for a hook set that needs neither:

   ```nix
   checks.pre-commit-check = pre-commit-check;
   ```

   Inside the per-system function this becomes
   `checks.<system>.pre-commit-check`. The CI gate does not depend on it; it
   runs `nix develop -c pre-commit run --all-files`.

10. **Verify.** Run `nix develop -c pre-commit run --all-files` and check
    that every enabled hook appears in the output. If the command cannot be
    run, say so; do not describe the wiring as verified.

## Important Notes

- Do NOT remove hooks that `flake.nix` already defines.
- Keep the structure of the existing `devShells.default`; add only the
  wiring.
- `deadnix` reports a helper that no hook uses. If a run ends with an unused
  helper, remove that helper and say so. This step restores it when a hook
  needs it.
- New files are invisible to the flake until git tracks them. Tell the user
  which files to add; do not stage them.

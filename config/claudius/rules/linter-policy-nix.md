## Linter and Formatter Configuration Policy - Nix

> This document extends `linter-policy-common.md`. To apply it to a repository, run
> `/setup-nix-flake components=lint`; this file states what is required and why.

### Required Tools

1. **nixfmt** (REQUIRED - Formatter)
   - The official Nix formatter, implementing the RFC 166 style
   - Check: `nixfmt --check <files>` (exits non-zero when a file would change)
   - Format: `nix fmt`, or `nixfmt <files>`
   - The nixpkgs attribute is `nixfmt`. `nixfmt-rfc-style` is a deprecated alias of the same
     package, and `nixfmt-classic` has been removed. Do NOT use `nixpkgs-fmt` or `alejandra`
     next to it; one formatter defines the style.
   - Pass files, not directories. `nixfmt` deprecates directory arguments.

2. **statix** (REQUIRED - Linter)
   - Reports anti-patterns such as manual `inherit`, useless parentheses, and repeated keys
   - Check: `statix check` (the whole tree, or one file or directory)
   - `statix fix` rewrites files; it is a developer command only
   - Optional configuration: `statix.toml` in the repository root

3. **deadnix** (REQUIRED - Dead Code Detection)
   - Reports unused bindings, lambda arguments, and lambda pattern names
   - Check: `deadnix --fail <files>`. Without `--fail` it exits 0 even when it finds dead code.
   - `deadnix --edit` rewrites files; it is a developer command only
   - Run it with its defaults. `--no-lambda-arg`, `--no-lambda-pattern-names`, and
     `--no-underscore` each switch a check off. Use one only with a stated reason, for
     example `--no-lambda-pattern-names` for files that `callPackage` loads.

4. **nil** or **nixd** (RECOMMENDED - Language Server)
   - For editors only; no hook or CI job depends on it

### Check-only Gates

Hooks and CI only check. The developer formats with `nix fmt` and applies fixes by hand or
with `statix fix` and `deadnix --edit`.

Two defaults violate this and must be overridden:

- The `nixfmt` hook of git-hooks.nix runs `nixfmt` without `--check`, which rewrites files.
- `deadnix` without `--fail` never fails.

### Hook Configuration

With [git-hooks.nix](https://github.com/cachix/git-hooks.nix), inside the `hooks` attribute
set of `git-hooks.lib.${system}.run`:

```nix
nixfmt = {
  enable = true;
  package = pkgs.nixfmt;
  # Check-only. Without `--check` the hook rewrites files.
  args = [ "--check" ];
};
statix.enable = true;
deadnix.enable = true;
```

The `deadnix` hook passes `--fail` by itself. Leave its `settings` at the defaults.

### Formatter Output

Expose the formatter as the flake `formatter` output so that `nix fmt` works. Use a wrapper
that passes the git-tracked `.nix` files to `nixfmt`; `/setup-nix-flake components=lint`
provides one. The hook and `nix fmt` MUST use the same `nixfmt` package.

### CI/CD Integration

Run the same hooks in CI through the project dev shell, so that the tool versions come from
`flake.lock`:

```yaml
- name: Run pre-commit hooks
  run: nix develop -c pre-commit run --all-files --show-diff-on-failure
```

Do NOT install the tools in CI with `nix-env` or `nix profile`; that bypasses the lock file.
`/setup-nix-flake components=ci-lint` generates the workflow.

### Editor Integration

- **VSCode**: the "Nix IDE" extension with `nil` or `nixd` as the language server and
  `nixfmt` as the formatter
- **Neovim**: `nil` or `nixd` through `nvim-lspconfig`, and `nixfmt` through `conform.nvim`

Format-on-save in an editor is a developer action and is allowed.

### Style Guidelines

- Prefer `let ... in` and explicit `pkgs.` prefixes or `inherit (pkgs) ...` over `with`.
  A `with` scope hides where a name comes from and defeats `deadnix`.
- Use `rec` only when an attribute set has to refer to itself; prefer `let` bindings.
- Use `inherit` and `inherit (x)` instead of `a = a;` and `a = x.a;`.
- Build conditional lists with `lib.optional` and `lib.optionals`, and transform attribute
  sets with `lib.mapAttrs` and `lib.filterAttrs`.
- Name lambda arguments that are deliberately unused with a leading underscore, or replace
  the pattern with `_:`; do not disable the `deadnix` check.

### Compliance Checklist

- [ ] `nixfmt`, `statix`, and `deadnix` hooks are enabled
- [ ] The `nixfmt` hook runs with `--check`
- [ ] `deadnix` runs with `--fail` and without relaxing flags, or each flag has a stated reason
- [ ] `nix fmt` formats with the same `nixfmt` package as the hook
- [ ] CI runs the hooks through `nix develop`

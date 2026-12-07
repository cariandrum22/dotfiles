# Setup Secrets Scanning

Add secret detection hooks to the project's `flake.nix`.

Component `secrets` of `/setup-local-quality-loop`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below.

## Prerequisites

- The project must have `git-hooks.nix` integrated in `flake.nix`. If not, tell the user to run `/setup-local-quality-loop components=git-hooks` first.

## Steps

### 1. Add secret scanning hooks to `flake.nix`

Add the hooks from [hooks.nix.template](../assets/secrets/hooks.nix.template) into the `hooks = { ... }` block inside `git-hooks.lib.${system}.run`. Do NOT duplicate hooks that already exist — if a hook already exists, skip it.

Hooks added:

- **gitleaks** — Scans staged changes for secrets (`protect --staged --redact`)
- **gitleaks-full-scan** — Scans the entire working tree for secrets (`detect --source . --no-git --redact`)
- **ripsecrets** — Fast secret scanner
- **detect-aws-credentials** — Detects AWS credentials in files
- **detect-private-keys** — Detects private keys in files

### 2. Check for `.gitleaks.toml`

If `.gitleaks.toml` exists in the project root, ensure both gitleaks and
gitleaks-full-scan entry commands include exactly one `--config .gitleaks.toml`.
Do not append a duplicate flag when it is already present. If a different
gitleaks config path is already configured, ask the user before changing it. If
`.gitleaks.toml` does not exist, use the default configuration.

## Important Notes

- Do NOT remove or modify any existing hooks.
- The `--redact` flag ensures secrets are not printed in hook output.
- gitleaks runs in two modes: `protect` (staged changes only, fast) and `detect` (full tree scan, thorough).

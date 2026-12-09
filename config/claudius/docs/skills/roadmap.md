# Skills Refactor Roadmap

This roadmap turns the current skills collection into a more natural structure
for modern OSS teams that want shared repository guardrails first and local
tooling second.

Status: `setup-repository-baseline` is now the first implemented primary skill.
The Rails consolidation is done: `setup-rails-project` replaced
`setup-rails-api` and absorbed the nine single-purpose Rails skills as opt-in
components. `setup-ruby-lint` stays separate for non-Rails Ruby and owns the
Sorbet component for both. The
Frontend/TypeScript consolidation is done: `setup-typescript-quality` absorbed
`setup-biome`, `setup-ts-typecheck`, `setup-typed-eslint-monorepo`,
`setup-stylelint`, and `setup-pandacss` as opt-in components. The IaC/OpenTofu
consolidation is done: `setup-tofu-project` absorbed `setup-tofu-lint`,
`setup-tftpl-lint`, and `setup-iac-security` as opt-in components, and
`setup-iac-structure` replaced `setup-multicloud-iac-structure` and
`setup-google-workspace-iac`. The cross-project foundation consolidation is
done: `setup-local-quality-loop` absorbed `setup-git-hooks`,
`setup-shell-lint`, `setup-file-hygiene`, `setup-secrets-scan`, and
`setup-commitlint` as components, `setup-nix-flake` absorbed `setup-nix-lint`
and `setup-nix-ci-lint` as opt-in components, and `setup-just` absorbed
`setup-just-lint` as an opt-in component. The remaining items below are still
open.

## Target shape

### 1. Repository governance first

Introduce a primary skill such as `setup-repository-baseline` that establishes:

- `CONTRIBUTING.md`
- `SECURITY.md`
- `CODEOWNERS`
- PR / issue templates
- merge strategy
- release and changelog policy
- source-of-truth guidance for commit / PR / release conventions

This should be the first skill users discover when they want to bootstrap a new
repository for collaborative development.

### 2. Hosted enforcement second

Introduce `setup-github-guardrails` for hosted or CI-backed enforcement:

- GitHub Actions baseline
- PR-title lint
- changelog / release workflow scaffolding
- optional commitlint in CI
- alignment with branch protection assumptions

The main policy should live here and in repository documents, not only in local
hooks.

### 3. Local tooling as an adapter layer

Introduce `setup-local-quality-loop` that chooses one of these paths:

- keep existing local hooks as-is
- adopt `pre-commit`
- adopt `git-hooks.nix`
- adopt `lefthook`
- skip local hooks

Current skills such as `setup-git-hooks`, `setup-commitlint`,
`setup-file-hygiene`, `setup-shell-lint`, and `setup-secrets-scan` should
become building blocks behind this adapter instead of the first user-facing
entry points.

Status: done for the building blocks. They are now the `git-hooks`,
`commitlint`, `file-hygiene`, `shell`, and `secrets` components of
`setup-local-quality-loop`, each still selectable on its own with
`components=...`. The backend choice above is decided: this skill is the
`git-hooks.nix` path. Its preflight stops and asks when a repository has no
flake or already uses another hook manager; the language skills keep a
pre-commit path of their own.

### 4. Optional Nix workspace

Keep Nix explicit and optional through a dedicated skill such as
`setup-nix-workspace`.

This skill can compose:

- `setup-nix-flake`
- `setup-git-hooks`
- `setup-nix-lint`
- `setup-nix-ci-lint`

but it should not define the repository's policy surface.

Status: partly done. `setup-nix-flake` absorbed `setup-nix-lint` and
`setup-nix-ci-lint` as the opt-in components `lint` and `ci-lint`.
`setup-git-hooks` became the `git-hooks` component of
`setup-local-quality-loop`. A separate `setup-nix-workspace` skill is no
longer planned: `setup-nix-flake` owns the flake, its lint, and the lint
workflow.

### 5. Domain baselines stay, but compose shared baselines

Existing orchestrators should survive, but change responsibilities:

- `setup-rails-project` replaced `setup-rails-api` (done). It reports missing
  shared baselines but does not run them yet.
- `setup-tofu-project` should remain primary. It absorbed the OpenTofu lint,
  tftpl lint, and IaC security skills as opt-in components (done).

Both should compose:

1. repository baseline
2. GitHub guardrails
3. local quality loop selection
4. language / framework-specific quality gates

## Near-term changes

1. Demote Git and hook implementation details
   Treat `setup-commitlint`, `setup-git-hooks`, `setup-file-hygiene`,
   `setup-secrets-scan`, and `setup-nix-ci-lint` as components rather than
   primary entry points. Done: the first four are components of
   `setup-local-quality-loop`, and `setup-nix-ci-lint` is the `ci-lint`
   component of `setup-nix-flake`.

2. Keep strong language-specific building blocks
   Preserve `setup-python-lint`, `setup-c-lint`, and `setup-sql-lint` as
   directly useful standalone skills. The earlier intent to keep `setup-biome`
   and `setup-ts-typecheck` standalone is superseded: they are now the `biome`
   and `typecheck` components of `setup-typescript-quality`, each still
   selectable on its own with `components=...`.

3. Narrow the top-level catalog
   After new primary skills exist, reduce discoverability of component skills
   that are mostly implementation details.

## Ordering for the actual refactor

1. Create new primary skills without deleting the current ones.
2. Rewire orchestrators to call the new primary shared baselines.
3. Reclassify old implementation-focused skills as secondary or internal.
4. Remove replaced workflow workarounds.

## Assurance governance layer

Status: `adr`, `add-invariant`, `check-tcb`, and `setup-assurance-governance`
are implemented. The remaining items are open.

These skills record decisions and evidence; they decide nothing. Each one
defers to a project-local copy of the same procedure, because an assured
project protects the skills that select its checks.

Open follow-ups:

1. The assurance record skills exist: `claim`, `decision-record`,
   `qualify-toolchain`, the evidence components of
   `setup-assurance-governance` (including a check for changes that mix
   protected inputs with other files), `setup-architecture-template`,
   `setup-rust-extraction`, `setup-release-provenance`, credential separation
   in `setup-github-guardrails`, and the `assured-rust-backend` profile.
   Python scripts require Python 3.15. Not verified: the Linux runs of the
   claim, decision, qualification, Rust, SQL, and credential scripts on
   Python 3.15 and the release workflow under `act`. The extraction gate, a
   Nix build of Charon and Aeneas, and `lake build` of an extracted model
   were run on Linux aarch64. Matching a decider's name to the listed holder of an authority
   shows that records agree, not that the person holds the authority.
2. The architecture template is not stored here. Expanding it needs one
   SHA-256 manifest that records the current approved set of files.
3. Keep `suggest-commit` as a standalone utility. It is invoked implicitly
   when writing a commit message, which a manual setup skill cannot do.
4. The per-ecosystem consolidation and improvement pass is done for every
   skill, and each linter and CI rule now agrees with its skill. The gates
   were run on macOS; the Lean, Kani, TLA+, and Tamarin gates, `lake check`,
   and `lake comparator` were also run in Linux containers. The generated
   GitHub Actions workflows were run locally with `act`, with a seeded
   violation per gate. Extraction regeneration and stale-output detection
   for a Rust-to-Lean route (`setup-rust-extraction`) and release provenance
   checks (`setup-release-provenance`) now exist. Still missing: Apalache
   setup. Still unverified: anything `act` cannot show
   (token permissions, required checks, branch protection, the cache
   service, fork pull requests), the GitLab example pipeline, the Haskell,
   Python, C, and SQL hook templates inside a git-hooks.nix flake, the dbt
   templater path of the SQL gate, and the `lake check` sandbox on a hosted
   runner or as a non-root user.
5. `rules/architecture-ddd-hexagonal.md` defers to a project's own
   architecture conventions, such as an expanded architecture template
   (done).

## Manual invocation across agents

All `setup-*` skills are intended for explicit invocation only because they
scaffold or modify repository configuration, hooks, and CI workflows:

- **Claude Code** (`targets.claude-code.invocation: manual` ->
  `disable-model-invocation: true`), **Codex**
  (`targets.codex.allow-implicit-invocation: false` -> `agents/openai.yaml`),
  and **OpenCode** (`targets.opencode.invocation: manual` ->
  `disable-model-invocation: true`) enforce manual-only invocation through
  target-specific metadata so these skills stay out of implicit model
  selection while remaining explicitly callable.
- **Antigravity** documents only `name` and `description` in skill frontmatter
  and provides no documented field to disable automatic invocation. All
  `setup-*` skills therefore include `Use only when the user explicitly
  requests this skill.` in their shared `description`. This wording is
  guidance to the model, not a guarantee that implicit invocation is
  prevented; each skill's Existing Configuration Policy remains a second
  safeguard before modifying existing files.

#!/usr/bin/env python3
"""Regression checks for Claudius skill guardrail invariants."""
# ruff: noqa: PLR0915, S404

from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
RAILS_PROJECT = "config/claudius/skills/setup-rails-project"
RAILS_PROJECT_COMPONENTS = {
    "rubocop": ["rubocop.yml.template"],
    "erb": ["erb_lint.yml.template"],
    "i18n": ["i18n-tasks.yml.template"],
    "capybara": [],
    "security": [],
    "db-safety": [
        "strong_migrations.rb.template",
        "database_consistency.yml.template",
    ],
    "testing": ["test_helper.rb.template"],
    "ci": ["ci.yml.template"],
}
REPLACED_RAILS_SKILLS = [
    "setup-rails-api",
    "setup-rubocop",
    "setup-erb-lint",
    "setup-i18n-lint",
    "setup-capybara-lint",
    "setup-sorbet",
    "setup-rails-security",
    "setup-rails-db-safety",
    "setup-rails-testing",
    "setup-rails-ci",
]
RUBY_LINT = "config/claudius/skills/setup-ruby-lint"
RUBY_LINT_COMPONENTS = {
    "rubocop": [
        "rubocop.yml.template",
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
    ],
    "sorbet": ["hooks.nix.template", "pre-commit-hooks.yaml.template"],
}
TS_QUALITY = "config/claudius/skills/setup-typescript-quality"
TS_QUALITY_COMPONENTS = {
    "typecheck": ["hooks.nix.template", "pre-commit-hooks.yaml.template"],
    "eslint": [],
    "biome": [
        "biome.json.template",
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
    ],
    "stylelint": [
        "stylelintrc.yml.template",
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
    ],
    "pandacss": [
        "panda-practices-check.mjs.template",
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
    ],
}
TS_QUALITY_ESLINT_REFERENCES = ["surface-selection.md", "rule-patterns.md"]
REPLACED_TS_QUALITY_SKILLS = [
    "setup-biome",
    "setup-ts-typecheck",
    "setup-typed-eslint-monorepo",
    "setup-stylelint",
    "setup-pandacss",
]
TOFU_PROJECT = "config/claudius/skills/setup-tofu-project"
TOFU_PROJECT_COMPONENTS = {
    "lint": ["hooks.nix.template", "tflint.hcl.template"],
    "tftpl": [
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
        "tftpl.vars.json.template",
        "tftpl-validate.sh.template",
    ],
    "security": ["hooks.nix.template"],
}
REPLACED_TOFU_SKILLS = [
    "setup-tofu-lint",
    "setup-tftpl-lint",
    "setup-iac-security",
]
IAC_STRUCTURE = "config/claudius/skills/setup-iac-structure"
IAC_STRUCTURE_COMPONENTS: dict[str, list[str]] = {
    "multicloud": [],
    "google-workspace": [],
}
REPLACED_IAC_STRUCTURE_SKILLS = [
    "setup-multicloud-iac-structure",
    "setup-google-workspace-iac",
]
LOCAL_LOOP = "config/claudius/skills/setup-local-quality-loop"
LOCAL_LOOP_COMPONENTS: dict[str, list[str]] = {
    "git-hooks": [],
    "shell": ["hooks.nix.template"],
    "file-hygiene": ["hooks.nix.template", "editorconfig.template"],
    "secrets": ["hooks.nix.template", "ci-steps.yml.template"],
    "commitlint": [
        "hooks.nix.template",
        "commitlint.config.cjs.template",
        "commitlint-pre-push.sh.template",
        "ci-steps.yml.template",
    ],
}
REPLACED_LOCAL_LOOP_SKILLS = [
    "setup-git-hooks",
    "setup-shell-lint",
    "setup-file-hygiene",
    "setup-secrets-scan",
    "setup-commitlint",
]
NIX_FLAKE = "config/claudius/skills/setup-nix-flake"
NIX_FLAKE_COMPONENTS = {
    "lint": ["hooks.nix.template", "formatter.nix.template"],
    "ci-lint": ["lint.yml.template"],
}
REPLACED_NIX_FLAKE_SKILLS = [
    "setup-nix-lint",
    "setup-nix-ci-lint",
]
JUST = "config/claudius/skills/setup-just"
JUST_COMPONENTS = {
    "lint": [
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
        "recipes.just.template",
    ],
}
REPLACED_JUST_SKILLS = [
    "setup-just-lint",
]


def read(relative_path: str) -> str:
    return (ROOT / relative_path).read_text(encoding="utf-8")


def check_contains(errors: list[str], relative_path: str, needle: str) -> None:
    if needle not in read(relative_path):
        errors.append(f"{relative_path}: missing expected text: {needle!r}")


def check_not_contains(errors: list[str], relative_path: str, needle: str) -> None:
    if needle in read(relative_path):
        errors.append(f"{relative_path}: forbidden text is present: {needle!r}")


def check_contains_normalized(
    errors: list[str],
    relative_path: str,
    needle: str,
) -> None:
    haystack = " ".join(read(relative_path).split())
    normalized_needle = " ".join(needle.split())
    if normalized_needle not in haystack:
        errors.append(f"{relative_path}: missing expected text: {needle!r}")


def check_not_regex(errors: list[str], relative_path: str, pattern: str) -> None:
    if re.search(pattern, read(relative_path), flags=re.MULTILINE):
        errors.append(f"{relative_path}: forbidden pattern matched: {pattern}")


def check_max_line_length(
    errors: list[str],
    relative_path: str,
    max_length: int,
) -> None:
    for line_number, line in enumerate(read(relative_path).splitlines(), start=1):
        if len(line) > max_length:
            errors.append(
                f"{relative_path}:{line_number}: line exceeds {max_length} chars",
            )


def nix_hook_block(errors: list[str], relative_path: str, hook: str) -> str:
    """Return the top-level `hook = ...` block of a hooks.nix template."""
    match = re.search(
        rf"^{re.escape(hook)}\s*=.*?(?=^[A-Za-z0-9_.-]+\s*=|\Z)",
        read(relative_path),
        flags=re.MULTILINE | re.DOTALL,
    )
    if match is None:
        errors.append(f"{relative_path}: hook {hook!r} not found")
        return ""
    return match.group(0)


def check_hook_setting(
    errors: list[str],
    relative_path: str,
    hook: str,
    setting: str,
) -> None:
    if setting not in nix_hook_block(errors, relative_path, hook):
        errors.append(f"{relative_path}: hook {hook!r} lacks {setting!r}")


def check_uses_are_sha_pinned(errors: list[str], relative_path: str) -> None:
    action_refs = re.findall(
        r"^\s*(?:-\s+)?uses:\s*([^\s#]+)",
        read(relative_path),
        flags=re.MULTILINE,
    )
    if not action_refs:
        errors.append(f"{relative_path}: no `uses:` found, nothing was checked")
    for uses in action_refs:
        if uses.startswith("./"):
            continue
        if "@" not in uses:
            errors.append(f"{relative_path}: action is not versioned: {uses}")
            continue
        _action, ref = uses.rsplit("@", 1)
        if not re.fullmatch(r"[0-9a-f]{40}", ref):
            errors.append(f"{relative_path}: action is not pinned by full SHA: {uses}")


def check_ci_skill(errors: list[str]) -> None:
    ci_template = f"{NIX_FLAKE}/assets/ci-lint/lint.yml.template"
    check_uses_are_sha_pinned(errors, ci_template)
    check_contains(errors, ci_template, "contents: read")
    check_contains(errors, ci_template, "--show-diff-on-failure")
    check_not_contains(errors, ci_template, "id-token: write")
    check_not_contains(errors, ci_template, "SKIP:")
    check_not_regex(errors, ci_template, r"uses:\s+[^@\s]+@v\d+")
    check_contains(errors, ci_template, "name: CI - Lint")
    check_contains(errors, ci_template, "      - __DEFAULT_BRANCH__")
    check_not_contains(errors, ci_template, '- "**"')
    check_contains(errors, ci_template, "timeout-minutes:")
    check_contains(errors, ci_template, "if [ ! -L .pre-commit-config.yaml ]; then")
    check_contains(errors, ci_template, "fetch-depth: 0")
    check_contains(errors, ci_template, "persist-credentials: false")
    check_contains(
        errors,
        ci_template,
        "cancel-in-progress: ${{ github.event_name == 'pull_request' }}",
    )
    check_max_line_length(errors, ci_template, 120)

    ci_instructions = f"{NIX_FLAKE}/references/ci-lint.md"
    check_contains(errors, ci_instructions, "only writer of the lint workflow")
    check_contains(errors, ci_instructions, "`assets/secrets/ci-steps.yml.template`")
    check_contains(errors, ci_instructions, "`CI - Lint`")
    check_contains(errors, ci_instructions, "Do not write a SHA from memory.")
    check_contains(errors, ci_instructions, "`tflint` | `nix develop -c tflint --init`")
    check_contains(errors, ci_instructions, "Do not skip hooks in CI by default.")
    check_contains(errors, ci_instructions, "`pre-commit-check.enabledPackages`")
    check_contains(errors, ci_instructions, "Do not replace the")
    check_contains(errors, ci_instructions, "workflow wholesale")
    check_contains(errors, ci_instructions, "merge/update it in place")
    check_not_contains(errors, ci_instructions, "nix run nixpkgs#tflint -- --init")
    check_not_contains(
        errors,
        ci_instructions,
        "Requires `tofu init` which may need provider credentials",
    )


def check_tofu_skill(errors: list[str]) -> None:
    tofu_hook = f"{TOFU_PROJECT}/assets/lint/hooks.nix.template"
    check_contains(errors, tofu_hook, 'temp_data_root="$(mktemp -d)"')
    check_contains(errors, tofu_hook, "TF_DATA_DIR=\"$data_dir\"")
    check_contains(errors, tofu_hook, "TF_IN_AUTOMATION=true")
    check_contains(errors, tofu_hook, "CHECKPOINT_DISABLE=true")
    check_contains(errors, tofu_hook, ".terraform.lock.hcl")
    check_contains(errors, tofu_hook, ".tofu-root-modules")
    check_contains(errors, tofu_hook, "(^|/)\\\\.tofu-root-modules$")
    check_contains(errors, tofu_hook, "init -backend=false -lockfile=readonly")
    check_hook_setting(
        errors,
        tofu_hook,
        "tofu-validate-no-backend",
        "pass_filenames = false",
    )
    check_hook_setting(errors, tofu_hook, "tflint", "pass_filenames = false")
    check_contains(errors, tofu_hook, "tofu fmt -check -diff")
    check_contains(errors, tofu_hook, "hclfmt-check")
    check_contains(errors, tofu_hook, 'cmp -s "$file" "$formatted"')
    check_contains(errors, tofu_hook, 'diff -u "$file" "$formatted"')
    check_contains(errors, tofu_hook, "TOFU_VALIDATE_ROOTS_FILE")
    check_contains(errors, tofu_hook, "TOFU_VALIDATE_ALLOW_NO_LOCKED_ROOTS")
    check_contains(errors, tofu_hook, "missing .terraform.lock.hcl")
    check_not_contains(errors, tofu_hook, 'entry = "${pkgs.opentofu}/bin/tofu fmt";')
    check_not_contains(errors, tofu_hook, "${pkgs.hclfmt}/bin/hclfmt -w")
    check_not_contains(errors, tofu_hook, 'dirname "$arg"')
    check_not_contains(
        errors,
        tofu_hook,
        "find . \\\n            -name '.terraform.lock.hcl'",
    )
    check_not_regex(errors, tofu_hook, r"init -backend=false(?! -lockfile=readonly)")
    check_contains(
        errors,
        tofu_hook,
        'files = "\\\\.(tf|tofu|tfvars)$|\\\\.(tftest|tofutest)\\\\.hcl$";',
    )
    check_contains(errors, tofu_hook, "has no configuration files")
    check_contains(errors, tofu_hook, 'hclfmt -check "$file"')
    check_contains(errors, tofu_hook, "missing .tflint.hcl")
    check_contains(errors, tofu_hook, "does not read .tofu files")
    check_contains(errors, tofu_hook, "no tracked .tf files")
    check_contains(errors, tofu_hook, '--config "$config" --recursive')
    check_not_contains(errors, tofu_hook, "tflint.enable = true")
    check_not_contains(errors, tofu_hook, "skipping")
    tflint_config = f"{TOFU_PROJECT}/assets/lint/tflint.hcl.template"
    check_contains(errors, tflint_config, 'preset  = "recommended"')
    check_not_contains(errors, tflint_config, "terraform_standard_module_structure")

    trivy_hook = f"{TOFU_PROJECT}/assets/security/hooks.nix.template"
    check_contains(errors, trivy_hook, "trivy-config = {")
    check_contains(errors, trivy_hook, "--severity HIGH,CRITICAL")
    check_contains(errors, trivy_hook, "--exit-code 1")
    check_contains(errors, trivy_hook, "--skip-check-update")
    check_contains(errors, trivy_hook, '--config ""')
    check_contains(errors, trivy_hook, "--misconfig-scanners terraform")
    check_contains(errors, trivy_hook, "no tracked OpenTofu files")
    check_contains(errors, trivy_hook, "entries without a statement")
    check_contains(errors, trivy_hook, "inline ignore comments are not allowed")
    check_hook_setting(errors, trivy_hook, "trivy-config", "pass_filenames = false")
    check_not_contains(errors, trivy_hook, "tfsec = {")
    check_not_contains(errors, trivy_hook, "pkgs.tfsec")
    check_not_contains(errors, trivy_hook, "MEDIUM")
    security = f"{TOFU_PROJECT}/references/security.md"
    check_contains(errors, security, "`statement` is required")
    check_contains(errors, security, "Trivy is the only scanner")

    tofu_rule = "config/claudius/rules/linter-policy-terraform.md"
    check_contains(errors, tofu_rule, "`/setup-tofu-project`")
    check_contains(errors, tofu_rule, "-backend=false -lockfile=readonly")
    check_contains(errors, tofu_rule, "--severity HIGH,CRITICAL")
    check_contains(errors, tofu_rule, 'preset  = "recommended"')
    check_contains(errors, tofu_rule, "Trivy is the only scanner")
    check_not_contains(errors, tofu_rule, "terraform_tfsec")
    check_not_contains(errors, tofu_rule, "pre-commit-terraform")
    check_not_regex(errors, tofu_rule, r"uses: \S+@(?![0-9a-f]{40}\b)")

    formatter = f"{NIX_FLAKE}/assets/lint/formatter.nix.template"
    check_contains(errors, formatter, 'git ls-files -- "$@"')
    check_not_contains(errors, formatter, 'exec ${pkgs.nixfmt}/bin/nixfmt "$@"')


def check_commitlint_skill(errors: list[str]) -> None:
    template = f"{LOCAL_LOOP}/assets/commitlint/ci-steps.yml.template"
    instructions = f"{LOCAL_LOOP}/references/commitlint.md"
    pre_push = f"{LOCAL_LOOP}/assets/commitlint/commitlint-pre-push.sh.template"
    hooks = f"{LOCAL_LOOP}/assets/commitlint/hooks.nix.template"
    config = f"{LOCAL_LOOP}/assets/commitlint/commitlint.config.cjs.template"

    # Every commitlint call names the config, so a missing or parent-directory
    # config cannot change the result.
    calls = [
        line.strip()
        for line in read(template).splitlines()
        if re.search(r"(^|[\s/|;&(])commitlint(\s|$|[;&|)])", line)
    ]
    if not calls:
        errors.append(f"{template}: no commitlint call found, nothing was checked")
    errors.extend(
        f"{template}: commitlint call without --config: {call}"
        for call in calls
        if "--config commitlint.config.cjs" not in call
    )
    # commitlint exits 0 on an empty range and on an empty message file.
    check_contains(
        errors,
        template,
        'git rev-list --count "${base_sha}..${PUSH_SHA}"',
    )
    check_contains(errors, template, 'git rev-list --count "${base_sha}..HEAD"')
    check_contains(errors, template, 'if [ -z "${PR_TITLE//[[:space:]]/}" ]; then')
    check_max_line_length(errors, template, 120)
    check_contains(errors, hooks, "--config commitlint.config.cjs --edit")
    check_contains(errors, hooks, "package = pkgs.commitlint;")
    check_hook_setting(errors, hooks, "commitlint", "pass_filenames = true;")
    check_hook_setting(errors, hooks, "commitlint-pre-push", "always_run = true;")
    check_not_contains(errors, hooks, "bash -c 'commitlint")
    check_not_contains(errors, config, '[1, "always"]')
    # pre-commit and prek pass the pushed range in the environment, not on stdin.
    check_contains(errors, pre_push, "PRE_COMMIT_FROM_REF")
    check_contains(errors, pre_push, "PRE_COMMIT_TO_REF")
    check_contains(errors, pre_push, 'git rev-list --count "$from_sha..$to_sha"')
    check_contains(errors, pre_push, '--config "$config_path"')
    check_not_contains(errors, pre_push, "while read")
    check_contains(errors, instructions, "does not create or edit workflows")
    check_contains(errors, instructions, "The list must not be empty.")

    check_contains(errors, template, "BEFORE_SHA: ${{ github.event.before }}")
    check_contains(
        errors,
        template,
        "DEFAULT_BRANCH: ${{ github.event.repository.default_branch }}",
    )
    check_contains(errors, template, "BASE_REF: ${{ github.base_ref }}")
    check_contains(errors, template, "PR_TITLE: ${{ github.event.pull_request.title }}")
    # The title and a single pushed commit go to commitlint on stdin: `--edit`
    # drops lines that start with `#`, so such a title would pass unlinted.
    check_contains(
        errors,
        template,
        "printf '%s (#%s)\\n' \"$PR_TITLE\" \"$PR_NUMBER\" |",
    )
    # N11: the title is linted as the squash-merge subject, with " (#N)".
    check_contains(
        errors,
        template,
        "PR_NUMBER: ${{ github.event.pull_request.number }}",
    )
    check_contains(errors, instructions, "GitHub appends ` (#<number>)`")
    # N11: commits merged in from upstream are skipped, new ones still linted.
    check_contains(
        errors,
        pre_push,
        'new="$(git rev-list --count "$from_sha..$to_sha" --not --remotes)"',
    )
    check_contains(errors, template, 'git log -1 --format=%B "$PUSH_SHA" | lint')
    check_not_regex(errors, template, r"commitlint[^\n]*--edit")
    # The steps read only the local clone: a shallow clone fails, and nothing
    # is fetched, so the checkout can drop its credentials.
    check_contains(errors, template, "git rev-parse --is-shallow-repository")
    check_contains(errors, template, "Check out with fetch-depth: 0.")
    check_not_contains(errors, template, "git fetch")
    check_contains(errors, template, 'git cat-file -e "${BEFORE_SHA}^{commit}"')
    check_contains(errors, template, 'git show-ref --verify --quiet "$base_ref"')
    check_not_contains(errors, template, '--depth=1')
    check_not_contains(
        errors,
        template,
        'printf \'%s\\n\' "${{ github.event.pull_request.title }}"',
    )
    check_contains(errors, instructions, "ask the user before")
    check_contains(errors, instructions, "replacing or rewriting")
    check_contains(errors, instructions, "report the proposed scope/rule delta")
    check_contains(errors, instructions, "ask the user before changing it")
    check_contains(errors, instructions, "approved, clearly missing baseline rules")
    check_contains(errors, pre_push, 'remote_name="${PRE_COMMIT_REMOTE_NAME:-}"')
    check_contains(errors, pre_push, "for ref in HEAD main master; do")
    check_contains(errors, pre_push, 'ref="refs/remotes/$remote_name/$ref"')
    check_not_contains(errors, pre_push, "refs/remotes/origin/HEAD")
    # C-19: the distributed template runs this repository's own logic; only
    # the header and how commitlint is found may differ. Behavior is tested in
    # scripts/claudius-skill-tests/ and scripts/test-commitlint-pre-push.sh.
    check_same_pre_push_logic(errors, pre_push, "scripts/commitlint-pre-push.sh")


def check_same_pre_push_logic(errors: list[str], template: str, script: str) -> None:
    def body(relative_path: str) -> str:
        text = read(relative_path)
        start = text.find("set -euo pipefail")
        if start < 0:
            errors.append(f"{relative_path}: missing 'set -euo pipefail'")
            return ""
        return text[start:]

    template_body = body(template).replace(
        'commitlint_bin="${1:-commitlint}"',
        'commitlint_bin="${COMMITLINT_BIN:-commitlint}"',
    )
    if template_body != body(script):
        errors.append(f"{template}: logic differs from {script}")


def check_tftpl_lint_skill(errors: list[str]) -> None:
    script = f"{TOFU_PROJECT}/assets/tftpl/tftpl-validate.sh.template"
    instructions = f"{TOFU_PROJECT}/references/tftpl.md"

    check_contains(errors, script, "hcl_string()")
    check_contains(errors, script, 'file_expr="$(hcl_string "${file}")"')
    check_contains(errors, script, 'vars_expr="$(hcl_string "${vars_file}")"')
    check_contains(errors, script, '"${engine}" -chdir="${console_dir}" console')
    check_contains(errors, script, 'console >/dev/null <<TFTPL_EOF')
    check_contains(errors, script, "tftpl-validate: failed to render")
    check_contains(
        errors,
        script,
        "templatefile(${file_expr}, jsondecode(file(${vars_expr})))",
    )
    check_not_contains(errors, script, '"${engine}" console -chdir=')
    check_not_contains(
        errors,
        script,
        'templatefile("${file}", jsondecode(file("${vars_file}")))',
    )
    check_contains(errors, script, 'console_dir="$(mktemp -d)"')
    check_contains(errors, script, 'vars_file="${file}.vars.json"')
    check_contains(errors, script, "no tracked .tftpl files")
    check_contains(errors, script, 'exit "${status}"')
    check_not_contains(errors, script, "TFTPL_CONSOLE_DIR")
    check_not_contains(errors, script, "exit 0")
    nix_hook = f"{TOFU_PROJECT}/assets/tftpl/hooks.nix.template"
    check_contains(errors, nix_hook, "pass_filenames = false")
    check_not_contains(errors, nix_hook, "mkHook")
    check_contains(errors, instructions, "discards the rendered output")
    check_contains(errors, instructions, "Do NOT print")
    check_contains(errors, instructions, "empty temporary directory")
    check_not_contains(errors, instructions, "console_dir")


def check_biome_skill(errors: list[str]) -> None:
    template = f"{TS_QUALITY}/assets/biome/biome.json.template"
    instructions = f"{TS_QUALITY}/references/biome.md"

    try:
        config = json.loads(read(template))
    except json.JSONDecodeError as error:
        errors.append(f"{template}: invalid JSON template: {error}")
        return
    check_max_line_length(errors, template, 100)

    assist_actions = (
        config.get("assist", {})
        .get("actions", {})
        .get("source", {})
    )
    if assist_actions.get("organizeImports") != "on":
        errors.append(
            f"{template}: assist.actions.source.organizeImports must be \"on\"",
        )
    if "organizeImports" in config:
        errors.append(f"{template}: top-level organizeImports is invalid for Biome 2")

    rules = config.get("linter", {}).get("rules", {})
    correctness = rules.get("correctness", {})
    style = rules.get("style", {})
    if "useArrayLiterals" in correctness:
        errors.append(f"{template}: useArrayLiterals belongs under style rules")
    if style.get("useArrayLiterals") != "error":
        errors.append(f"{template}: style.useArrayLiterals must be \"error\"")

    overrides = config.get("overrides", [])
    if not any("includes" in override for override in overrides):
        errors.append(f"{template}: Biome overrides must use includes")
    errors.extend(
        f"{template}: Biome overrides must not use include"
        for override in overrides
        if "include" in override
    )

    check_contains(
        errors,
        instructions,
        "`assist.actions.source.organizeImports`",
    )
    check_contains(errors, instructions, "The template enables `vcs.useIgnoreFile`")
    check_contains(errors, instructions, "If `.gitignore` is missing")
    check_contains(errors, instructions, "create an empty `.gitignore`")
    check_contains(errors, instructions, "requires the file to exist")
    check_not_contains(errors, instructions, "organizeImports.enabled")


def check_lean_lint_skill(errors: list[str]) -> None:
    script = "config/claudius/skills/setup-lean-lint/assets/lean-lint-check.sh.template"
    instructions = "config/claudius/skills/setup-lean-lint/instructions.md"
    skill = "config/claudius/skills/setup-lean-lint/skill.yaml"
    profile = "config/claudius/skills/setup-quality-profile/references/polyglot-oss.md"

    references = "config/claudius/skills/setup-lean-lint/references"
    rule = "config/claudius/rules/linter-policy-lean.md"

    for needle in (
        "lake build --wfail",
        "lake check-build",
        "lake check-lint",
        "lake lint",
        "lean-toolchain",
        "lake-manifest.json",
        "LEAN_LINT_ALLOW_NO_DRIVER",
    ):
        check_contains(errors, script, needle)
    # The lint surface is queried with `lake check-lint`, not by matching the
    # text of a `lake lint` error, and a missing surface is not a silent pass.
    check_not_contains(errors, script, "no lint driver configured")
    check_not_contains(errors, script, "grep -qi")
    check_not_contains(errors, script, "LEAN_LINT_REQUIRE_DRIVER")
    check_not_contains(errors, script, "lake lint --clippy")
    check_not_contains(errors, script, "lake lint --lint-all")
    check_not_contains(errors, script, "LEAN_LINT_SCOPE")

    check_contains(errors, instructions, "Lake does not provide a universal")
    check_contains(errors, instructions, "`--clippy` or `--lint-all`")
    check_contains(errors, instructions, "`env LEAN_LINT_ALLOW_NO_DRIVER=1`")
    check_contains(errors, instructions, "`lake check-lint`")
    check_contains(errors, instructions, "`linter-policy-lean.md`")
    check_contains(errors, instructions, "(references/proof-gate.md)")
    check_contains(errors, instructions, "(references/independent-validation.md)")
    check_not_contains(errors, instructions, "LEAN_LINT_REQUIRE_DRIVER")
    check_contains(errors, skill, "Lake lint checks")

    check_contains(errors, f"{references}/proof-gate.md", "Lean.collectAxioms")
    check_contains(errors, f"{references}/proof-gate.md", "lean-proof-gate.sh")
    validation = f"{references}/independent-validation.md"
    for needle in (
        "TODO(user)",
        "lake check-build",
        "seccomp=unconfined",
        "Do NOT pass `--inadvisably-no-sandbox`",
        "Read the exit status, not the log",
    ):
        check_contains_normalized(errors, validation, needle)

    for needle in (
        "lake build --wfail",
        "No gate runs `lake update`",
        "LEAN_LINT_ALLOW_NO_DRIVER=1",
        "It says nothing about whether the statement is the right one",
        "is not a result about an implementation",
    ):
        check_contains_normalized(errors, rule, needle)
    check_contains(
        errors,
        profile,
        "`lake lint` (a lint driver or `builtinLint`; absence is a recorded opt-out)",
    )
    check_not_contains(errors, profile, "lake lint --clippy")


def check_just_skill(errors: list[str]) -> None:
    template = f"{JUST}/assets/justfile.template"
    instructions = f"{JUST}/instructions.md"
    skill = f"{JUST}/skill.yaml"

    check_component_skill(errors, JUST, JUST_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, skill, "[project name,")
    check_contains(errors, instructions, "never a\ncomponent list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "Otherwise apply no component")
    check_contains(errors, instructions, "### 7. Apply the selected components")
    check_contains(
        errors,
        instructions,
        "`setup-local-quality-loop components=git-hooks`",
    )
    check_contains(errors, template, "set positional-arguments")
    check_contains(errors, template, "set export")
    check_contains(errors, template, "{{ project_name }}")
    check_not_contains(errors, template, "set positional-arguments := true")
    check_not_contains(errors, template, "set export := true")
    check_not_contains(errors, template, "{{project_name}}")
    # `just --fmt` is stable since just 1.50.0; `--evaluate` runs backticks.
    check_contains(errors, instructions, "just --fmt --check")
    check_contains(errors, instructions, "just --summary")
    check_contains(errors, instructions, "`just` 1.50.0 or later")
    check_not_contains(errors, instructions, "--fmt --check --unstable")
    check_not_contains(errors, instructions, "--fmt --unstable")
    check_not_contains(errors, instructions, "just --evaluate")
    check_not_contains(errors, instructions, "This skill replaces")


def check_profile_policy(errors: list[str]) -> None:
    tofu_profile = (
        "config/claudius/skills/setup-quality-profile/references/tofu-infra.md"
    )
    check_contains(errors, tofu_profile, "Use bounded provider constraints")
    check_contains(errors, tofu_profile, "Do not skip")
    check_contains(errors, tofu_profile, "Pin GitHub Actions by full commit SHA")
    check_contains(errors, tofu_profile, "Separate \"update deployment manifest\"")

    polyglot_profile = (
        "config/claudius/skills/setup-quality-profile/references/polyglot-oss.md"
    )
    check_contains(errors, polyglot_profile, "`ts-typecheck`")
    check_contains(errors, polyglot_profile, "`ruff-check`")
    check_contains(errors, polyglot_profile, "`mypy-check`")
    check_contains(errors, polyglot_profile, "`tsc-noEmit`")
    check_contains(
        errors,
        polyglot_profile,
        "do not rename existing component hook IDs",
    )
    # R-L8: profiles and rules name the gate scripts the skills install.
    check_contains(errors, polyglot_profile, "`./scripts/cargo-fmt-check.sh`")
    check_contains(errors, polyglot_profile, "`./scripts/lean-lint-check.sh`")
    check_not_regex(errors, polyglot_profile, r"(?m)^- `cargo fmt")
    check_contains(
        errors,
        "config/claudius/rules/linter-policy-go.md",
        "  run: ./scripts/go-format-check.sh",
    )

    guardrails = "config/claudius/skills/setup-github-guardrails/instructions.md"
    check_contains(errors, guardrails, "full commit SHA")
    check_contains(
        errors,
        guardrails,
        "gh api repos/<owner>/<repo>/commits/refs/tags/<tag> --jq .sha",
    )
    check_not_contains(errors, guardrails, "git ls-remote")
    # Guardrails verifies the lint workflow; ci-lint is its only writer.
    check_contains(
        errors,
        guardrails,
        "`setup-nix-flake components=ci-lint`, the only writer of the lint workflow",
    )
    check_contains(
        errors,
        guardrails,
        "tell the user to run `setup-nix-flake components=ci-lint`",
    )
    check_contains(errors, guardrails, "Do NOT add or\nrewrite these steps")
    for needle in (
        "persist-credentials: false",
        "pull_request_target",
        "workflow_run",
        "timeout-minutes",
        "unique across all workflows",
    ):
        check_contains(errors, guardrails, needle)

    local_loop = f"{LOCAL_LOOP}/instructions.md"
    check_contains(errors, local_loop, "CI does not skip local hooks by default")

    tofu_project = f"{TOFU_PROJECT}/instructions.md"
    check_contains(errors, tofu_project, "`setup-github-guardrails tofu-infra`")
    check_contains(
        errors,
        tofu_project,
        "GitHub Actions left on mutable tag references",
    )

    quality_profile = "config/claudius/skills/setup-quality-profile/instructions.md"
    check_contains(errors, quality_profile, "profile=rails-monorepo")
    check_contains(errors, quality_profile, "profile=polyglot-oss")


def check_pandacss_skill(errors: list[str]) -> None:
    skill = f"{TS_QUALITY}/skill.yaml"
    instructions = f"{TS_QUALITY}/references/pandacss.md"
    checker = f"{TS_QUALITY}/assets/pandacss/panda-practices-check.mjs.template"
    nix_hook = f"{TS_QUALITY}/assets/pandacss/hooks.nix.template"
    precommit_hook = f"{TS_QUALITY}/assets/pandacss/pre-commit-hooks.yaml.template"

    check_contains(errors, skill, "name: setup-typescript-quality")
    check_contains(errors, skill, "PandaCSS")
    check_contains(errors, skill, "React Router 7")
    check_contains(errors, instructions, "strictTokens: true")
    check_contains(errors, instructions, "jsxFramework: 'react'")
    check_contains(errors, instructions, "styled-system/")
    check_contains(errors, instructions, "React Router Framework mode")
    check_contains(errors, instructions, "links")
    check_contains(errors, instructions, "staticCss")
    check_contains(errors, instructions, "`pkgs.nodejs`")
    check_contains(errors, instructions, "node scripts/check-pandacss-practices.mjs")
    check_contains(errors, instructions, "Do not rely on Panda extraction")
    check_contains_normalized(errors, instructions, "report the proposed config delta")
    for needle in [
        "If `panda.config.ts` already exists",
        "Merge only missing compatible",
        "If the root CSS file already exists",
        "report the proposed Panda",
        "ask the user before adding or changing imports",
    ]:
        check_contains(errors, instructions, needle)
    check_contains(errors, checker, "strictTokens")
    check_contains(errors, checker, "inline style=")
    check_contains(errors, checker, "raw color")
    check_contains(errors, checker, "global.css")
    check_contains(errors, instructions, "PANDACSS_CHECK_TOKEN_PATHS")
    check_contains(errors, instructions, "PANDACSS_CHECK_RUNTIME_VAR_PATHS")
    check_contains(errors, checker, "pandacss-allow-runtime-var")
    check_contains(errors, nix_hook, "pandacss-practices")
    check_contains(errors, precommit_hook, "pandacss-practices")
    check_contains(errors, precommit_hook, "always_run: true")
    check_contains(errors, checker, "no source files found under")
    check_contains(errors, instructions, "@pandacss/preset-base")
    check_contains(errors, instructions, "@pandacss/vite")
    check_contains(errors, instructions, "panda codegen --check")
    check_not_contains(errors, instructions, '"baseUrl"')


def check_file_hygiene_skill(errors: list[str]) -> None:
    hooks = f"{LOCAL_LOOP}/assets/file-hygiene/hooks.nix.template"
    instructions = f"{LOCAL_LOOP}/references/file-hygiene.md"

    check_contains(errors, hooks, "final-newline-check")
    check_contains(errors, hooks, "trailing-whitespace-check")
    check_contains(errors, hooks, "git ls-files -z")
    check_contains(errors, hooks, "grep -Iq")
    check_contains(errors, hooks, "last_byte=")
    check_contains(errors, hooks, "[[:blank:]]$")
    check_contains(errors, hooks, 'args = [ "--fix=no" ];')
    # Configuration is found by the tools, not by eval-time path checks that
    # silently disable a hook when a file is missing or untracked.
    check_not_contains(errors, hooks, "builtins.pathExists")
    check_contains(errors, hooks, "editorconfig-checker.enable = true;")
    check_contains(errors, hooks, "markdownlint.enable = true;")
    check_contains(errors, hooks, "settings.force-exclude = true;")
    # The custom hooks fail outside a work tree instead of scanning nothing.
    check_contains(errors, hooks, "git rev-parse --is-inside-work-tree")
    # Without --enforce-all the hook checks nothing in `--all-files` CI runs.
    check_contains(errors, hooks, '"--enforce-all"')
    check_contains(errors, hooks, '"--maxkb=__MAX_KB__"')
    check_not_contains(errors, hooks, "check-vcs-permalinks")
    check_not_contains(errors, hooks, 'language = "system"')
    check_not_contains(errors, hooks, "end-of-file-fixer.enable = true")
    check_not_contains(errors, hooks, "trim-trailing-whitespace.enable = true")
    check_not_contains(errors, hooks, "mixed-line-endings.enable = true")
    check_not_contains(errors, hooks, "builtins.readFile")
    check_not_contains(errors, hooks, "configPath")
    check_contains(errors, instructions, "defaults are used when missing")
    check_contains(errors, instructions, "passes without checking anything")
    check_contains(errors, instructions, "`.markdownlint-cli2.*`")
    check_contains(errors, instructions, "`--enforce-all`")
    check_contains(errors, instructions, "tracked non-empty text files")
    check_contains(errors, instructions, "Keep file hygiene hooks check-only")
    check_contains(errors, instructions, "explicitly accepts auto-fix behavior")
    check_contains(errors, instructions, "configured with `--fix=no`")


def check_rubocop_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/rubocop/rubocop.yml.template"
    instructions = f"{RAILS_PROJECT}/references/rubocop.md"

    check_contains(errors, template, "__RUBY_VERSION__")
    check_contains(errors, instructions, "__RUBY_VERSION__")
    check_contains(errors, instructions, ".ruby-version")
    check_contains(errors, instructions, ".tool-versions")
    check_contains(errors, instructions, "mise.toml")
    check_contains(errors, instructions, "Gemfile")
    check_contains(errors, instructions, "Do not leave the `__RUBY_VERSION__`")
    check_contains(errors, template, "plugins:")
    check_not_contains(errors, template, "require:")
    check_contains(errors, template, "  # __OPTIONAL_PLUGINS__")
    check_not_contains(errors, template, "rubocop-minitest")
    check_contains(errors, instructions, "the full\n`  # __OPTIONAL_PLUGINS__` line")
    check_contains(errors, instructions, "Do not leave `__OPTIONAL_PLUGINS__`")
    for plugin in ["rubocop-minitest", "rubocop-rspec_rails", "rubocop-factory_bot"]:
        check_contains(errors, instructions, f"`{plugin}`")
    check_contains(errors, instructions, "rubocop-rails-omakase")
    check_contains(errors, instructions, "### 5. Add the `ruby-lint` hook")
    check_contains(errors, instructions, "If `.rubocop.yml` already exists")
    check_contains(errors, instructions, "ask the user before changing")
    check_contains(errors, instructions, "Do NOT duplicate plugin")
    check_contains(errors, instructions, "existing plugin order")


def check_rails_ci_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/ci/ci.yml.template"
    instructions = f"{RAILS_PROJECT}/references/ci.md"

    check_uses_are_sha_pinned(errors, template)
    check_contains(errors, template, "contents: read")
    check_contains(errors, template, '      - "**"')
    check_contains(errors, template, "  test:")
    # Display names are required-check names; `Lint` belongs to lint.yml.
    check_contains(errors, template, "name: Rails Test")
    check_contains(errors, template, "name: Rails Lint")
    check_contains(errors, template, "name: Ruby Scan")
    check_not_regex(errors, template, r"(?m)^    name: (Lint|Test)$")
    check_contains(errors, instructions, "`bin/bundler-audit check --update`")
    check_contains(errors, template, "ruby-version: __RUBY_VERSION__")
    check_not_contains(errors, template, "branches: [ main ]")
    check_not_contains(errors, template, "ruby-version: .ruby-version")
    check_not_regex(errors, template, r"uses:\s+[^@\s]+@v\d+")
    check_contains(errors, instructions, "push CI for all branches")
    check_contains(errors, instructions, "three jobs")
    check_not_contains(errors, instructions, "two jobs")
    check_contains(errors, instructions, "__RUBY_VERSION__")
    check_contains(errors, instructions, ".tool-versions")
    check_contains(errors, instructions, "mise.toml")
    check_contains(errors, instructions, "bundle exec rspec")
    check_contains(errors, instructions, "bin/rails test")
    check_contains(errors, instructions, "bundle exec brakeman --no-pager")
    check_contains(errors, instructions, "bundle exec rubocop -f github")
    check_contains(errors, instructions, "If `simplecov` is present")
    check_contains(errors, instructions, "permissions: contents: read")
    check_contains(errors, instructions, "full commit SHA")
    check_contains(errors, instructions, "Do not switch these actions back")
    check_contains(errors, instructions, "Do not replace the workflow")
    check_contains(errors, instructions, "wholesale")
    check_contains(errors, instructions, "merge/update it in place")
    check_contains(errors, template, "persist-credentials: false")
    check_contains(errors, template, "timeout-minutes:")
    for placeholder in ["SCAN_STEPS", "LINT_STEPS", "TEST_SERVICES", "TEST_STEPS"]:
        check_contains(errors, template, f"# __{placeholder}__")
        check_contains(errors, instructions, f"`# __{placeholder}__`")
    check_contains(errors, instructions, "This component owns every step")
    check_contains(errors, instructions, "Do NOT duplicate a step")
    for command in [
        "bundle exec bundler-audit check --update",
        "bundle exec erb_lint --config .erb_lint.yml --lint-all",
        "bundle exec i18n-tasks health",
        "bundle exec srb tc",
        "bundle exec database_consistency",
        "bin/rails db:test:prepare",
        "bin/rails test:all",
    ]:
        check_contains(errors, instructions, f"`{command}`")
    check_not_regex(errors, instructions, r"image: postgres:\d")
    check_contains(errors, instructions, "never `latest`")
    for reference in ["erb", "i18n", "security", "db-safety", "testing"]:
        path = f"{RAILS_PROJECT}/references/{reference}.md"
        check_contains(errors, path, "owned by the `ci` component")
        check_not_contains(errors, path, "Add to CI")


def check_component_skill(
    errors: list[str],
    skill_dir: str,
    components: dict[str, list[str]],
) -> None:
    instructions = f"{skill_dir}/instructions.md"
    skill = f"{skill_dir}/skill.yaml"

    check_contains(errors, skill, f"name: {Path(skill_dir).name}")
    check_contains(errors, skill, "invocation: manual")
    check_contains(errors, skill, "components=" + ",".join(components))
    check_contains(errors, instructions, "`components=...`")
    check_contains(errors, instructions, "Every component is opt-in")
    check_contains(errors, instructions, "Do NOT apply all components blindly")
    check_contains(errors, instructions, "Set up only the components")

    for component, assets in components.items():
        reference = f"{skill_dir}/references/{component}.md"
        check_contains(errors, instructions, f"`{component}`")
        check_contains(errors, instructions, f"(references/{component}.md)")
        if not (ROOT / reference).is_file():
            errors.append(f"{reference}: missing component reference")
            continue
        check_contains(errors, reference, "Existing Configuration Policy")
        check_not_contains(errors, reference, "](assets/")
        check_not_contains(errors, reference, "\\x27")
        check_not_contains(errors, reference, "there is no valid reason to deviate")
        check_not_contains(errors, reference, "replace** them with the values below")
        for asset in assets:
            asset_path = f"assets/{component}/{asset}"
            check_contains(errors, reference, f"(../{asset_path})")
            if not (ROOT / skill_dir / asset_path).is_file():
                errors.append(f"{skill_dir}/{asset_path}: missing asset")


def check_replaced_skills(
    errors: list[str],
    skill_dir: str,
    replaced: list[str],
) -> None:
    instructions = f"{skill_dir}/instructions.md"
    skills_dir = ROOT / "config/claudius/skills"
    errors.extend(
        f"{name}: replaced by {Path(skill_dir).name}"
        for name in replaced
        if (skills_dir / name).exists()
    )
    pattern = re.compile(
        "/(?:" + "|".join(replaced) + r")(?![A-Za-z0-9_-])",
    )
    for path in sorted(skills_dir.rglob("*.md")):
        relative_path = str(path.relative_to(ROOT))
        if relative_path == instructions:
            continue
        match = pattern.search(path.read_text(encoding="utf-8"))
        if match:
            errors.append(
                f"{relative_path}: refers to replaced skill {match.group(0)}",
            )


def check_rails_project_skill(errors: list[str]) -> None:
    instructions = f"{RAILS_PROJECT}/instructions.md"

    check_component_skill(errors, RAILS_PROJECT, RAILS_PROJECT_COMPONENTS)
    check_contains(errors, instructions, "`ci` must run last")
    check_contains(errors, instructions, "`setup-repository-baseline`")
    check_contains(errors, instructions, "`setup-local-quality-loop")
    check_contains(errors, instructions, "`setup-github-guardrails")
    check_contains(errors, instructions, "`setup-ruby-lint components=sorbet`")
    check_contains(errors, instructions, "If the\nname is `sorbet`")
    check_contains(errors, instructions, "No other component edits the workflow")
    check_not_contains(errors, instructions, "`ruby-lint` hook in `flake.nix`")
    check_not_contains(errors, instructions, "This skill")
    if (ROOT / RAILS_PROJECT / "references/sorbet.md").exists():
        errors.append(f"{RAILS_PROJECT}/references/sorbet.md: owned by {RUBY_LINT}")


def check_replaced_rails_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, RAILS_PROJECT, REPLACED_RAILS_SKILLS)


def check_typescript_quality_gates(errors: list[str]) -> None:
    gates = f"{TS_QUALITY}/references/gates.md"
    typecheck = f"{TS_QUALITY}/references/typecheck.md"
    rule = "config/claudius/rules/linter-policy-javascript-typescript.md"

    check_contains(errors, f"{TS_QUALITY}/instructions.md", "(references/gates.md)")
    for needle in [
        "package-lock.json",
        "pnpm-lock.yaml",
        "yarn.lock",
        "bun.lock",
        "`packageManager` field",
        "`__PM_RUN__`",
        "Fail closed",
        "always_run: true",
    ]:
        check_contains(errors, gates, needle)

    hard_coded_manager = re.compile(
        r"\b(?:npm|pnpm|yarn|bun) (?:run|add|install|exec|ci)\b|\bnpx\b",
    )
    for component in TS_QUALITY_COMPONENTS:
        reference = f"{TS_QUALITY}/references/{component}.md"
        check_contains(errors, reference, "(gates.md)")
        match = hard_coded_manager.search(read(reference))
        if match:
            errors.append(
                f"{reference}: hard-codes a package manager: {match.group(0)}",
            )

    for needle in ["tsc -b --noEmit", "`noCheck`", "--listFilesOnly", "TS5112"]:
        check_contains(errors, typecheck, needle)
    check_contains(errors, f"{TS_QUALITY}/references/biome.md", "--error-on-warnings")
    check_contains(errors, f"{TS_QUALITY}/references/eslint.md", "--max-warnings 0")
    check_contains(errors, f"{TS_QUALITY}/references/eslint.md", "projectService: true")

    check_contains(errors, rule, "`/setup-typescript-quality` skill")
    check_contains(errors, rule, "tsc -b --noEmit")
    check_contains(errors, rule, '"preset": "recommended"')
    check_uses_are_sha_pinned(errors, rule)
    for stale in ["--apply", ".eslintrc.js", "husky + lint-staged", "next lint"]:
        check_not_contains(errors, rule, stale)


def check_typescript_quality_templates(errors: list[str]) -> None:
    biome_template = f"{TS_QUALITY}/assets/biome/biome.json.template"

    check_contains(errors, biome_template, '"preset": "recommended"')
    check_not_contains(errors, biome_template, '"recommended":')
    check_not_contains(errors, biome_template, '"warn"')
    for component, script in [
        ("typecheck", "typecheck"),
        ("biome", "lint"),
        ("stylelint", "lint:css"),
    ]:
        for name in ["hooks.nix.template", "pre-commit-hooks.yaml.template"]:
            hook = f"{TS_QUALITY}/assets/{component}/{name}"
            check_contains(errors, hook, f"__PM_RUN__ {script}")
    for hook_path in sorted((ROOT / TS_QUALITY / "assets").glob("*/*hooks*")):
        hook = str(hook_path.relative_to(ROOT))
        for forbidden in [
            "--write",
            "--fix",
            "--no-errors-on-unmatched",
            "--allow-empty-input",
            "files:",
        ]:
            check_not_contains(errors, hook, forbidden)
        if hook.endswith(".yaml.template"):
            check_contains(errors, hook, "pass_filenames: false")
            check_contains(errors, hook, "always_run: true")


def check_typescript_quality_skill(errors: list[str]) -> None:
    instructions = f"{TS_QUALITY}/instructions.md"
    skill = f"{TS_QUALITY}/skill.yaml"
    eslint = f"{TS_QUALITY}/references/eslint.md"

    check_component_skill(errors, TS_QUALITY, TS_QUALITY_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, instructions, "`pandacss` must run last")
    check_contains(errors, instructions, "`typecheck` runs first")
    check_contains(
        errors,
        instructions,
        "### 2. Assign one owner per responsibility",
    )
    check_contains(errors, instructions, "do not set up both for one surface")
    check_contains(errors, instructions, "`css.linter.enabled: false`")
    check_contains(errors, instructions, "Do NOT remove anything")
    check_contains(
        errors,
        instructions,
        "`setup-local-quality-loop components=git-hooks`",
    )
    check_typescript_quality_gates(errors)
    check_typescript_quality_templates(errors)
    for name in TS_QUALITY_ESLINT_REFERENCES:
        check_contains(errors, eslint, f"(eslint/{name})")
        if not (ROOT / TS_QUALITY / "references/eslint" / name).is_file():
            errors.append(f"{TS_QUALITY}/references/eslint/{name}: missing reference")
    check_not_contains(errors, eslint, "](references/")
    check_not_contains(errors, eslint, "](../setup-quality-profile/")
    for profile in ["rails-monorepo", "polyglot-oss"]:
        link = f"../../setup-quality-profile/references/{profile}.md"
        check_contains(errors, eslint, f"({link})")
        if not (ROOT / TS_QUALITY / "references" / link).resolve().is_file():
            errors.append(f"{eslint}: broken link {link}")


def check_replaced_typescript_quality_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, TS_QUALITY, REPLACED_TS_QUALITY_SKILLS)


def check_rails_testing_skill(errors: list[str]) -> None:
    instructions = f"{RAILS_PROJECT}/references/testing.md"

    check_contains(errors, instructions, "rspec-rails")
    check_contains(errors, instructions, "spec/spec_helper.rb")
    check_contains(errors, instructions, "spec/rails_helper.rb")
    check_contains(errors, instructions, "before any other requires")
    check_contains(errors, instructions, "before application boot")
    check_contains(errors, instructions, "SimpleCov is already configured")
    check_contains(errors, instructions, "do not add a duplicate block")
    check_contains(errors, instructions, "If `.gitignore` exists")
    check_contains(errors, instructions, "ask the user before appending")
    template = f"{RAILS_PROJECT}/assets/testing/test_helper.rb.template"
    for path in [instructions, template, "config/claudius/rules/linter-policy-ruby.md"]:
        check_contains(errors, path, "minimum_coverage line: 90, branch: 85")
    check_not_contains(
        errors,
        instructions,
        "If not already present, add `coverage/` to `.gitignore`.",
    )


def check_repository_baseline_skill(errors: list[str]) -> None:
    instructions = (
        "config/claudius/skills/setup-repository-baseline/instructions.md"
    )

    check_contains(errors, instructions, "__REPOSITORY_NAME__")
    check_contains(errors, instructions, "__DEFAULT_BRANCH__")
    check_contains(errors, instructions, "__PRIMARY_OWNER__")
    check_contains(errors, instructions, "__SECURITY_CONTACT__")
    check_contains(errors, instructions, "Do not leave any")
    for needle in [
        "report missing baseline policy items",
        "report missing baseline security policy items",
        "report whether `Unreleased`",
        "report missing release-process items",
        "report missing PR-description fields",
        "inspect it and ask the user before changing it",
        "`TODO(user): name a non-public reporting contact`",
        "Never fill",
        "propose replacing only that list",
    ]:
        check_contains(errors, instructions, needle)


def check_i18n_lint_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/i18n/i18n-tasks.yml.template"
    instructions = f"{RAILS_PROJECT}/references/i18n.md"

    check_contains(errors, template, "base_locale: __BASE_LOCALE__")
    check_contains(errors, template, "locales: __LOCALES__")
    check_not_contains(errors, template, "base_locale: ja")
    check_not_contains(errors, template, "locales: [ja, en]")
    check_contains(errors, instructions, "__BASE_LOCALE__")
    check_contains(errors, instructions, "__LOCALES__")
    check_contains(errors, instructions, "Do not assume `ja`")
    check_contains_normalized(
        errors,
        instructions,
        "Do not append duplicate rule blocks",
    )
    check_contains(errors, instructions, "If `config/i18n-tasks.yml` already exists")
    check_contains(errors, instructions, "ask the user before")
    check_contains(errors, instructions, "Do NOT duplicate")
    check_contains(errors, instructions, "bundle exec i18n-tasks health")
    check_not_contains(errors, template, "adapter: file\n")
    check_not_contains(errors, instructions, "--format terminal")


def check_stylelint_skill(errors: list[str]) -> None:
    instructions = f"{TS_QUALITY}/references/stylelint.md"
    template = f"{TS_QUALITY}/assets/stylelint/stylelintrc.yml.template"

    check_contains(errors, instructions, "run: <pm-run> lint:css")
    check_contains(errors, instructions, '"<stylesheet-glob>\\" --max-warnings=0')
    check_not_contains(errors, instructions, "app/assets/stylesheets/**/*.{css,scss}'")
    check_contains(errors, instructions, "`css.linter.enabled: false`")
    check_contains(errors, instructions, "If a Stylelint config already exists")
    check_contains(errors, instructions, "Do not overwrite existing scripts")
    check_contains(errors, instructions, "`.github/workflows/ci.yml` exists")
    check_contains(errors, instructions, "ask the user before")
    check_contains(errors, instructions, "Do NOT duplicate")
    check_contains_normalized(errors, instructions, "Preserve the existing workflow")
    check_not_contains(errors, instructions, "run: yarn lint:css")
    check_not_contains(errors, instructions, "Run the following to install")
    check_contains(errors, template, 'ignoreValues: ["currentColor"')
    check_contains(errors, template, "expandShorthand: true")
    check_contains(errors, template, "scss/load-no-partial-leading-underscore")
    check_not_contains(errors, template, "expandShorthandProperties")
    check_not_contains(errors, template, "scss/at-import-no-partial-leading-underscore")
    check_contains(errors, template, "reportNeedlessDisables: true")
    check_contains(errors, template, "reportDescriptionlessDisables: true")


def check_rails_db_safety_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/db-safety/strong_migrations.rb.template"
    instructions = f"{RAILS_PROJECT}/references/db-safety.md"

    config = f"{RAILS_PROJECT}/assets/db-safety/database_consistency.yml.template"

    check_contains(errors, template, "StrongMigrations.target_version = __DB_VERSION__")
    check_contains(errors, template, "StrongMigrations.start_after = __START_AFTER__")
    check_not_contains(errors, template, "target_postgresql_version")
    check_contains(errors, config, "DatabaseConsistencyCheckers:")
    check_not_regex(errors, config, r"(?m)^enabled:")
    check_contains(errors, instructions, "`__DB_VERSION__`")
    check_contains(errors, instructions, "`__START_AFTER__`")
    check_contains(errors, instructions, "config/database.yml")
    check_contains(errors, instructions, "Docker Compose")
    check_contains(errors, instructions, "Do not leave a placeholder in Ruby code")
    check_contains(errors, instructions, "If the initializer already exists")
    check_contains(
        errors,
        instructions,
        "If `.database_consistency.yml` already exists",
    )


def check_tofu_project_skill(errors: list[str]) -> None:
    instructions = f"{TOFU_PROJECT}/instructions.md"
    skill = f"{TOFU_PROJECT}/skill.yaml"
    tftpl = f"{TOFU_PROJECT}/references/tftpl.md"
    local_loop = f"{LOCAL_LOOP}/instructions.md"
    content = read(instructions)

    check_component_skill(errors, TOFU_PROJECT, TOFU_PROJECT_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, skill, "comma-separated commitlint scopes")
    check_contains(errors, skill, "[vars_file=tftpl.vars.json]")
    check_not_contains(errors, skill, "engine=")
    check_not_contains(errors, skill, "tfsec")
    check_contains(errors, instructions, "If `flake.nix` does not exist, stop")
    check_contains(errors, instructions, "### Run mode")
    check_contains(errors, instructions, "never a\ncomponent list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "`lint`, `security`: propose these by default")
    check_contains(
        errors,
        instructions,
        "`setup-local-quality-loop components=git-hooks`",
    )
    check_contains(
        errors,
        instructions,
        "must run before `setup-nix-flake components=ci-lint`",
    )
    check_contains(errors, tftpl, "other than `components=...`")
    check_contains(errors, local_loop, "`setup-tofu-project components=lint`")
    check_contains(errors, local_loop, "`setup-tofu-project components=security`")
    after_completion = content.split("## After Completion", 1)[1]
    required = after_completion.split("Also mention these optional", 1)[0]

    check_contains(errors, instructions, "required config files")
    errors.extend(
        f"{instructions}: {needle} is not listed as a required config"
        for needle in (
            ".editorconfig",
            ".tflint.hcl",
            ".tofu-root-modules",
            "tftpl.vars.json",
        )
        if needle not in required
    )
    check_contains(errors, instructions, "optional override files")
    check_contains(errors, instructions, "markdownlint uses defaults")
    check_contains(errors, instructions, "typos uses defaults")
    check_contains(errors, instructions, "without explicit scopes")
    check_not_contains(errors, instructions, "ask the user for the list of scopes")
    if ".markdownlint.json" in required:
        errors.append(
            f"{instructions}: .markdownlint.json is listed as a required config",
        )
    if ".typos.toml" in required:
        errors.append(f"{instructions}: .typos.toml is listed as a required config")


def check_replaced_tofu_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, TOFU_PROJECT, REPLACED_TOFU_SKILLS)


def check_iac_structure_skill(errors: list[str]) -> None:
    instructions = f"{IAC_STRUCTURE}/instructions.md"
    skill = f"{IAC_STRUCTURE}/skill.yaml"
    multicloud = f"{IAC_STRUCTURE}/references/multicloud.md"

    check_component_skill(errors, IAC_STRUCTURE, IAC_STRUCTURE_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, skill, "[new|migrate]")
    check_contains(errors, skill, "[optional target clouds/regions]")
    check_contains(errors, skill, "[optional domain/customer]")
    check_contains(errors, instructions, "`new` or `migrate`")
    check_contains(errors, instructions, "never a component list")
    check_contains(errors, instructions, "`multicloud` runs first")
    check_contains(errors, instructions, "`setup-tofu-project`")
    check_contains(errors, instructions, "`.tofu-root-modules`")
    check_contains(errors, multicloud, "without the\n`components=...` token")
    for component in IAC_STRUCTURE_COMPONENTS:
        reference = f"{IAC_STRUCTURE}/references/{component}.md"
        check_contains(errors, reference, f"# `{component}` component")
        check_contains(errors, reference, "`setup-tofu-project`")
        check_contains(errors, reference, "`.tofu-root-modules`")
        check_contains(errors, reference, "init -backend=false -lockfile=readonly")
        check_not_regex(
            errors,
            reference,
            r"init -backend=false(?! -lockfile=readonly)",
        )
        check_not_contains(errors, reference, "Use this skill when")
        check_not_contains(errors, reference, ".agents/products")


def check_replaced_iac_structure_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, IAC_STRUCTURE, REPLACED_IAC_STRUCTURE_SKILLS)


def check_local_quality_loop_skill(errors: list[str]) -> None:
    instructions = f"{LOCAL_LOOP}/instructions.md"
    skill = f"{LOCAL_LOOP}/skill.yaml"
    commitlint = f"{LOCAL_LOOP}/references/commitlint.md"

    check_component_skill(errors, LOCAL_LOOP, LOCAL_LOOP_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(
        errors,
        skill,
        "<rails-monorepo|tofu-infra|polyglot-oss|assured-rust-backend> |",
    )
    check_contains(errors, skill, "comma-separated commitlint scopes")
    check_contains(errors, instructions, "never a\ncomponent list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "profile run")
    check_contains(errors, instructions, "`git-hooks` runs first")
    check_contains(errors, instructions, "propose all five components")
    check_contains(errors, instructions, "`git-hooks` cannot be dropped")
    check_contains(errors, instructions, "`setup-nix-flake components=lint`")
    check_contains(errors, instructions, "`setup-nix-flake components=ci-lint`")
    # The skill has one backend and checks its preconditions before any step.
    check_contains(errors, instructions, "This skill is the git-hooks.nix path.")
    content = read(instructions)
    if "## Preflight" not in content or content.index("## Preflight") > content.index(
        "## Steps",
    ):
        errors.append(f"{instructions}: Preflight must come before Steps")
    check_contains(errors, instructions, "git config --get core.hooksPath")
    check_contains(errors, instructions, "is\nthe only writer of the lint workflow")
    check_contains(errors, instructions, "Never report a check as passed")
    check_not_contains(errors, instructions, "This skill replaces")

    shell_hooks = f"{LOCAL_LOOP}/assets/shell/hooks.nix.template"
    shell = f"{LOCAL_LOOP}/references/shell.md"
    # The built-in shfmt hook runs `shfmt -w -l`; the gate must only check.
    check_contains(errors, shell_hooks, "/bin/shfmt -d -i 2")
    check_not_regex(errors, shell_hooks, r"/bin/shfmt[^\n]*\s-w\b")
    check_contains(errors, shell, "Never put `-w` into a hook or a CI step.")
    check_contains(errors, shell, "ignores EditorConfig files")

    secrets_hooks = f"{LOCAL_LOOP}/assets/secrets/hooks.nix.template"
    secrets_ci = f"{LOCAL_LOOP}/assets/secrets/ci-steps.yml.template"
    secrets = f"{LOCAL_LOOP}/references/secrets.md"
    # One scanner: staged changes in the hook, the full history in CI.
    check_contains(errors, secrets_hooks, "gitleaks.enable = true;")
    for needle in (
        "gitleaks-full-scan",
        "ripsecrets",
        "detect-aws-credentials",
        "detect-private-keys",
        "protect --staged",
        "detect --source",
    ):
        check_not_contains(errors, secrets_hooks, needle)
    check_contains(errors, secrets_ci, "gitleaks git --redact")
    check_contains(errors, secrets_ci, "git rev-parse --is-shallow-repository")
    check_max_line_length(errors, secrets_ci, 120)
    check_contains(errors, secrets, "does not edit workflows")

    check_contains(errors, commitlint, "without the profile name")
    check_contains(errors, commitlint, "(commitlint/scope-taxonomy.md)")
    check_not_contains(errors, commitlint, "](references/")
    if not (ROOT / LOCAL_LOOP / "references/commitlint/scope-taxonomy.md").is_file():
        errors.append(
            f"{LOCAL_LOOP}/references/commitlint/scope-taxonomy.md: missing reference",
        )


def check_replaced_local_quality_loop_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, LOCAL_LOOP, REPLACED_LOCAL_LOOP_SKILLS)


def check_nix_flake_skill(errors: list[str]) -> None:
    instructions = f"{NIX_FLAKE}/instructions.md"
    skill = f"{NIX_FLAKE}/skill.yaml"
    ci_lint = f"{NIX_FLAKE}/references/ci-lint.md"

    check_component_skill(errors, NIX_FLAKE, NIX_FLAKE_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, skill, "[project description,")
    check_contains(errors, instructions, "never a component list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "Otherwise apply no component")
    check_contains(errors, instructions, "### 7. Apply the selected components")
    check_contains(errors, instructions, "`ci-lint` must run last")
    check_contains(
        errors,
        instructions,
        "`setup-local-quality-loop components=git-hooks`",
    )
    check_contains(errors, ci_lint, "`assets/commitlint/ci-steps.yml.template`")
    check_not_contains(errors, instructions, "mentally")
    check_not_contains(errors, instructions, "This skill replaces")
    check_contains(errors, instructions, "Never report a check as passed")

    flake = f"{NIX_FLAKE}/assets/flake.nix.template"
    # `eachDefaultSystem` includes x86_64-darwin, which current nixpkgs and
    # git-hooks.nix do not support.
    check_contains(errors, flake, "flake-utils.lib.eachSystem supportedSystems")
    check_not_contains(errors, flake, "eachDefaultSystem")
    check_not_contains(errors, flake, "x86_64-darwin")
    check_contains(errors, flake, "github:NixOS/nixpkgs/nixpkgs-unstable")
    check_contains(errors, instructions, "Do not use `eachDefaultSystem`.")
    check_contains(
        errors,
        f"{NIX_FLAKE}/assets/envrc.template",
        "# shellcheck shell=bash",
    )

    lint_hooks = f"{NIX_FLAKE}/assets/lint/hooks.nix.template"
    lint = f"{NIX_FLAKE}/references/lint.md"
    # The built-in nixfmt hook rewrites files unless `--check` is passed.
    check_contains(errors, lint_hooks, 'args = [ "--check" ];')
    check_contains(errors, lint_hooks, "package = pkgs.nixfmt;")
    # These deadnix settings switch checks off.
    for setting in ("noLambdaArg", "noLambdaPatternNames", "noUnderscore"):
        check_not_contains(errors, lint_hooks, setting)
    check_contains(errors, lint, "each switch a\n  check off")
    check_not_contains(errors, lint_hooks, "nixfmt-rfc-style")
    errors.extend(
        f"{NIX_FLAKE}/assets/{name}: missing asset"
        for name in ["flake.nix.template", "envrc.template"]
        if not (ROOT / NIX_FLAKE / "assets" / name).is_file()
    )


def check_replaced_nix_flake_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, NIX_FLAKE, REPLACED_NIX_FLAKE_SKILLS)


def check_replaced_just_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, JUST, REPLACED_JUST_SKILLS)


def check_c_lint_skill(errors: list[str]) -> None:
    skill = "config/claudius/skills/setup-c-lint"
    base = f"{skill}/references/base.md"
    hooks = f"{skill}/assets/hooks.nix.template"
    precommit = f"{skill}/assets/pre-commit-hooks.yaml.template"
    format_script = f"{skill}/assets/clang-format-check.sh.template"
    tidy_script = f"{skill}/assets/clang-tidy-check.sh.template"

    # Both gates check all tracked files; clang-tidy is a push hook.
    for template in (hooks, precommit):
        check_contains(errors, template, "./scripts/clang-format-check.sh")
        check_contains(errors, template, "./scripts/clang-tidy-check.sh")
        check_contains(errors, template, "pre-push")
        check_not_contains(errors, template, "clang-format --dry-run")
    check_contains(errors, hooks, 'mkHookWithStages "clang-tidy-check"')
    check_not_contains(errors, hooks, "pass_filenames = true")
    check_not_contains(errors, precommit, "pass_filenames: true")
    # Fail closed: pinned release, required configuration, no empty input.
    for script in (format_script, tidy_script):
        check_contains(errors, script, 'required_major="{{LLVM_MAJOR}}"')
        check_contains(errors, script, "git ls-files -z -- '*.c' '*.cc' '*.cpp'")
    check_contains(errors, format_script, '--dry-run --Werror --style="$style"')
    check_contains(errors, format_script, 'style="file:$root/.clang-format"')
    check_contains(errors, format_script, "if [ ! -f .clang-format ]; then")
    check_contains(errors, format_script, "no tracked C or C++ files to check.")
    check_contains(errors, tidy_script, "--config-file=.clang-tidy --verify-config")
    check_contains(errors, tidy_script, "--warnings-as-errors='*'")
    check_contains(errors, tidy_script, "missing compilation database")
    check_contains(errors, tidy_script, "source files are missing from $database")
    check_not_contains(errors, tidy_script, "exec clang-tidy -p")
    for template in ("clang-tidy.template", "clang-tidy-cpp.template"):
        config = f"{skill}/assets/{template}"
        check_contains(errors, config, "clang-diagnostic-*,")
        check_contains(errors, config, "WarningsAsErrors: '*'")
        check_contains(errors, config, "HeaderFilterRegex: '.*'")
    check_contains(errors, base, "If `.clang-format` already exists")
    check_contains(errors, base, "If `.clang-tidy` already exists")
    check_contains(errors, base, "If the script already exists")


def check_sql_lint_skill(errors: list[str]) -> None:
    skill = "config/claudius/skills/setup-sql-lint"
    hooks = f"{skill}/assets/hooks.nix.template"
    precommit = f"{skill}/assets/pre-commit-hooks.yaml.template"
    script = f"{skill}/assets/sqlfluff-check.py.template"
    config = f"{skill}/assets/sqlfluff.template"

    # The hook runs the fail-closed script on all tracked files, check-only.
    for template in (hooks, precommit):
        check_contains(errors, template, "./scripts/sqlfluff-check.py")
        check_not_contains(errors, template, "sqlfluff lint")
        check_not_contains(errors, template, "sqlfluff fix")
    check_contains(errors, precommit, "pass_filenames: false")
    check_contains(errors, config, "dialect = __DIALECT__")
    check_contains(errors, config, "large_file_skip_fail = True")
    check_not_contains(errors, config, "ignore =")
    check_not_contains(errors, config, "warnings =")
    # A skipped file, a downgraded finding, and an empty input set all fail.
    check_contains(errors, script, '"--ignore",\n        "none",')
    check_contains(errors, script, "--exclude-per-directory=.sqlfluffignore")
    check_contains(errors, script, "no tracked SQL file to lint")
    check_contains(errors, script, "sqlfluff skipped")
    check_contains(errors, script, 'violation.get("warning")')
    check_not_contains(errors, script, '"fix"')


def check_just_lint_skill(errors: list[str]) -> None:
    instructions = f"{JUST}/references/lint.md"
    hooks = f"{JUST}/assets/lint/hooks.nix.template"

    recipes = f"{JUST}/assets/lint/recipes.just.template"
    pre_commit = f"{JUST}/assets/lint/pre-commit-hooks.yaml.template"

    check_contains(
        errors,
        hooks,
        'mkHook "just-evaluate" "${pkgs.just}/bin/just meta-evaluate"',
    )
    check_contains(
        errors,
        hooks,
        'mkHook "just-fmt-check" "${pkgs.just}/bin/just meta-check"',
    )
    check_contains(errors, pre_commit, "entry: just meta-check")
    check_contains(errors, pre_commit, "entry: just meta-evaluate")
    # A root-only `just --fmt --check` passes while a module is unformatted.
    check_contains(
        errors,
        recipes,
        "git ls-files -z -- ':(icase)justfile' ':(icase).justfile'",
    )
    check_contains(errors, recipes, "no tracked justfile found")
    check_contains(errors, recipes, "--summary")
    for path in (hooks, pre_commit, recipes, instructions):
        check_not_contains(errors, path, "--fmt --check --unstable")
        check_not_contains(errors, path, "--fmt --unstable")
    for path in (hooks, pre_commit, recipes):
        check_not_contains(errors, path, "--evaluate")
    check_not_contains(errors, instructions, "As of 20")
    check_not_contains(errors, instructions, "abandoned")
    check_contains(errors, instructions, "ask the user before changing")
    check_contains(
        errors,
        instructions,
        "Do NOT remove or modify any existing hooks without explicit user approval.",
    )
    check_not_contains(
        errors,
        instructions,
        "remove it. This repository has been abandoned since January 2024",
    )


def check_google_workspace_iac_skill(errors: list[str]) -> None:
    skill = f"{IAC_STRUCTURE}/skill.yaml"
    instructions = f"{IAC_STRUCTURE}/references/google-workspace.md"

    check_contains(errors, skill, "name: setup-iac-structure")
    check_contains(errors, skill, "Google Workspace")
    check_contains(errors, skill, "Cloud Identity")
    check_contains(errors, skill, "allow-implicit-invocation: false")

    for needle in [
        "Separate identity governance from Google Cloud project infrastructure.",
        "Never manage passwords, recovery channels, backup codes, or one-time secrets",
        "authoritative",
        "additive",
        "catalog-only",
        "Do not convert a group to authoritative management unless the user approves",
        "domain-wide delegation scopes minimal",
        "Treat Google Workspace exports",
        "Do not commit raw admin exports",
        "`data_sensitivity`",
        "`commit_allowed`",
        "Store only sanitized reproducible command output in `results/`",
        (
            "identity/access artifacts committed, sanitized, or kept outside "
            "the repository"
        ),
        "AWS IAM Identity Center",
        "Do not let a Google Workspace state mutate AWS account assignments directly.",
        "Do not run an apply until the user has reviewed",
        "## Provider Selection",
        "`hashicorp/google`",
        "Archived by its publisher",
        "`providers.tf`",
    ]:
        check_contains(errors, instructions, needle)
    check_not_contains(errors, instructions, "`provider.tf`")


def check_multicloud_iac_structure_skill(errors: list[str]) -> None:
    instructions = f"{IAC_STRUCTURE}/references/multicloud.md"

    check_contains(
        errors,
        instructions,
        "Determine the target clouds from the skill arguments",
    )
    check_contains(errors, instructions, "clouds outside the confirmed scope")
    check_contains(errors, instructions, "Create only the selected `stacks/<cloud>`")
    check_contains(errors, instructions, "only for selected clouds")
    check_contains(errors, instructions, "only for governed regions")
    check_not_contains(
        errors,
        instructions,
        "Create `stacks/aws`, `stacks/azure`, `stacks/gcp`",
    )
    check_contains(errors, instructions, "Terragrunt is an option, not a requirement")
    check_contains(errors, instructions, "google-workspace/")
    check_not_contains(errors, instructions, "component quality skills")


def check_typed_eslint_profile_selection(errors: list[str]) -> None:
    instructions = f"{TS_QUALITY}/references/eslint.md"
    main_instructions = f"{TS_QUALITY}/instructions.md"
    skill = f"{TS_QUALITY}/skill.yaml"
    quality_profile = "config/claudius/skills/setup-quality-profile/instructions.md"

    check_contains(errors, skill, "profile=rails-monorepo|polyglot-oss")
    check_contains(
        errors,
        main_instructions,
        "profile=<rails-monorepo|polyglot-oss>",
    )
    check_contains(
        errors,
        main_instructions,
        "setup-typescript-quality components=eslint profile=polyglot-oss",
    )
    check_contains(errors, main_instructions, "never a component list")
    check_contains(
        errors,
        quality_profile,
        "setup-typescript-quality components=eslint profile=polyglot-oss",
    )
    check_contains(errors, instructions, "without the\n`components=...` token")
    check_contains(errors, instructions, "profile=<rails-monorepo|polyglot-oss>")
    check_contains(errors, instructions, "profile=polyglot-oss")
    check_contains(errors, instructions, "Read the quality-profile reference")
    check_contains(
        errors,
        instructions,
        "Do not read or apply the `rails-monorepo` profile",
    )
    check_contains(errors, instructions, "Use the selected profile reference")


def check_source_spec_baselining_json(errors: list[str]) -> None:
    """The skill's JSON assets must parse (L-05)."""
    assets = ROOT / "config/claudius/skills/source-spec-baselining/assets"
    paths = sorted(assets.rglob("*.json"))
    if not paths:
        errors.append(f"{assets.relative_to(ROOT)}: no JSON assets found")
    for path in paths:
        relative_path = str(path.relative_to(ROOT))
        try:
            data = json.loads(read(relative_path))
        except json.JSONDecodeError as error:
            errors.append(f"{relative_path}: invalid JSON: {error}")
            continue
        if not isinstance(data, dict) or not data:
            errors.append(f"{relative_path}: expected a non-empty JSON object")


def check_shell_template_formatting(errors: list[str]) -> None:
    shfmt = shutil.which("shfmt")
    if shfmt is None:
        errors.append("shfmt is required to validate shell skill templates")
        return

    skills_dir = ROOT / "config/claudius/skills"
    shell_templates = sorted(
        str(path.relative_to(ROOT))
        for path in skills_dir.glob("*/assets/**/*.sh.template")
    )
    if not shell_templates:
        errors.append("no shell skill templates found; nothing was checked")
        return

    result = subprocess.run(
        [shfmt, "-i", "2", "-d", *shell_templates],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        details = (result.stdout + result.stderr).strip()
        errors.append(f"shell templates are not shfmt-formatted:\n{details}")


def check_rule_index(errors: list[str]) -> None:
    rules = ROOT / "config/claudius/rules"
    index = read("config/claudius/rules/INDEX.md")
    entries = re.findall(r"^- `([^`]+\.md)`", index, re.MULTILINE)
    sources = {path.name for path in rules.glob("*.md") if path.name != "INDEX.md"}
    indexed = set(entries)
    if len(entries) != len(indexed):
        errors.append("Duplicate entries in the shared rule index")
    if indexed != sources:
        errors.append(
            "Shared rule index differs from its sources "
            f"(missing={sorted(sources - indexed)}, stale={sorted(indexed - sources)})",
        )


def check_skill_catalog_inventory(errors: list[str]) -> None:
    skills_dir = ROOT / "config/claudius/skills"
    skill_names = {path.name for path in skills_dir.iterdir() if path.is_dir()}
    docs = [
        "config/claudius/docs/skills/catalog.yaml",
        "config/claudius/docs/skills/inventory.yaml",
    ]

    for relative_path in docs:
        documented: set[str] = set()
        in_skills = False
        for line in read(relative_path).splitlines():
            if line == "skills:":
                in_skills = True
                continue
            if in_skills and line and not line.startswith(" "):
                break
            match = re.match(r"^  ([A-Za-z0-9_-]+):\s*$", line)
            if in_skills and match:
                documented.add(match.group(1))
        missing = sorted(skill_names - documented)
        extra = sorted(documented - skill_names)
        if missing:
            errors.append(f"{relative_path}: missing skill entries: {missing}")
        if extra:
            errors.append(f"{relative_path}: stale skill entries: {extra}")


def check_setup_skill_safety_policy(errors: list[str]) -> None:
    for skill_dir in sorted((ROOT / "config/claudius/skills").glob("setup-*")):
        instructions = skill_dir / "instructions.md"
        skill_yaml = skill_dir / "skill.yaml"
        instructions_path = str(instructions.relative_to(ROOT))
        skill_yaml_path = str(skill_yaml.relative_to(ROOT))

        check_contains(errors, instructions_path, "## Existing Configuration Policy")
        check_contains_normalized(
            errors,
            instructions_path,
            "Before changing an existing repository file",
        )
        check_contains_normalized(errors, instructions_path, "ask the user to confirm")
        check_contains_normalized(
            errors,
            instructions_path,
            "even when the change is additive",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            (
                "When an existing file is involved, present a concise change "
                "plan before editing"
            ),
        )
        check_contains(errors, instructions_path, "`file`: target path")
        check_contains(errors, instructions_path, "`current_state`:")
        check_contains(
            errors,
            instructions_path,
            "`operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`",
        )
        check_contains(errors, instructions_path, "`proposed_delta`:")
        check_contains(errors, instructions_path, "`risk`:")
        check_contains(errors, instructions_path, "`question`:")
        check_contains(errors, instructions_path, "Default to `skip` or `merge`")
        check_contains(
            errors,
            instructions_path,
            "Use `replace` only when the user explicitly",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            (
                "If the user explicitly requested applying all changes without "
                "confirmation"
            ),
        )
        check_contains_normalized(
            errors,
            instructions_path,
            "do not wait for approval after presenting the plan",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            "Still follow the plan, preserve",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            "do not use `replace` unless the user explicitly",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            "Otherwise, if multiple existing files are affected",
        )
        check_contains(
            errors,
            instructions_path,
            "batch",
        )
        check_contains_normalized(
            errors,
            instructions_path,
            "wait for approval before editing any of them",
        )
        check_contains(errors, skill_yaml_path, "allow-implicit-invocation: false")
        check_not_contains(errors, skill_yaml_path, "  codex:\n    invocation: manual")
        check_not_contains(errors, instructions_path, "\\x27")
        check_not_contains(
            errors,
            instructions_path,
            "there is no valid reason to deviate",
        )
        check_not_contains(
            errors,
            instructions_path,
            "replace** them with the values below",
        )


RENDER_AGENTS = ("codex", "claude-code", "antigravity", "opencode")
MARKDOWN_LINK_RE = re.compile(r"\[[^\]]*\]\(([^)]+)\)")
SETUP_EXPLICIT_REQUEST_NOTE = "Use only when the user explicitly requests this skill."
MAX_SKILL_DESCRIPTION_LENGTH = 1024


def parse_skill_frontmatter(text: str) -> tuple[dict[str, str], str] | None:
    """Parse single-line YAML frontmatter from a rendered SKILL.md."""
    lines = text.splitlines()
    if not lines or lines[0] != "---":
        return None
    try:
        end = lines.index("---", 1)
    except ValueError:
        return None
    fields: dict[str, str] = {}
    for line in lines[1:end]:
        if ":" not in line or line.startswith((" ", "\t")):
            return None
        key, value = line.split(":", 1)
        fields[key.strip()] = value.strip()
    return fields, "\n".join(lines[end + 1 :])


def _target_block(raw: str, target: str) -> str:
    """Return the indented YAML block under `targets.<target>:`, or ''."""
    match = re.search(
        rf"^  {re.escape(target)}:\n((?:    .*\n?)*)",
        raw,
        flags=re.MULTILINE,
    )
    return match.group(1) if match else ""


def source_skill_target_flags(skill_dir: Path) -> dict[str, bool]:
    """Read target metadata flags declared in a skill's source skill.yaml."""
    raw = (skill_dir / "skill.yaml").read_text(encoding="utf-8")
    claude = _target_block(raw, "claude-code")
    codex = _target_block(raw, "codex")
    opencode = _target_block(raw, "opencode")
    return {
        "claude_manual": "invocation: manual" in claude,
        "claude_arg_hint": "argument-hint:" in claude,
        "codex_no_implicit": "allow-implicit-invocation: false" in codex,
        "codex_interface": "interface:\n" in codex,
        "opencode_manual": "invocation: manual" in opencode,
    }


def _check_rendered_manifest(
    errors: list[str],
    agent: str,
    render_root: Path,
    expected_skills: list[str],
) -> None:
    manifest_path = render_root / ".claudius-managed-files.json"
    if not manifest_path.is_file():
        errors.append(f"{agent} render: missing .claudius-managed-files.json")
        return
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    if manifest.get("version") != 1 or not isinstance(
        manifest.get("managed_files"),
        list,
    ):
        errors.append(f"{agent} render: invalid .claudius-managed-files.json")
        return
    listed = set(manifest["managed_files"])
    actual = {
        path.relative_to(render_root).as_posix()
        for path in render_root.rglob("*")
        if path.is_file() and path.name != ".claudius-managed-files.json"
    }
    if listed != actual:
        errors.append(
            f"{agent} render: manifest mismatch "
            f"(missing={sorted(listed - actual)}, extra={sorted(actual - listed)})",
        )
    rendered_skills = sorted(
        path.name for path in render_root.iterdir() if path.is_dir()
    )
    if rendered_skills != expected_skills:
        errors.append(
            f"{agent} render: rendered skills {rendered_skills} != {expected_skills}",
        )
    for forbidden in ("instructions.md", "skill.yaml"):
        leaked = sorted(
            path.relative_to(render_root).as_posix()
            for path in render_root.rglob(forbidden)
        )
        if leaked:
            errors.append(f"{agent} render: leaked source file(s): {leaked}")


def _check_claude_frontmatter(
    errors: list[str],
    name: str,
    fields: dict[str, str],
    flags: dict[str, bool],
) -> None:
    expected_keys = {"name", "description"}
    if flags["claude_manual"]:
        expected_keys.add("disable-model-invocation")
    if flags["claude_arg_hint"]:
        expected_keys.add("argument-hint")
    if set(fields) != expected_keys:
        errors.append(
            f"claude-code render: {name}/SKILL.md frontmatter keys "
            f"{sorted(fields)} != {sorted(expected_keys)}",
        )
    if flags["claude_manual"] and fields.get("disable-model-invocation") != "true":
        errors.append(
            f"claude-code render: {name}/SKILL.md must set "
            "disable-model-invocation: true",
        )
    if flags["claude_arg_hint"] and not fields.get("argument-hint"):
        errors.append(f"claude-code render: {name}/SKILL.md has empty argument-hint")


def _check_opencode_frontmatter(
    errors: list[str],
    name: str,
    fields: dict[str, str],
) -> None:
    expected_manual = name.startswith("setup-")
    expected_keys = {"name", "description"}
    if expected_manual:
        expected_keys.add("disable-model-invocation")
    if set(fields) != expected_keys:
        errors.append(
            f"opencode render: {name}/SKILL.md frontmatter keys "
            f"{sorted(fields)} != {sorted(expected_keys)}",
        )
    if expected_manual and fields.get("disable-model-invocation") != "true":
        errors.append(
            f"opencode render: {name}/SKILL.md must set disable-model-invocation: true",
        )


def _check_opencode_manual_skill_set(
    errors: list[str],
    render_root: Path,
    expected_skills: list[str],
) -> None:
    expected_manual = {name for name in expected_skills if name.startswith("setup-")}
    actual_manual: set[str] = set()
    for name in expected_skills:
        skill_md = render_root / name / "SKILL.md"
        if not skill_md.is_file():
            continue
        parsed = parse_skill_frontmatter(skill_md.read_text(encoding="utf-8"))
        if parsed is not None and "disable-model-invocation" in parsed[0]:
            actual_manual.add(name)
    if actual_manual != expected_manual:
        errors.append(
            "opencode render: disable-model-invocation skill set mismatch "
            f"(missing={sorted(expected_manual - actual_manual)}, "
            f"unexpected={sorted(actual_manual - expected_manual)})",
        )


def _check_setup_manual_flags(
    errors: list[str],
    name: str,
    flags: dict[str, bool],
) -> None:
    if not name.startswith("setup-"):
        return
    if not flags["claude_manual"]:
        errors.append(
            f"claude-code render: {name} must set invocation: manual in skill.yaml",
        )
    if not flags["codex_no_implicit"]:
        errors.append(
            f"codex render: {name} must set allow-implicit-invocation: false",
        )
    if not flags["opencode_manual"]:
        errors.append(
            f"opencode render: {name} must set invocation: manual in skill.yaml",
        )


def _unquote_yaml_scalar(value: str) -> str:
    if len(value) >= 2 and value[0] == value[-1] and value[0] in {"'", '"'}:  # noqa: PLR2004
        return value[1:-1]
    return value


def _check_setup_description(
    errors: list[str],
    agent: str,
    name: str,
    raw_description: str,
) -> None:
    if not name.startswith("setup-"):
        return
    description = _unquote_yaml_scalar(raw_description)
    if SETUP_EXPLICIT_REQUEST_NOTE not in description:
        errors.append(
            f"{agent} render: {name}/SKILL.md description must include "
            f"{SETUP_EXPLICIT_REQUEST_NOTE!r}",
        )
    if len(description) > MAX_SKILL_DESCRIPTION_LENGTH:
        errors.append(
            f"{agent} render: {name}/SKILL.md description exceeds "
            f"{MAX_SKILL_DESCRIPTION_LENGTH} chars ({len(description)})",
        )


def _check_non_claude_metadata(
    errors: list[str],
    agent: str,
    skill_dir: Path,
    fields: dict[str, str],
    flags: dict[str, bool],
) -> None:
    name = skill_dir.name
    openai_yaml = skill_dir / "agents/openai.yaml"
    if agent == "opencode":
        _check_opencode_frontmatter(errors, name, fields)
        if openai_yaml.exists():
            errors.append(f"{agent} render: unexpected {name}/agents/openai.yaml")
        return
    if set(fields) != {"name", "description"}:
        errors.append(
            f"{agent} render: {name}/SKILL.md unexpected frontmatter keys "
            f"{sorted(fields)}",
        )
    if agent == "codex":
        _check_codex_openai_yaml(errors, name, openai_yaml, flags)
    elif openai_yaml.exists():
        errors.append(f"{agent} render: unexpected {name}/agents/openai.yaml")


def _check_rendered_skill_metadata(
    errors: list[str],
    agent: str,
    skill_dir: Path,
    flags: dict[str, bool],
) -> None:
    name = skill_dir.name
    skill_md = skill_dir / "SKILL.md"
    if not skill_md.is_file():
        errors.append(f"{agent} render: missing {name}/SKILL.md")
        return
    parsed = parse_skill_frontmatter(skill_md.read_text(encoding="utf-8"))
    if parsed is None:
        errors.append(f"{agent} render: {name}/SKILL.md has invalid frontmatter")
        return
    fields, _body = parsed
    if fields.get("name") != name or not fields.get("description"):
        errors.append(f"{agent} render: {name}/SKILL.md missing name or description")
    _check_setup_description(errors, agent, name, fields.get("description", ""))

    _check_setup_manual_flags(errors, name, flags)
    if agent == "claude-code":
        _check_claude_frontmatter(errors, name, fields, flags)
        if (skill_dir / "agents/openai.yaml").exists():
            errors.append(f"{agent} render: unexpected {name}/agents/openai.yaml")
        return
    _check_non_claude_metadata(errors, agent, skill_dir, fields, flags)


def _check_codex_openai_yaml(
    errors: list[str],
    name: str,
    openai_yaml: Path,
    flags: dict[str, bool],
) -> None:
    need_yaml = flags["codex_no_implicit"] or flags["codex_interface"]
    if not need_yaml:
        if openai_yaml.exists():
            errors.append(f"codex render: unexpected {name}/agents/openai.yaml")
        return
    if not openai_yaml.is_file():
        errors.append(f"codex render: missing {name}/agents/openai.yaml")
        return
    policy = openai_yaml.read_text(encoding="utf-8")
    if flags["codex_no_implicit"] and "allow_implicit_invocation: false" not in policy:
        errors.append(
            f"codex render: {name}/agents/openai.yaml must disable implicit invocation",
        )
    if flags["codex_interface"] and (
        "display_name:" not in policy or "short_description:" not in policy
    ):
        errors.append(
            f"codex render: {name}/agents/openai.yaml must include interface fields",
        )


def _check_rendered_md_links(
    errors: list[str],
    agent: str,
    render_resolved: Path,
    path: Path,
    text: str,
) -> None:
    relative = path.relative_to(render_resolved).as_posix()
    for match in MARKDOWN_LINK_RE.finditer(text):
        target = match.group(1).split("#", 1)[0].strip()
        if not target or target.startswith(("http://", "https://", "mailto:")):
            continue
        resolved = (path.parent / target).resolve()
        if not resolved.is_relative_to(render_resolved) or not resolved.exists():
            errors.append(
                f"{agent} render: {relative} has broken link {match.group(1)!r}",
            )


def _check_rendered_body_and_links(
    errors: list[str],
    agent: str,
    render_root: Path,
    slash_skill_re: re.Pattern[str],
) -> None:
    render_resolved = render_root.resolve()
    for path in sorted(render_root.rglob("*")):
        if not path.is_file():
            continue
        if path.suffix != ".md" and not path.name.endswith(".template"):
            continue
        relative = path.relative_to(render_root).as_posix()
        text = path.read_text(encoding="utf-8")
        if slash_skill_re.search(text) or "`/setup-*`" in text:
            errors.append(
                f"{agent} render: {relative} contains slash-command skill syntax",
            )
        if "instructions.md" in text:
            errors.append(f"{agent} render: {relative} references instructions.md")
        if "$ARGUMENTS" in text:
            errors.append(f"{agent} render: {relative} contains $ARGUMENTS")
        if path.suffix != ".md":
            continue
        _check_rendered_md_links(errors, agent, render_resolved, path, text)


def _check_rendered_template_leak_detection(
    errors: list[str],
    slash_skill_re: re.Pattern[str],
) -> None:
    """Negative control: .template leaks of instructions.md/$ARGUMENTS must fail."""
    with tempfile.TemporaryDirectory(prefix="claudius-template-leak-") as tmp:
        root = Path(tmp).resolve()
        sample = root / "demo/assets/example.md.template"
        sample.parent.mkdir(parents=True)
        sample.write_text(
            "See `instructions.md` and pass `$ARGUMENTS`.\n",
            encoding="utf-8",
        )
        caught: list[str] = []
        _check_rendered_body_and_links(caught, "fixture", root, slash_skill_re)
        errors.extend(
            f"rendered template leak negative control missed {needle!r}: {caught}"
            for needle in ("references instructions.md", "contains $ARGUMENTS")
            if not any(needle in entry for entry in caught)
        )


def _check_opencode_manual_set_negative_control(errors: list[str]) -> None:
    """Negative control: a non-setup skill marked manual in OpenCode must fail."""
    with tempfile.TemporaryDirectory(prefix="claudius-opencode-manual-") as tmp:
        root = Path(tmp).resolve()
        for name in ("setup-demo", "suggest-commit"):
            skill_md = root / name / "SKILL.md"
            skill_md.parent.mkdir(parents=True)
            skill_md.write_text(
                f"---\nname: {name}\ndescription: demo\n"
                "disable-model-invocation: true\n---\n\n# Demo\n",
                encoding="utf-8",
            )
        caught: list[str] = []
        _check_opencode_manual_skill_set(caught, root, ["setup-demo", "suggest-commit"])
        if not any("suggest-commit" in entry for entry in caught):
            errors.append(
                "opencode manual-set negative control missed non-setup skill: "
                f"{caught}",
            )


def check_rendered_skills_all_agents(errors: list[str]) -> None:
    claudius = os.environ.get("CLAUDIUS_BIN", "claudius")
    source_root = ROOT / "config/claudius/skills"
    source_dirs = sorted(path for path in source_root.iterdir() if path.is_dir())
    expected_skills = [path.name for path in source_dirs]
    source_flags = {path.name: source_skill_target_flags(path) for path in source_dirs}
    slash_skill_re = re.compile(
        r"(?<![A-Za-z0-9_./-])/(?:"
        + "|".join(re.escape(name) for name in expected_skills)
        + r")\b",
    )
    _check_rendered_template_leak_detection(errors, slash_skill_re)
    _check_opencode_manual_set_negative_control(errors)

    for agent in RENDER_AGENTS:
        with tempfile.TemporaryDirectory(prefix=f"claudius-{agent}-render-") as tmp:
            render_root = Path(tmp).resolve()
            env = {**os.environ, "XDG_CONFIG_HOME": str(ROOT / "config")}
            result = subprocess.run(
                [
                    claudius,
                    "skills",
                    "render",
                    "--agent",
                    agent,
                    "--output",
                    tmp,
                    "--prune",
                ],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            if result.returncode != 0:
                errors.append(
                    f"{agent} skill render failed: "
                    f"{result.stderr.strip() or result.stdout.strip()}",
                )
                continue
            _check_rendered_manifest(errors, agent, render_root, expected_skills)
            for name in expected_skills:
                _check_rendered_skill_metadata(
                    errors,
                    agent,
                    render_root / name,
                    source_flags[name],
                )
            if agent == "opencode":
                _check_opencode_manual_skill_set(errors, render_root, expected_skills)
            _check_rendered_body_and_links(errors, agent, render_root, slash_skill_re)


def check_git_hooks_skill(errors: list[str]) -> None:
    instructions = f"{LOCAL_LOOP}/references/git-hooks.md"

    check_contains_normalized(errors, instructions, "report the proposed rename")
    check_contains_normalized(errors, instructions, "ask the user before changing it")
    check_contains(errors, instructions, "update all references consistently")
    check_not_contains(errors, instructions, "mentally")
    # `language` defaults to the value the hook runner expects.
    check_not_contains(errors, instructions, 'language = "system"')
    check_contains(errors, instructions, "pass_filenames = false;")
    check_contains(errors, instructions, "Add `/.pre-commit-config.yaml` to")
    check_contains(errors, instructions, "`flake.lock` is the pin")
    check_contains(errors, instructions, "`nix flake update git-hooks`")
    check_contains(errors, instructions, "`checks.<system>.pre-commit-check`")


def check_ruby_lint_skill(errors: list[str]) -> None:
    template = f"{RUBY_LINT}/assets/rubocop/rubocop.yml.template"
    rails_template = f"{RAILS_PROJECT}/assets/rubocop/rubocop.yml.template"
    instructions = f"{RUBY_LINT}/references/rubocop.md"
    sorbet = f"{RUBY_LINT}/references/sorbet.md"
    rule = "config/claudius/rules/linter-policy-ruby.md"

    check_component_skill(errors, RUBY_LINT, RUBY_LINT_COMPONENTS)
    skill = f"{RUBY_LINT}/skill.yaml"
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_not_contains(errors, f"{RUBY_LINT}/instructions.md", "This skill")
    check_contains(errors, template, "plugins:")
    check_not_contains(errors, template, "require:")
    rails_lines = set(read(rails_template).splitlines())
    shared = [
        line
        for line in read(template).splitlines()
        if line.strip() and "gemspec" not in line
    ]
    errors.extend(
        f"{rails_template}: missing shared RuboCop line: {line!r}"
        for line in shared
        if line not in rails_lines
    )
    for hook in ["hooks.nix.template", "pre-commit-hooks.yaml.template"]:
        path = f"{RUBY_LINT}/assets/rubocop/{hook}"
        check_contains(errors, path, "bundle exec rubocop --format quiet")
        check_not_regex(errors, path, r"rubocop .*(-a\b|-A\b|--autocorrect)")
        check_not_contains(errors, path, "pass_filenames: true")
        sorbet_hook = f"{RUBY_LINT}/assets/sorbet/{hook}"
        check_contains(errors, sorbet_hook, "bundle exec srb tc")
    check_contains(errors, sorbet, "Sorbet/TrueSigil:")
    check_contains(errors, sorbet, "Do not write `sorbet/config`")
    check_contains(errors, sorbet, "bundle exec tapioca init")
    check_not_contains(errors, sorbet, "--dir app\n--dir lib")
    for path in [instructions, rule]:
        check_contains(errors, path, "RuboCop 1.72")
        check_contains(errors, path, "--force-exclusion")
    for needle in [
        "/setup-ruby-lint",
        "/setup-rails-project",
        "(OPTIONAL - one per project)",
        "Sorbet/TrueSigil:",
        "bundle exec bundler-audit check --update",
    ]:
        check_contains(errors, rule, needle)
    check_not_contains(errors, rule, "Sorbet** (REQUIRED")
    check_not_contains(errors, rule, "\nrequire:\n")
    check_contains(errors, template, "  # __OPTIONAL_PLUGINS__")
    check_not_contains(errors, template, "\n__OPTIONAL_PLUGINS__")
    check_contains(errors, instructions, "the full `  # __OPTIONAL_PLUGINS__` line")
    check_contains(errors, instructions, "If no optional surface is detected")
    check_contains(errors, instructions, "remove the placeholder line entirely")
    check_contains(errors, instructions, "Do not leave `__OPTIONAL_PLUGINS__`")


def check_command_style_skills(errors: list[str]) -> None:
    suggest = "config/claudius/skills/suggest-commit/instructions.md"
    check_contains(errors, suggest, "git diff --cached --stat")
    check_contains(errors, suggest, "git diff --cached")
    check_contains(errors, suggest, "Do not commit unless")
    check_not_contains(errors, suggest, "Please share the output")
    check_not_contains(errors, suggest, "Ready to Analyze")

    organize = "config/claudius/skills/organize-context/instructions.md"
    check_contains(errors, organize, "Target Discovery")
    check_contains(errors, organize, "config/claudius/rules")
    check_contains(errors, organize, "selected rules directory")
    check_contains(errors, organize, "Before changing an existing context document")
    check_contains(errors, organize, "ask the user to confirm")
    check_not_contains(errors, organize, "Scan `/rules/` directory")
    check_not_contains(errors, organize, "All rules in `/rules/`")
    check_not_contains(errors, organize, "Ready to Organize")
    check_not_contains(errors, organize, "Please provide:")


def check_assurance_governance_skills(errors: list[str]) -> None:
    skills = "config/claudius/skills"
    reporting_skills = {
        "adr": [
            "It is not an approval",
            "that copy governs",
            "Leave the status as `Proposed`",
            "Insufficient evidence for a determination",
            "references/verification-route.md",
        ],
        "add-invariant": [
            "return a candidate",
            "that copy governs",
            "Never reuse a retired ID",
            "Do not change an existing specification",
        ],
        "check-tcb": [
            "This skill reports",
            "that copy governs",
            "is not a human review",
            "git merge-base",
            'or "Unconfirmed"',
            "It does not mean that the change is approved",
        ],
    }
    for name, needles in reporting_skills.items():
        instructions = f"{skills}/{name}/instructions.md"
        for needle in needles:
            check_contains_normalized(errors, instructions, needle)
        check_not_contains(errors, f"{skills}/{name}/skill.yaml", "invocation: manual")

    route = f"{skills}/adr/references/verification-route.md"
    check_contains(errors, route, "It qualifies no tool or configuration")
    check_contains(errors, route, "It establishes no Claim")

    setup = f"{skills}/setup-assurance-governance"
    instructions = f"{setup}/instructions.md"
    for needle in [
        "decides no exception",
        "report missing assurance fields",
        "default to `skip`",
        "Do not invent example rows",
        "whether the repository is public",
    ]:
        check_contains_normalized(errors, instructions, needle)
    for asset in [
        "pull_request_assurance.md.template",
        "invariant_proposal.yml.template",
        "adr_proposal.yml.template",
        "claim_reassessment.yml.template",
        "assurance_exception.yml.template",
        "adr-README.md.template",
        "invariants.md.template",
        "CONTRIBUTING-assurance.md.template",
    ]:
        check_contains(errors, instructions, f"assets/{asset}")
        if not (ROOT / setup / "assets" / asset).is_file():
            errors.append(f"{setup}/assets/{asset}: missing asset")

    pull_request = f"{setup}/assets/pull_request_assurance.md.template"
    for needle in ["## Change Class", "Produced by", "Limits of independence"]:
        check_contains(errors, pull_request, needle)
    exception = f"{setup}/assets/assurance_exception.yml.template"
    for needle in ["It grants nothing", "Compensating Measures", "Requested Expiry"]:
        check_contains(errors, exception, needle)
    check_contains(
        errors,
        f"{setup}/assets/claim_reassessment.yml.template",
        "separate recorded",
    )
    check_contains(
        errors,
        "config/claudius/skills/setup-repository-baseline/instructions.md",
        "`setup-assurance-governance`",
    )


def check_assurance_evidence_components(errors: list[str]) -> None:
    setup = "config/claudius/skills/setup-assurance-governance"
    assets = f"{setup}/assets"
    refs = f"{setup}/references"
    components = [
        "protected-inputs",
        "effect-boundaries",
        "assumptions",
        "spec-examples",
        "negative-controls",
        "ci",
    ]
    normalized = {
        f"{setup}/instructions.md": [
            "`base` (always)",
            "It creates no Claim",
            "stays `TODO(user)`",
            "/claim",
            "`decision-record`",
            "Never add entries to `docs/assurance/protected-inputs.sha256`",
            "never regenerate it to make a failing check pass",
            *(f"`{name}`" for name in components),
            *(f"references/{name}.md" for name in components),
        ],
        f"{refs}/protected-inputs.md": [
            "The skill never adds an entry to the manifest",
            "candidate list",
            "A check cannot vouch for itself",
            "What a pass shows and does not show",
            "Never regenerate the manifest",
            "protection against them is procedural",
            "## Mixed-change check",
            "in the manifest at the merge base **or** at the head",
            "the clone is shallow",
            "only protected inputs changed: it passes with a notice",
        ],
        f"{refs}/spec-examples.md": ["no rejected example, or no boundary example"],
        f"{refs}/assumptions.md": ["connections with no classification"],
        f"{refs}/effect-boundaries.md": ["Never mark a row `reviewed`"],
        f"{refs}/negative-controls.md": ["Do not delete the control"],
    }
    exact = {
        f"{setup}/skill.yaml": [f"[components={','.join(components)}]"],
        f"{assets}/protected-inputs/protected-inputs-check.sh.template": [
            "sha256sum",
            "shasum -a 256",
            "nothing was verified.",
            '"#@protected-dir "*)',
            "lists no files, so no identity was checked",
            "is listed in the manifest and is missing",
            "and is not in the manifest",
            "malformed line",
            "leaves the repository",
            "resolves outside the repository",
            "--expect-manifest-sha256",
            "cannot record its own digest",
            "--changed-since | --head)",
            "git rev-parse --is-shallow-repository",
            "git diff --no-ext-diff --name-status -z -M",
            "The two must be reviewed as separate changes",
            "this change touches only protected inputs",
        ],
        f"{assets}/protected-inputs/ci-steps.yml.template": [
            "vars.PROTECTED_INPUTS_CHECK_SHA256",
            "vars.PROTECTED_INPUTS_MANIFEST_SHA256",
            "sha256sum -c -",
            '--expect-manifest-sha256 "$MANIFEST_SHA256"',
            "if: github.event_name == 'pull_request'",
            "${{ github.event.pull_request.base.sha }}",
            "github.event_name == 'merge_group'",
            "${{ github.event.merge_group.base_sha }}",
            '--changed-since "$base" --head "$head"',
        ],
        f"{assets}/protected-inputs/protected-inputs.sha256.template": [
            "Never regenerate it to make a failing check pass.",
        ],
        f"{assets}/protected-inputs/hooks.nix.template": [
            'mkHook "protected-inputs-check"',
        ],
        f"{assets}/negative-controls/negative-controls-check.sh.template": [
            "NEGATIVE_CONTROLS_TIMEOUT",
            "nothing was checked.",
            "lists no controls",
            "ACCEPTED a known-bad input (exit 0)",
            "a timeout is not a rejection",
            "could not run",
            "terminated by a signal",
            "without the expected diagnostic",
            'kill -TERM -- "-$pid"',
        ],
        f"{assets}/negative-controls/pre-push-hooks.yaml.template": [
            "stages: [pre-push]",
        ],
        f"{assets}/negative-controls/negative-controls.txt.template": [
            "<id> | <checker it controls> | <expected diagnostic> | <command>",
        ],
        f"{assets}/effect-boundaries/effect-boundaries.md.template": [
            "## Outbound paths",
            "## Inbound paths",
            "## Production invocation",
            "## Closure",
            "## Configuration correspondence",
            "Completeness decision (who, when, under which authority) | TODO(user)",
        ],
        f"{assets}/assumptions/assumptions.md.template": [
            "`proved`, `tested`, `reviewed`, or `assumed`",
            "| Built artifact | Deployed configuration |",
            "## Unclosed connections and residual trust",
        ],
        f"{assets}/spec-examples/spec-examples.md.template": [
            "### Accepted",
            "### Rejected",
            "### Boundary",
            "## Specification placed in the code or proof",
            "(who, when, under which authority) | TODO(user)",
        ],
        f"{assets}/pull_request_assurance.md.template": [
            "`CLM-NNN` in `docs/claims/`",
            "`docs/assurance/protected-inputs.sha256`",
        ],
    }
    for relative_path, needles in normalized.items():
        for needle in needles:
            check_contains_normalized(errors, relative_path, needle)
    for relative_path, needles in exact.items():
        for needle in needles:
            check_contains(errors, relative_path, needle)
    # Check-only: nothing may write to the manifest, by redirection, tee,
    # in-place edit, or by moving or copying a file onto it (M-12). The
    # behavior test asserts the manifest is unchanged after a run.
    manifest_var = r'"?\$\{?[A-Za-z_]*manifest[A-Za-z_]*\}?"?'
    for pattern in (
        rf"(>>?|>\||\btee\b(\s+-a)?)\s*{manifest_var}",
        rf"\b(sed\s+-i|perl\s+-p?i|truncate|dd)\b[^\n]*{manifest_var}",
        rf"\b(mv|cp|install|ln|rsync)\b[^\n]*\s{manifest_var}\s*(;|&&|\|\||$)",
    ):
        check_not_regex(
            errors,
            f"{assets}/protected-inputs/protected-inputs-check.sh.template",
            pattern,
        )
    ci_steps = f"{assets}/protected-inputs/ci-steps.yml.template"
    check_not_contains(errors, ci_steps, "uses:")
    # The mixed-change step reads only the local clone.
    check_not_contains(errors, ci_steps, "git fetch")
    for path in sorted((ROOT / setup).rglob("*.*")):
        relative_path = str(path.relative_to(ROOT))
        # Records stay generic: projects supply their own clause references.
        check_not_regex(errors, relative_path, r"\b[PVGQ]\d{2}\b")
        if path.name.endswith((".yml.template", ".yaml.template")):
            check_max_line_length(errors, relative_path, 120)


def skill_python(errors: list[str]) -> str | None:
    """Return a Python 3.15 or newer for the skills' check scripts.

    Without one the behavior checks cannot run: that is an error, never a
    skip (M-08).
    """
    if sys.version_info >= (3, 15):
        return sys.executable
    found = shutil.which("python3.15")
    if found is None:
        errors.append(
            "Python 3.15 or newer is required to run the skill check scripts; "
            "run this test with python3.15",
        )
    return found


def check_assurance_record_skills(errors: list[str]) -> None:
    skills = "config/claudius/skills"
    claim = f"{skills}/claim"
    decision = f"{skills}/decision-record"
    template = f"{claim}/assets/claim.md.template"
    readme = f"{decision}/assets/decisions-README.md.template"
    needles = {
        f"{claim}/instructions.md": [
            "never sets or changes a Claim status",
            "never fills a `TODO(user)` field from inference",
            "that copy governs",
            "is a protected input",
            "It does not show that a Claim holds",
            "Leave `Status: Draft`",
            "assets/claim.md.template",
            "assets/claim-record-check.py.template",
            "assets/claims-README.md.template",
            "references/criticality.md",
            "references/statement-audit.md",
            "--require-claims",
            "Python 3.15 or newer",
            "`#@claim-status-function`",
            "records are kept even when Suspended or Withdrawn",
            "A rename that keeps the id is a NOTICE naming both paths",
            "It does not compare row dates with commit dates",
            "that the person named holds the authority",
            "`setup-github-guardrails`",
        ],
        f"{claim}/assets/claim-record-check.py.template": [
            "sys.version_info < (3, 15)",
            '"rev-parse", "--is-shallow-repository"',
            "claim records are kept, also when Suspended or Withdrawn",
            "without a new status-history row",
            "not the claim-status function",
        ],
        f"{decision}/assets/decision-record-check.py.template": [
            "sys.version_info < (3, 15)",
            "is not a listed holder of",
            "the README names no holder of",
        ],
        f"{decision}/instructions.md": [
            "never inferred",
            "A draft is not a decision",
            "that copy governs",
            "is a protected input",
            "It approves nothing",
            "`adr`",
            "assets/decision.md.template",
            "assets/decision-record-check.py.template",
            "assets/decisions-README.md.template",
            "Python 3.15 or newer",
            "exactly (case-sensitive) as a holder",
            "cannot show that the person holds that authority in fact",
            "`setup-github-guardrails`",
        ],
        f"{claim}/references/statement-audit.md": ["cannot find"],
        template: [
            "- Status: Draft",
            "Determination: TODO(user)",
            "| Link | Basis | Evidence |",
        ],
        readme: [
            "## Authority functions",
            "- TODO(user): TODO(user)",
            "#@claim-status-function TODO(user)",
            "someone else can type any name",
        ],
    }
    for relative_path, items in needles.items():
        for needle in items:
            check_contains_normalized(errors, relative_path, needle)
    for skill in (claim, decision):
        check_not_contains(errors, f"{skill}/skill.yaml", "invocation: manual")
        check_max_line_length(errors, f"{skill}/skill.yaml", 120)
        for path in sorted((ROOT / skill).rglob("*.*")):
            # Records stay generic: projects supply their own clause references.
            check_not_regex(errors, str(path.relative_to(ROOT)), r"\b[PVGQ]\d{2}\b")

    # Run both checks: no records fails closed only when records are
    # required; a fresh draft is complete in form but open; a decision
    # check needs the project's own authority functions.
    claim_check = f"{claim}/assets/claim-record-check.py.template"
    decision_check = f"{decision}/assets/decision-record-check.py.template"
    dec = "docs/decisions/DEC-2026-01-02-draft.md"
    claim_draft = read(template).replace("CLM-NNN: <short title>", "CLM-001: Draft")
    decision_draft = read(f"{decision}/assets/decision.md.template").replace(
        "DEC-YYYY-MM-DD-<slug>: <title>",
        "DEC-2026-01-02-draft: Draft",
    )
    decided = decision_draft.replace(
        "- Authority function: TODO(user)",
        "- Authority function: Acceptance",
    ).replace("- Decided by: TODO(user)", "- Decided by: Someone Else")
    steps: list[tuple[dict[str, str], str, list[str], int, str]] = [
        ({}, claim_check, ["--require-claims"], 2, "nothing was checked"),
        ({"docs/claims/CLM-001-draft.md": claim_draft}, claim_check, [], 0, "OPEN"),
        ({}, claim_check, ["CLM-002"], 2, "nothing was checked"),
        (
            {dec: decision_draft, "docs/decisions/README.md": read(readme)},
            decision_check,
            ["--allow-open"],
            2,
            "lists no authority",
        ),
        (
            {"docs/decisions/README.md": "## Authority functions\n\n- Acceptance: x\n"},
            decision_check,
            [],
            1,
            "OPEN",
        ),
        ({}, decision_check, ["--allow-open"], 0, "OPEN"),
        ({dec: decided}, decision_check, ["--allow-open"], 1, "not a listed holder"),
        (
            {
                "docs/decisions/README.md": "## Authority functions\n- A: TODO(user)",
                dec: decided.replace("function: Acceptance", "function: A"),
            },
            decision_check,
            ["--allow-open"],
            1,
            "names no holder",
        ),
    ]
    run_record_steps(errors, steps)


def run_record_steps(
    errors: list[str],
    steps: list[tuple[dict[str, str], str, list[str], int, str]],
) -> None:
    """Run the record checks in order in one scratch repository."""
    python = skill_python(errors)
    if python is None:
        return
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        for files, script, args, want, needle in steps:
            for relative_path, text in files.items():
                (root / relative_path).parent.mkdir(parents=True, exist_ok=True)
                (root / relative_path).write_text(text, encoding="utf-8")
            result = subprocess.run(
                [python, "-B", str(ROOT / script), *args],
                cwd=root,
                capture_output=True,
                text=True,
                check=False,
                env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
            )
            found = needle in result.stdout + result.stderr
            if (result.returncode, found) != (want, True):
                errors.append(f"{script} {args}: exit {result.returncode}, want {want}")


def check_assurance_route_skills(errors: list[str]) -> None:
    skills = "config/claudius/skills"
    qualify = f"{skills}/qualify-toolchain"
    expand = f"{skills}/setup-architecture-template"
    profile = f"{skills}/setup-quality-profile"
    trial = f"{qualify}/assets/trial.md.template"
    expectations = {
        f"{qualify}/instructions.md": [
            "never writes a verdict",
            "that copy governs",
            "is not qualification",
            "never the reproduction by another person",
            "Never reuse a",
            "`decision-record`",
            "references/verification-route.md",
            "Do not copy that checklist here",
            'Do not write "qualified"',
            "assets/qualification-README.md.template",
            "assets/trial.md.template",
            "assets/comparison.md.template",
            "assets/qualification-check.py.template",
        ],
        trial: [
            "| Run by kind |",
            "| Directed by |",
            "| Reviewed by | TODO(user) |",
            "| Limits of independence | TODO(user) |",
            "| Decision record | TODO(user) |",
            "## Trusted boundary",
            "## Exit conditions",
            "## Negative controls",
            "## Earlier failures carried as regression cases",
            "It records no qualification",
        ],
        f"{qualify}/assets/qualification-README.md.template": [
            "is not qualification",
            "## What invalidates a qualification",
        ],
        f"{qualify}/references/gates.md": [
            "`exact-source`",
            "`independent-reproduction`",
            "`release-binding`",
            "`setup-lean-lint`",
            "`setup-kani`",
            "`setup-tlaplus-lint`",
            "`setup-tamarin-lint`",
            "`setup-rust-lint`",
            "None of these is a verdict",
        ],
        f"{expand}/instructions.md": [
            "never search the user's home directory",
            "Do not convert them into",
            "Never overwrite an existing file",
            "components=protected-inputs",
            "Do not merge manifests yourself",
            "assets/template-expand.sh.template",
            "`add-invariant`",
            "`check-tcb`",
            "its own `AGENTS.md`",
        ],
        f"{expand}/assets/template-expand.sh.template": [
            "nothing was copied",
            "is in the source but not in the manifest",
            "it is never overwritten",
            "is not canonical",
            "set -C",
            "shasum -a 256",
        ],
        f"{profile}/references/assured-rust-backend.md": [
            "scaffolding and gates, not an assured system",
            "`setup-architecture-template ",
            "components=protected-inputs,effect-boundaries,assumptions",
            "`setup-rust-lint components=deny,no-std,crate-deps",
            "`setup-lean-lint proof_gate=true",
            "`qualify-toolchain new-trial",
            "`claim new",
            "Never add entries in the same change",
            "Updating a listed file",
            "## Empty Repository",
            "## Hosting Prerequisites",
            "## Hooks Expected Before Step 12",
            "the dependent step fails closed",
            "Leave it open and unmerged",
            "`negative-controls-check` hook and, with",
            "This step creates no\n   workflow",
            "`setup-repository-baseline` again",
            "components=deny,no-std,crate-deps,ci",
            "`setup-kani components=ci`",
        ],
        f"{profile}/instructions.md": ["references/assured-rust-backend.md"],
        f"{profile}/skill.yaml": ["assured-rust-backend"],
    }
    for relative_path, needles in expectations.items():
        for needle in needles:
            check_contains_normalized(errors, relative_path, needle)
    check_not_contains(errors, f"{qualify}/skill.yaml", "invocation: manual")
    # Records stay generic: projects supply their own clause references.
    for path in sorted(
        file for skill in (qualify, expand) for file in (ROOT / skill).rglob("*.*")
    ):
        check_not_regex(errors, str(path.relative_to(ROOT)), r"\b[PVGQ]\d{2}\b")
    check_not_regex(
        errors,
        f"{profile}/references/assured-rust-backend.md",
        r"\b[PVGQ]\d{2}\b",
    )

    # The record check fails closed: a fresh draft has findings (1), and an
    # unknown route means nothing was checked (2).
    with tempfile.TemporaryDirectory(prefix="qualification-check-") as tmp:
        draft_dir = Path(tmp) / "docs/qualification/example"
        draft_dir.mkdir(parents=True)
        draft = read(trial).replace("__ROUTE__", "example")
        (draft_dir / "trial-001.md").write_text(
            draft.replace("__TRIAL__", "001"),
            encoding="utf-8",
        )
        script = ROOT / qualify / "assets/qualification-check.py.template"
        python = skill_python(errors)
        cases = (([], 1), (["missing-route"], 2)) if python else ()
        for args, expected in cases:
            result = subprocess.run(
                [str(python), "-B", str(script), "--root", tmp, *args],
                capture_output=True,
                text=True,
                check=False,
                env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
            )
            if result.returncode != expected:
                errors.append(
                    f"{qualify}: qualification check exited {result.returncode} "
                    f"for {args or 'a draft record'}, expected {expected}",
                )


# Nix build sandboxes provide Bash on PATH but may lack /usr/bin/env.
RELEASE_BINDING_STUB_GH = f"""#!{shutil.which("bash") or "/bin/bash"}
# Stub gh: authenticated; every attestation names $STUB_COMMIT in run/1.
if [ "$1" = auth ]; then exit 0; fi
printf '%s\\trun/1\\trefs/tags/v1\\tsigner\\n' "$STUB_COMMIT"
"""


def release_binding_exit(
    script: Path,
    tmp: Path,
    path: str,
    record: str,
) -> tuple[int, str]:
    """Run the binding check against stub inputs; return exit status, output."""
    (tmp / "record.md").write_text(record, encoding="utf-8")
    result = subprocess.run(
        [
            shutil.which("bash") or "/bin/bash",
            str(script),
            *("--artifact", str(tmp / "artifact.bin")),
            *("--configuration", str(tmp / "release-configuration.txt")),
            *("--repo", "o/r", "--source-ref", "refs/tags/v1"),
            *("--signer-workflow", "o/r/.github/workflows/release.yml"),
            *("--record", str(tmp / "record.md")),
        ],
        env={**os.environ, "PATH": path, "STUB_COMMIT": "a" * 40},
        capture_output=True,
        text=True,
        check=False,
    )
    return result.returncode, result.stdout + result.stderr


def check_assured_rust_pilot_record_fixes(errors: list[str]) -> None:
    """Pilot findings F5, F8-F11, F13, F14, F16, F20 on the record skills."""
    skills = "config/claudius/skills"
    governance = f"{skills}/setup-assurance-governance"
    provenance = f"{skills}/setup-release-provenance"
    qualify = f"{skills}/qualify-toolchain"
    claim = f"{skills}/claim"
    needles = {
        f"{qualify}/assets/trial.md.template": [
            "| Verified configuration digest | TODO",
            "| Verifier bundle digests | TODO",
            "`n/a — <reason>`",
            "`<https://...>`",
        ],
        f"{qualify}/assets/qualification-check.py.template": [
            "AUTOLINK_RE",
            "n/a needs a reason",
            "evidence is required: the row is not n/a",
            "no known-bad control was run",
            'PERSON_COLUMNS = (("Trusted boundary", "Owner"),)',
        ],
        f"{qualify}/references/gates.md": [
            "| `n/a` |",
            "Gate evidence is never `n/a`",
        ],
        f"{claim}/assets/claim.md.template": [
            "- Verified configuration digest: TODO",
        ],
        f"{claim}/assets/claim-record-check.py.template": [
            '"Verified configuration digest",',
            "(the manifest has no entries yet)",
            "the record has {recorded}",
        ],
        f"{governance}/instructions.md": [
            "### 8. Gates that wait for user input",
            "is not evidence: its bounds and preconditions are unstated",
            (
                "an unmerged proposal pull request that only the acceptance"
                " authority merges"
            ),
        ],
        f"{governance}/references/protected-inputs.md": [
            "### The form of a proposal",
            "never merged by the skill or by the person who directed it",
            "### Adding the first entries",
            "### Updating the entries of listed files",
            "applies to the first entries only",
        ],
        f"{governance}/references/negative-controls.md": [
            "Do not wire the pre-push hook while the list is empty",
            "Do not propose the job as a required status check",
        ],
        f"{provenance}/instructions.md": [
            "### 4. Record the verified configuration digest",
            "Never compute it from the release workflow's values",
        ],
        f"{provenance}/references/release-binding.md": [
            "## Binding to the tagged commit",
            "**Re-verify at the release commit.**",
            "never accepts a range of commits",
        ],
    }
    for relative_path, items in needles.items():
        for needle in items:
            check_contains_normalized(errors, relative_path, needle)
    check_not_contains(
        errors,
        f"{claim}/assets/claim-record-check.py.template",
        "has {listed}, record {recorded}",
    )
    check_not_contains(
        errors,
        f"{governance}/assets/invariants.md.template",
        "(decisions/README.md)",
    )


def check_release_provenance_skill(errors: list[str]) -> None:
    skill = "config/claudius/skills/setup-release-provenance"
    workflow = f"{skill}/assets/release.yml.template"
    script = f"{skill}/assets/release-binding-check.sh.template"
    expectations = {
        f"{skill}/instructions.md": [
            "authorizes no release",
            "not qualification of a toolchain and not a Claim",
            "`decision-record`",
            "A release procedure the project already has",
            "they are protected inputs",
            "Do not write a SHA from memory.",
            "Never edit the verified identity",
            "references/release-binding.md",
        ],
        workflow: [
            "permissions: {}",
            "environment: release",
            "persist-credentials: false",
            "subject-checksums: dist/SHA256SUMS",
            "--draft",
            "release-configuration.txt",
        ],
        script: [
            "--deny-self-hosted-runners",
            "--source-digest",
            "--signer-digest",
            "--source-ref",
            "signature.certificate",
            "nothing was checked",
            "release binding NOT established",
            "attested by different runs",
        ],
        f"{skill}/assets/release-binding.md.template": [
            "- Verified source revision: TODO",
            "- Verified configuration digest: TODO",
            "- Release decision record: TODO(user)",
            "It records no release authorization",
        ],
        f"{skill}/references/provenance.md": [
            "Build Level 2",
            "The predicate is written by the workflow run",
            "## What an attestation does not show",
        ],
        f"{skill}/references/release-binding.md": [
            "`decision-record`",
            "## What a pass does not show",
        ],
    }
    for relative_path, needles in expectations.items():
        for needle in needles:
            check_contains_normalized(errors, relative_path, needle)
        check_not_regex(errors, relative_path, r"\b[PVGQ]\d{2}\b")
    check_uses_are_sha_pinned(errors, workflow)
    check_max_line_length(errors, workflow, 120)
    for needle in ("pull_request", "secrets.", "workflow_run"):
        check_not_contains(errors, workflow, needle)
    # Only the release job, which runs no project code, may sign.
    build_job, _, release_job = read(workflow).partition("\n  release:\n")
    if "id-token" in build_job or "id-token: write" not in release_job:
        errors.append(f"{workflow}: id-token: write must be on the release job only")

    # Fail closed, offline: a stub gh stands in for the attestation API.
    with tempfile.TemporaryDirectory(prefix="release-binding-") as temp_dir:
        tmp = Path(temp_dir)
        stub = tmp / "bin"
        stub.mkdir()
        (stub / "gh").write_text(RELEASE_BINDING_STUB_GH, encoding="utf-8")
        (stub / "gh").chmod(0o755)
        (tmp / "artifact.bin").write_text("artifact\n", encoding="utf-8")
        config = "RELEASE_CONFIG_TARGET=x\n"
        (tmp / "release-configuration.txt").write_text(config, encoding="utf-8")
        digest = hashlib.sha256(config.encode()).hexdigest()
        record = (
            "- Source record: CLM-001\n"
            "- Verified source revision: {commit}\n"
            f"- Verified configuration digest: sha256:{digest}\n"
            "- Configuration difference basis: none: identical\n"
        )
        with_stub = f"{stub}{os.pathsep}{os.environ.get('PATH', '')}"
        cases = (
            ("matching attestation", with_stub, "a" * 40, 0, "PASS: binding"),
            ("attested commit differs", with_stub, "b" * 40, 1, "NOT established"),
            ("record not filled in", with_stub, "TODO", 2, "nothing was checked"),
            ("gh missing", str(tmp / "empty"), "a" * 40, 2, "(GitHub CLI) not found"),
        )
        for case in cases:
            check_release_binding_case(errors, script, tmp, record, case)


def check_release_binding_case(
    errors: list[str],
    script: str,
    tmp: Path,
    record: str,
    case: tuple[str, str, str, int, str],
) -> None:
    """Judge one binding-check run by exit status and output (M-12)."""
    name, path, commit, expected, needle = case
    actual, output = release_binding_exit(
        ROOT / script,
        tmp,
        path,
        record.format(commit=commit),
    )
    if actual != expected or needle not in output:
        errors.append(
            f"{script}: {name}: exited {actual}, expected {expected} "
            f"with {needle!r}:\n{output.strip()}",
        )


def check_credential_separation(errors: list[str]) -> None:
    skill = "config/claudius/skills/setup-github-guardrails"
    script = f"{skill}/assets/workflow-credentials-check.py.template"
    template = f"{skill}/assets/credential-contexts.json.template"
    expectations = {
        f"{skill}/instructions.md": [
            "### 7. Separate credentials per execution context",
            "references/credential-contexts.md",
            "assets/workflow-credentials-check.py.template",
            "assets/credential-contexts.json.template",
            "components=protected-inputs",
            "never use a release credential",
            "Exit 2 means nothing was checked",
            "`required_signatures`",
            "not authorship or authority",
        ],
        f"{skill}/references/credential-contexts.md": [
            "**The configuration is a protected input.**",
            "gh api repos/{owner}/{repo}/environments",
            "gh api repos/{owner}/{repo}/actions/secrets",
            "Names only, never values",
            "actions/runners",
            "This session's own credentials.",
            "`required_signatures`",
            "It does not show who wrote the change",
            "Do not wire the gate from this skill.",
            "## What a pass does and does not show",
        ],
        script: [
            "sys.version_info < (3, 15)",
            "mikefarah",
            "object_pairs_hook=unique_keys",
            '"pull_request_target", "workflow_run", "issue_comment"',
            "nothing was checked",
            *(
                f'"{name}"'
                for name in (
                    "RELEASE",
                    "PUBLISH",
                    "DEPLOY",
                    "SIGNING",
                    "NPM_TOKEN",
                    "CARGO_REGISTRY_TOKEN",
                    "PYPI",
                )
            ),
        ],
        "config/claudius/rules/ci-policy-github-actions.md": [
            "### Execution Contexts and Credentials",
            "`id-token: write` is granted only to a job in a release environment",
            "`required_signatures`",
        ],
    }
    for relative_path, needles in expectations.items():
        for needle in needles:
            check_contains_normalized(errors, relative_path, needle)
    check_not_contains(
        errors,
        f"{skill}/instructions.md",
        "`id-token: write` for OIDC-based cloud access",
    )
    for path in sorted((ROOT / skill).rglob("*.*")):
        check_not_regex(errors, str(path.relative_to(ROOT)), r"\b[PVGQ]\d{2}\b")
    config = json.loads(read(template))
    if sorted(config) != sorted(
        [
            "version",
            "release_environments",
            "additional_release_secret_patterns",
            "evidence_steps",
            "acceptance_steps",
        ],
    ):
        errors.append(f"{template}: unexpected keys {sorted(config)}")

    # Fail closed: the unfilled template checks nothing and exits 2, before yq
    # is needed. It must run on Python 3.15, or the version guard's own exit 2
    # would pass this check without running the analysis (C-18).
    nothing_checked = 2
    python = skill_python(errors)
    if python is None:
        return
    with tempfile.TemporaryDirectory(prefix="credentials-check-") as tmp:
        workflows = Path(tmp) / ".github/workflows"
        workflows.mkdir(parents=True)
        (workflows / "ci.yml").write_text("on: push\njobs: {}\n", encoding="utf-8")
        shutil.copy(ROOT / template, Path(tmp) / ".github/credential-contexts.json")
        result = subprocess.run(
            [python, "-B", str(ROOT / script), "--root", tmp],
            capture_output=True,
            text=True,
            check=False,
            env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
        )
        if (
            result.returncode != nothing_checked
            or "nothing was checked" not in result.stderr
        ):
            errors.append(
                f"{script}: exited {result.returncode} on the unfilled template, "
                "expected 2 with 'nothing was checked'",
            )


def check_rust_extraction_skill(errors: list[str]) -> None:
    skill = "config/claudius/skills/setup-rust-extraction"
    gate = f"{skill}/assets/extraction-check.sh.template"
    expectations = {
        f"{skill}/instructions.md": [
            "never installs a",
            "`pre-push` stage, never at `pre-commit`",
            "records no approval, qualifies no tool, and changes no claim",
            "components=protected-inputs",
            "`setup-lean-lint proof_gate=true`",
            "`qualify-toolchain`",
            "It does not show:",
            "Do NOT write or edit generated files by hand",
        ],
        f"{skill}/references/gate.md": [
            "A zero exit of a tool alone is never a pass.",
            "--error-on-warnings",
            "`allow_axiom`",
        ],
        f"{skill}/references/toolchain.md": [
            "charon-pin",
            "RUSTUP_AUTO_INSTALL=0",
            "lake-manifest.json",
        ],
        gate: [
            "--preset=aeneas --error-on-warnings",
            "-- --locked",
            "RUSTUP_AUTO_INSTALL=0",
            'work_dir="$(mktemp -d)"',
            'CARGO_TARGET_DIR="$work_dir/target"',
            "The extraction generated [0-9]* warnings",
            "nothing was regenerated or compared",
            "timed out after",
            "THIS FILE WAS AUTOMATICALLY GENERATED BY AENEAS",
            "is not listed as allow_axiom",
            "sorry placeholder",
            "TODO(user)",
        ],
        f"{skill}/assets/extraction.txt.template": [
            "charon_rev=TODO(user)",
            "require_def=TODO(user)",
        ],
        f"{skill}/assets/pre-push-hooks.yaml.template": ["stages: [pre-push]"],
        f"{skill}/assets/pre-push-hooks.nix.template": ['[ "pre-push" ]'],
    }
    for path, needles in expectations.items():
        for needle in needles:
            check_contains_normalized(errors, path, needle)
    check_not_contains(errors, gate, "eval ")
    check_not_contains(errors, gate, "rustup toolchain install")
    check_max_line_length(errors, f"{skill}/skill.yaml", 120)


def check_added_toolchain_lint_skills(errors: list[str]) -> None:
    skills = "config/claudius/skills"
    expectations = {
        "setup-go-lint": [
            "golangci-lint run",
            "Keep hooks and CI check-only",
            "golangci-lint migrate",
        ],
        "setup-purescript-lint": [
            "purs-tidy check",
            "censors no project warning codes",
        ],
        "setup-tlaplus-lint": [
            "is not a proof for arbitrary sizes",
            "TODO(user)",
            "tla-models.txt",
            "`linter-policy-tlaplus.md`",
        ],
        "setup-tamarin-lint": [
            "--quit-on-warning",
            "symbolic model only",
            "exists-trace",
            "`linter-policy-tamarin.md`",
            "LC_ALL=C.UTF-8",
            "refuses to start Tamarin in any mode without a time limit",
            "mentions an action fact that no rule produces",
            "TAMARIN_ALLOW_UNPRODUCED_ACTIONS",
        ],
        "setup-kani": [
            "kani-harnesses.txt",
            "not concurrency evidence",
            "within the checked bounds",
            "TODO(user)",
        ],
        "setup-rust-lint": [
            "cargo deny --locked check",
            "no-std-check.sh",
            "crate-deps-check.py",
            "does not qualify a toolchain",
            "workspace-lints-check.py",
            "cargo-fmt-check.sh",
            "--all-features --locked -- -D warnings",
            "The only flag the gate adds is `-D warnings`",
        ],
        "setup-lean-lint": [
            "lake build --wfail",
            "sorryAx",
            "## Protected Files",
        ],
    }
    for name, needles in expectations.items():
        instructions = f"{skills}/{name}/instructions.md"
        for needle in needles:
            check_contains_normalized(errors, instructions, needle)
    # The TLA+ and Tamarin rules state the policy their skills implement, and
    # what a pass does not show.
    rule_expectations = {
        "linter-policy-tlaplus.md": [
            "/setup-tlaplus-lint",
            "./scripts/tlaplus-check.sh model",
            "It is a bounded check, not a proof",
            "is not a result about an implementation",
        ],
        "linter-policy-tamarin.md": [
            "/setup-tamarin-lint",
            "./scripts/tamarin-check.sh prove",
            "is a result about the symbolic model",
            "It is not a result about an implementation",
            "It does not show that the lemma states the intended security property",
        ],
    }
    for name, needles in rule_expectations.items():
        for needle in needles:
            check_contains_normalized(errors, f"config/claudius/rules/{name}", needle)
        check_not_contains(errors, f"config/claudius/rules/{name}", "tla-format")
    profile = f"{skills}/setup-quality-profile/instructions.md"
    for name in expectations:
        check_contains(errors, profile, f"`{name}`")


def check_python_lint_placeholders(errors: list[str]) -> None:
    instructions = "config/claudius/skills/setup-python-lint/instructions.md"

    check_contains(errors, instructions, "Use unquoted replacement values")
    check_contains(errors, instructions, "The template already includes TOML quotes")
    check_contains(
        errors,
        instructions,
        "Inspect `pyproject.toml` for Ruff and mypy sections independently",
    )
    check_contains(errors, instructions, "Do not skip")
    check_contains(
        errors,
        instructions,
        "mypy setup just because Ruff is already configured",
    )
    check_contains(errors, instructions, "If `[tool.mypy]` is missing")
    check_not_contains(errors, instructions, 'e.g. `"py312"`')
    check_not_contains(errors, instructions, 'e.g. `"3.12"`')
    check_not_contains(errors, instructions, 'e.g. `"0.17.6"`')
    check_contains_normalized(
        errors,
        instructions,
        "Do NOT use the `pre-commit/mirrors-mypy` hook",
    )
    assets = "config/claudius/skills/setup-python-lint/assets"
    template = f"{assets}/pyproject.ruff.toml.template"
    check_not_contains(errors, template, "ANN101")
    check_not_contains(errors, template, "ANN102")
    check_not_contains(errors, template, '"TCH"')
    check_not_contains(errors, template, "__PACKAGE_NAME__")
    check_not_contains(errors, template, "ignore_missing_imports")
    check_contains(errors, template, 'required-version = "==__RUFF_VERSION__"')
    check_contains(errors, template, "warn_unused_configs = true")
    script = f"{assets}/python-lint-check.sh.template"
    for needle in [
        "uv run --locked",
        "poetry check --lock",
        "ruff check --show-files",
        "ruff check --no-fix",
        "ruff format --check",
        "'^warning: '",
        "Unrecognized option|unused section",
    ]:
        check_contains(errors, script, needle)
    for hooks in ["hooks.nix.template", "pre-commit-hooks.yaml.template"]:
        for gate in ["ruff-check", "ruff-format-check", "mypy-check"]:
            check_contains(
                errors,
                f"{assets}/{hooks}",
                f"./scripts/python-lint-check.sh {gate}",
            )
        check_not_contains(errors, f"{assets}/{hooks}", "ruff-pre-commit")
        check_not_contains(errors, f"{assets}/{hooks}", "mirrors-mypy")


def check_existing_file_merge_policy_details(errors: list[str]) -> None:
    expectations = {
        f"{LOCAL_LOOP}/references/commitlint.md": [
            "If the script already exists",
            "Merge the missing range detection",
        ],
        f"{RAILS_PROJECT}/references/erb.md": [
            "If `.erb_lint.yml` already exists",
            "If only `.erb-lint.yml` exists",
            "If the initializer already exists",
            "ask the user before",
            "Do NOT duplicate",
            "bundle exec erb_lint --config .erb_lint.yml --lint-all",
        ],
        "config/claudius/skills/setup-haskell-lint/instructions.md": [
            "If the script already exists",
            "Merge missing strict-check behavior",
            "`program-options`, not `package *`",
            "`-Werror -fforce-recomp`",
            "| `ormolu-check` | `./scripts/haskell-format-check.sh` |",
        ],
        (
            "config/claudius/skills/setup-haskell-lint/assets/"
            "haskell-strict-check.sh.template"
        ): [
            "cabal build all --enable-tests --enable-benchmarks",
            "--builddir=dist-newstyle/strict-check",
            "stack --work-dir .stack-work-strict build",
            "--test --no-run-tests --bench --no-run-benchmarks",
            "--ghc-options=-Werror --ghc-options=-fforce-recomp",
            "require_warning_set cabal.project",
            "require_warning_set stack.yaml",
        ],
        (
            "config/claudius/skills/setup-haskell-lint/assets/"
            "haskell-format-check.sh.template"
        ): [
            'ormolu --mode check "${files[@]}"',
            "no Haskell source files found",
        ],
        "config/claudius/skills/setup-haskell-lint/assets/cabal.project.template": [
            "program-options",
            "-Wall",
        ],
        "config/claudius/skills/setup-lean-lint/instructions.md": [
            "If the script already exists",
            "Merge missing Lean quality checks",
        ],
        f"{LOCAL_LOOP}/references/secrets.md": [
            "Do NOT add a `--config` flag",
            "ask the user before changing it",
        ],
        "config/claudius/skills/setup-sql-lint/instructions.md": [
            "If `.sqlfluff` already exists",
            "Do not replace the file wholesale",
        ],
        f"{TOFU_PROJECT}/references/tftpl.md": [
            "If the variables file already exists",
            "If the script already exists",
        ],
        f"{JUST}/instructions.md": [
            "or replacing mandatory settings",
            "before adding the mandatory recipe name as a wrapper",
        ],
        f"{RAILS_PROJECT}/references/capybara.md": [
            "If `.rubocop.yml` exists",
            "ask the user before changing it",
            "`Capybara/RSpec/NegationMatcher`",
        ],
        f"{NIX_FLAKE}/references/ci-lint.md": [
            "check whether equivalent commitlint or PR-title",
            "Do NOT duplicate them",
            "replacing or rewriting those steps",
        ],
        f"{RUBY_LINT}/references/sorbet.md": [
            "If `.rubocop.yml` exists",
            "ask the user before changing it",
            "existing plugin order",
        ],
        f"{RUBY_LINT}/references/rubocop.md": [
            "If `.rubocop.yml` already exists",
            "ask the user before changing",
            "Do NOT duplicate plugin",
            "existing plugin order",
        ],
    }
    for relative_path, needles in expectations.items():
        for needle in needles:
            check_contains(errors, relative_path, needle)
    check_not_regex(
        errors,
        f"{RAILS_PROJECT}/references/capybara.md",
        r"(?m)^Capybara/[A-Za-z]+:$",
    )


def check_stack_ci_components(errors: list[str]) -> None:
    """The stack skills' `ci` components and the pilot fixes around them."""
    skills = "config/claudius/skills"
    lean = f"{skills}/setup-lean-lint"
    kani = f"{skills}/setup-kani"
    nix = f"{skills}/setup-nix-flake"
    rust = f"{skills}/setup-rust-lint"
    governance = f"{skills}/setup-assurance-governance"
    workflows = {
        "setup-rust-lint": ("ci-rust.yml", "CI - Rust"),
        "setup-lean-lint": ("ci-lean.yml", "CI - Lean"),
        "setup-kani": ("ci-kani.yml", "CI - Kani"),
        "setup-tlaplus-lint": ("ci-tlaplus.yml", "CI - TLA+"),
        "setup-tamarin-lint": ("ci-tamarin.yml", "CI - Tamarin"),
        "setup-assurance-governance": ("ci-assurance.yml", "CI - Assurance"),
    }
    for name, (file, workflow) in workflows.items():
        asset = f"{skills}/{name}/assets/ci/{file}.template"
        check_contains(errors, asset, f"name: {workflow}\n")
        check_contains(errors, asset, "permissions:\n  contents: read\n")
        check_contains(errors, asset, "persist-credentials: false")
        check_uses_are_sha_pinned(errors, asset)
        check_contains(errors, f"{skills}/{name}/skill.yaml", "ci]")
        # Only the `ci` component creates the workflow; nothing forbids it.
        for path in sorted((ROOT / skills / name).rglob("*.md")):
            check_not_contains(
                errors,
                str(path.relative_to(ROOT)),
                "invent a workflow file",
            )
    check_contains_normalized(
        errors,
        f"{nix}/references/ci-lint.md",
        "Report expected hooks that are missing",
    )
    for needle in ("python315", "rust-overlay", "Python older than 3.15"):
        check_contains_normalized(errors, f"{nix}/instructions.md", needle)
    check_contains(errors, f"{rust}/references/base.md", "fromRustupToolchainFile")
    # The lint driver is the user's explicit answer, not a default.
    check_contains_normalized(
        errors,
        f"{lean}/instructions.md",
        "reports no lint driver. Which lint surface should",
    )
    check_contains_normalized(
        errors,
        f"{lean}/instructions.md",
        "do NOT set `builtinLint` or a `lintDriver` before the user answers",
    )
    # Lifting the user-namespace restriction weakens isolation: user decision.
    validation = f"{lean}/references/independent-validation.md"
    for needle in (
        "kernel.apparmor_restrict_unprivileged_userns=0",
        "This weakens the isolation of the runner",
        "Do NOT add it silently",
    ):
        check_contains_normalized(errors, validation, needle)
    check_contains(errors, f"{lean}/references/proof-gate.md", 'thmInfo = "thmInfo"')
    # Kani: records are checked at the manifest stage; the bundle digest is
    # printed for the trial record.
    script = f"{kani}/assets/kani-check.sh.template"
    check_contains(errors, script, "is ignored by git and would not be committed")
    check_contains(errors, script, "kani-check: Kani bundle ${bundle} sha256 ${digest}")
    check_contains_normalized(errors, f"{kani}/instructions.md", "Kani bundle")
    # Step templates are indented for the `steps:` list of a job.
    for asset in (
        f"{governance}/assets/negative-controls/ci-steps.yml.template",
        f"{governance}/assets/protected-inputs/ci-steps.yml.template",
        f"{rust}/assets/base/ci-steps.yml.template",
        f"{skills}/setup-rust-extraction/assets/ci-steps.yml.template",
        f"{skills}/setup-haskell-lint/assets/ci-steps.yml.template",
        f"{skills}/setup-python-lint/assets/ci-steps.yml.template",
        f"{skills}/setup-c-lint/assets/ci-steps.yml.template",
    ):
        check_not_regex(errors, asset, r"(?m)^- name:")
        check_contains(errors, asset, "      - name: ")


def check_repilot_fixes(errors: list[str]) -> None:
    """Second pilot findings N1-N24 that are checked by content."""
    skills = "config/claudius/skills"
    governance = f"{skills}/setup-assurance-governance/references"
    provenance = f"{skills}/setup-release-provenance"
    guardrails = f"{skills}/setup-github-guardrails/instructions.md"
    profile = f"{skills}/setup-quality-profile/references/assured-rust-backend.md"
    # N1: the security contact stands on its own line, so the TODO(user)
    # marker that replaces it stays within 80 columns.
    security = read(f"{skills}/setup-repository-baseline/assets/SECURITY.md.template")
    marker = "TODO(user): name a non-public reporting contact"
    errors.extend(
        f"SECURITY.md.template: line exceeds 80 chars with the TODO marker: {line}"
        for line in security.replace("__SECURITY_CONTACT__", marker).splitlines()
        if len(line) > 80  # noqa: PLR2004 - markdownlint's default
    )
    # N2/N3/N4/F10: one sequence for the gates that fail while empty.
    check_contains(errors, profile, "This step creates no\n   workflow")
    check_not_contains(errors, profile, "negative-controls,ci`")
    inputs = f"{governance}/protected-inputs.md"
    check_not_contains(errors, inputs, "may also wire the local hook")
    check_contains(errors, inputs, "3. **The wiring.**")
    controls = f"{governance}/negative-controls.md"
    check_not_contains(errors, controls, "may be added before")
    check_contains(errors, f"{governance}/ci.md", "create no workflow")
    # N7: hooks run Python scripts with the Nix Python, not PATH python3.
    for hook in (
        "setup-rust-lint/assets/base/hooks.nix.template",
        "setup-rust-lint/assets/crate-deps/pre-push-hooks.nix.template",
        "setup-sql-lint/assets/hooks.nix.template",
    ):
        text = read(f"{skills}/{hook}")
        if re.search(r'"\./scripts/[\w-]+\.py"', text):
            errors.append(f"{hook}: a Python hook runs without the Nix interpreter")
        interpreter = "${pkgs.python315}/bin/python3 ./scripts/"
        check_contains(errors, f"{skills}/{hook}", interpreter)
    # N8: FlakeHub Cache is off wherever magic-nix-cache runs.
    for path in sorted((ROOT / skills).rglob("*.yml.template")):
        text = path.read_text(encoding="utf-8")
        if text.count("magic-nix-cache-action@") != text.count("use-flakehub: false"):
            errors.append(f"{path}: magic-nix-cache without use-flakehub: false")
    # N11: see check_commitlint_skill. N12: the lint runner is pinned.
    lint = f"{skills}/setup-nix-flake/assets/ci-lint/lint.yml.template"
    check_contains(errors, lint, "runs-on: ubuntu-24.04")
    check_not_contains(errors, lint, "ubuntu-latest")
    # N13: release provenance comes before the trials it binds.
    check_contains(errors, profile, "13. `setup-release-provenance`")
    check_contains(errors, profile, "14. Start the records")
    # N14/N20/N21: hosted settings the release workflow relies on.
    for needle in (
        "### 11. Propose the release environment and tag ruleset",
        "can_admins_bypass",
        "prevent_self_review",
        "deployment-branch-policies",
        '"target": "tag"',
        "sha_pinning_required",
        "`pkgs.yq-go`",
    ):
        check_contains(errors, guardrails, needle)
    check_contains(errors, profile, "`pkgs.yq-go`")
    # N17/N18/N19: binding wording, the two paths, wrapped fields.
    binding = f"{provenance}/references/release-binding.md"
    check_contains(errors, binding, "1. **A recorded basis for each difference.**")
    check_contains(
        errors,
        binding,
        "2. **Evidence produced under the release configuration.**",
    )
    check_contains(errors, binding, "Which configuration a binding records")
    template = f"{provenance}/assets/release-binding.md.template"
    check_contains(errors, template, "- Configuration difference basis: TODO(user)")
    check_not_contains(errors, template, "record it first")
    check_contains(
        errors,
        f"{skills}/setup-local-quality-loop/references/file-hygiene.md",
        "`MD013: { tables: false, code_blocks: false }`",
    )
    # N22: the digest recipe braces and quotes the revision.
    check_contains(
        errors,
        f"{governance}/protected-inputs.md",
        'git show "${sha}:docs/assurance/protected-inputs.sha256"',
    )
    check_not_contains(errors, f"{skills}/check-tcb/instructions.md", '"$head:<path>"')
    # N24: the workflow copies the build output under the artifact name.
    check_contains(
        errors,
        f"{provenance}/assets/release.yml.template",
        'cp -- "$BUILT_PATH" "dist/__ARTIFACT_NAME__"',
    )


def main() -> int:
    errors: list[str] = []

    check_ci_skill(errors)
    check_tofu_skill(errors)
    check_commitlint_skill(errors)
    check_tftpl_lint_skill(errors)
    check_biome_skill(errors)
    check_lean_lint_skill(errors)
    check_profile_policy(errors)
    check_pandacss_skill(errors)
    check_file_hygiene_skill(errors)
    check_rubocop_skill(errors)
    check_rails_ci_skill(errors)
    check_rails_project_skill(errors)
    check_replaced_rails_skills(errors)
    check_typescript_quality_skill(errors)
    check_replaced_typescript_quality_skills(errors)
    check_rails_testing_skill(errors)
    check_repository_baseline_skill(errors)
    check_i18n_lint_skill(errors)
    check_stylelint_skill(errors)
    check_rails_db_safety_skill(errors)
    check_tofu_project_skill(errors)
    check_replaced_tofu_skills(errors)
    check_iac_structure_skill(errors)
    check_replaced_iac_structure_skills(errors)
    check_local_quality_loop_skill(errors)
    check_replaced_local_quality_loop_skills(errors)
    check_nix_flake_skill(errors)
    check_replaced_nix_flake_skills(errors)
    check_c_lint_skill(errors)
    check_sql_lint_skill(errors)
    check_just_skill(errors)
    check_replaced_just_skills(errors)
    check_just_lint_skill(errors)
    check_google_workspace_iac_skill(errors)
    check_multicloud_iac_structure_skill(errors)
    check_typed_eslint_profile_selection(errors)
    check_rule_index(errors)
    check_skill_catalog_inventory(errors)
    check_setup_skill_safety_policy(errors)
    check_rendered_skills_all_agents(errors)
    check_git_hooks_skill(errors)
    check_ruby_lint_skill(errors)
    check_command_style_skills(errors)
    check_assurance_governance_skills(errors)
    check_assurance_evidence_components(errors)
    check_assurance_record_skills(errors)
    check_assurance_route_skills(errors)
    check_credential_separation(errors)
    check_release_provenance_skill(errors)
    check_assured_rust_pilot_record_fixes(errors)
    check_rust_extraction_skill(errors)
    check_added_toolchain_lint_skills(errors)
    check_python_lint_placeholders(errors)
    check_existing_file_merge_policy_details(errors)
    check_source_spec_baselining_json(errors)
    check_shell_template_formatting(errors)
    check_stack_ci_components(errors)
    check_repilot_fixes(errors)

    if errors:
        print("Claudius skill guardrail checks failed:", file=sys.stderr)
        for error in errors:
            print(f"- {error}", file=sys.stderr)
        return 1
    print("Claudius skill guardrail checks passed.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

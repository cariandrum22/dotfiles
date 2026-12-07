#!/usr/bin/env python3
"""Regression checks for Claudius skill guardrail invariants."""
# ruff: noqa: PLR0915, S404

from __future__ import annotations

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
    "erb": ["erb-lint.yml.template", "better_html.rb.template"],
    "i18n": ["i18n-tasks.yml.template"],
    "capybara": [],
    "sorbet": [],
    "security": [],
    "db-safety": ["strong_migrations.rb.template"],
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
TS_QUALITY = "config/claudius/skills/setup-typescript-quality"
TS_QUALITY_COMPONENTS = {
    "eslint": [],
    "typecheck": ["hooks.nix.template", "pre-commit-hooks.yaml.template"],
    "biome": [
        "biome.json.template",
        "hooks.nix.template",
        "pre-commit-hooks.yaml.template",
    ],
    "stylelint": ["stylelintrc.yml.template"],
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
    "lint": ["hooks.nix.template"],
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
    "file-hygiene": ["hooks.nix.template"],
    "secrets": ["hooks.nix.template"],
    "commitlint": [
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
    "lint": ["hooks.nix.template", "pre-commit-hooks.yaml.template"],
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


def check_uses_are_sha_pinned(errors: list[str], relative_path: str) -> None:
    action_refs = re.findall(
        r"^\s*uses:\s*([^\s#]+)",
        read(relative_path),
        flags=re.MULTILINE,
    )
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

    ci_instructions = f"{NIX_FLAKE}/references/ci-lint.md"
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
    check_contains(errors, tofu_hook, "pass_filenames = false")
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

    formatter = f"{NIX_FLAKE}/assets/lint/formatter.nix.template"
    check_contains(errors, formatter, 'git ls-files -- "$@"')
    check_not_contains(errors, formatter, 'exec ${pkgs.nixfmt}/bin/nixfmt "$@"')


def check_commitlint_skill(errors: list[str]) -> None:
    template = f"{LOCAL_LOOP}/assets/commitlint/ci-steps.yml.template"
    instructions = f"{LOCAL_LOOP}/references/commitlint.md"
    pre_push = f"{LOCAL_LOOP}/assets/commitlint/commitlint-pre-push.sh.template"

    check_contains(errors, template, "BEFORE_SHA: ${{ github.event.before }}")
    check_contains(
        errors,
        template,
        "DEFAULT_BRANCH: ${{ github.event.repository.default_branch }}",
    )
    check_contains(errors, template, "BASE_REF: ${{ github.base_ref }}")
    check_contains(errors, template, "PR_TITLE: ${{ github.event.pull_request.title }}")
    check_contains(errors, template, 'printf \'%s\\n\' "$PR_TITLE"')
    check_contains(errors, template, "git rev-parse --is-shallow-repository")
    check_contains(errors, template, "git fetch --no-tags --prune --unshallow origin")
    check_contains(errors, template, 'git cat-file -e "$BEFORE_SHA^{commit}"')
    check_contains(
        errors,
        template,
        'git log -1 --format=%B "$PUSH_SHA" > "$tmp_msg"',
    )
    check_contains(
        errors,
        template,
        '"+refs/heads/${DEFAULT_BRANCH}:refs/remotes/origin/${DEFAULT_BRANCH}"',
    )
    check_contains(
        errors,
        template,
        '"+refs/heads/${BASE_REF}:refs/remotes/origin/${BASE_REF}"',
    )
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
    check_contains(errors, pre_push, 'remote_name="${1:-origin}"')
    check_contains(errors, pre_push, '"refs/remotes/${remote_name}/HEAD"')
    check_contains(errors, pre_push, '"refs/remotes/${remote_name}/main"')
    check_contains(errors, pre_push, '"refs/remotes/${remote_name}/master"')
    check_not_contains(errors, pre_push, "refs/remotes/origin/HEAD")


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
    check_contains(errors, instructions, "discard rendered template stdout")
    check_contains(errors, instructions, "Do NOT print")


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

    check_contains(errors, script, "lake build")
    check_contains(errors, script, "lake lint")
    check_contains(errors, script, "set +e")
    check_contains(errors, script, "lint_status=$?")
    check_contains(errors, script, "no lint driver configured")
    check_contains(errors, script, "LEAN_LINT_REQUIRE_DRIVER")
    check_not_contains(errors, script, "lake lint --clippy")
    check_not_contains(errors, script, "lake lint --lint-all")
    check_not_contains(errors, script, "LEAN_LINT_SCOPE")

    check_contains(errors, instructions, "Lake does not provide a universal")
    check_contains(errors, instructions, "`--clippy` or `--lint-all`")
    check_contains(errors, instructions, "`LEAN_LINT_REQUIRE_DRIVER=1`")
    check_contains(errors, skill, "Lake lint-driver checks")
    check_contains(
        errors,
        profile,
        "`lake lint` when a project lint driver is configured",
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
        "`/setup-local-quality-loop components=git-hooks`",
    )
    check_contains(errors, template, "set positional-arguments")
    check_contains(errors, template, "set export")
    check_contains(errors, template, "{{ project_name }}")
    check_not_contains(errors, template, "set positional-arguments := true")
    check_not_contains(errors, template, "set export := true")
    check_not_contains(errors, template, "{{project_name}}")
    check_contains(errors, instructions, "just --fmt --check --unstable")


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

    guardrails = "config/claudius/skills/setup-github-guardrails/instructions.md"
    check_contains(errors, guardrails, "full commit SHA")
    check_contains(
        errors,
        guardrails,
        "git ls-remote https://github.com/<owner>/<repo>.git 'refs/tags/<tag>^{}'",
    )
    check_contains(errors, guardrails, "If the peeled ref is absent")

    local_loop = f"{LOCAL_LOOP}/instructions.md"
    check_contains(errors, local_loop, "CI does not skip local hooks by default")

    tofu_project = f"{TOFU_PROJECT}/instructions.md"
    check_contains(errors, tofu_project, "`/setup-github-guardrails tofu-infra`")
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
    check_contains(errors, precommit_hook, "package\\.json")


def check_file_hygiene_skill(errors: list[str]) -> None:
    hooks = f"{LOCAL_LOOP}/assets/file-hygiene/hooks.nix.template"
    instructions = f"{LOCAL_LOOP}/references/file-hygiene.md"

    check_contains(errors, hooks, "final-newline-check")
    check_contains(errors, hooks, "trailing-whitespace-check")
    check_contains(errors, hooks, "git ls-files -z")
    check_contains(errors, hooks, "grep -Iq")
    check_contains(errors, hooks, "last_byte=")
    check_contains(errors, hooks, "[[:blank:]]$")
    check_contains(errors, hooks, "builtins.pathExists ./.editorconfig")
    check_contains(errors, hooks, 'args = [ "--fix=no" ];')
    check_not_contains(errors, hooks, "editorconfig-checker.enable = true")
    check_not_contains(errors, hooks, "end-of-file-fixer.enable = true")
    check_not_contains(errors, hooks, "trim-trailing-whitespace.enable = true")
    check_not_contains(errors, hooks, "mixed-line-endings.enable = true")
    check_contains(errors, hooks, "builtins.pathExists ./.markdownlint.json")
    check_contains(
        errors,
        hooks,
        "builtins.fromJSON (builtins.readFile ./.markdownlint.json)",
    )
    check_not_contains(
        errors,
        hooks,
        (
            "settings.configuration = builtins.fromJSON "
            "(builtins.readFile ./.markdownlint.json);"
        ),
    )
    check_contains(errors, hooks, "builtins.pathExists ./.typos.toml")
    check_contains(errors, hooks, '{ configPath = ".typos.toml"; }')
    check_contains(errors, hooks, "{ config = { }; }")
    check_not_contains(errors, hooks, 'settings.configPath = ".typos.toml";')
    check_contains(errors, instructions, "defaults are used when missing")
    check_contains(
        errors,
        instructions,
        "editorconfig-checker is disabled when missing",
    )
    check_contains(errors, instructions, "configPath` only when the file exists")
    check_contains(errors, instructions, "tracked non-empty text files")
    check_contains(errors, instructions, "Keep file hygiene hooks check-only")
    check_contains(errors, instructions, "explicitly accepts auto-fix behavior")
    check_contains(errors, instructions, "configured with `--fix=no`")


def check_rubocop_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/rubocop/rubocop.yml.template"
    instructions = f"{RAILS_PROJECT}/references/rubocop.md"

    if "__RUBY_VERSION__" in read(template):
        check_contains(errors, instructions, "__RUBY_VERSION__")
        check_contains(errors, instructions, ".ruby-version")
        check_contains(errors, instructions, ".tool-versions")
        check_contains(errors, instructions, "mise.toml")
        check_contains(errors, instructions, "Gemfile")
        check_contains(errors, instructions, "Do not leave the `__RUBY_VERSION__`")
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
    check_contains(errors, template, "name: Test")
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
    check_contains(errors, instructions, "/setup-repository-baseline")
    check_contains(errors, instructions, "/setup-local-quality-loop")
    check_contains(errors, instructions, "/setup-github-guardrails")


def check_replaced_rails_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, RAILS_PROJECT, REPLACED_RAILS_SKILLS)


def check_typescript_quality_skill(errors: list[str]) -> None:
    instructions = f"{TS_QUALITY}/instructions.md"
    skill = f"{TS_QUALITY}/skill.yaml"
    eslint = f"{TS_QUALITY}/references/eslint.md"

    check_component_skill(errors, TS_QUALITY, TS_QUALITY_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, instructions, "`pandacss` must run last")
    check_contains(errors, instructions, "`eslint` runs first")
    check_contains(errors, instructions, "### 2. Check overlaps and conflicts")
    check_contains(errors, instructions, "do not set up both for one surface")
    check_contains(errors, instructions, "Do NOT remove anything")
    check_contains(
        errors,
        instructions,
        "`/setup-local-quality-loop components=git-hooks`",
    )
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
    check_contains(errors, instructions, "If `.github/workflows/ci.yml` exists")
    check_contains(errors, instructions, "ask the user before")
    check_contains(errors, instructions, "Do NOT duplicate")
    check_contains(errors, instructions, "i18n-tasks missing")
    check_contains_normalized(errors, instructions, "Preserve the existing workflow")


def check_stylelint_skill(errors: list[str]) -> None:
    instructions = f"{TS_QUALITY}/references/stylelint.md"
    template = f"{TS_QUALITY}/assets/stylelint/stylelintrc.yml.template"

    check_contains(errors, instructions, "Do not switch package managers")
    check_contains(errors, instructions, "npm run lint:css")
    check_contains(errors, instructions, "pnpm lint:css")
    check_contains(errors, instructions, "yarn lint:css")
    check_contains(errors, instructions, "bun run lint:css")
    check_contains(errors, instructions, "If a Stylelint config already exists")
    check_contains(errors, instructions, "Do not overwrite existing scripts")
    check_contains(errors, instructions, "If `.github/workflows/ci.yml` exists")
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


def check_rails_db_safety_skill(errors: list[str]) -> None:
    template = f"{RAILS_PROJECT}/assets/db-safety/strong_migrations.rb.template"
    instructions = f"{RAILS_PROJECT}/references/db-safety.md"

    if "__PG_VERSION__" in read(template):
        check_contains(errors, instructions, "__PG_VERSION__")
        check_contains(errors, instructions, "PostgreSQL major version")
        check_contains(errors, instructions, "config/database.yml")
        check_contains(errors, instructions, "Docker Compose")
        check_contains(errors, instructions, "Do not leave the `__PG_VERSION__`")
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
    check_contains(errors, skill, "engine=tofu vars_file=tftpl.vars.json")
    check_contains(errors, instructions, "never a\ncomponent list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "`lint`, `security`: propose these by default")
    check_contains(
        errors,
        instructions,
        "`/setup-local-quality-loop components=git-hooks`",
    )
    check_contains(
        errors,
        instructions,
        "must run before `/setup-nix-flake components=ci-lint`",
    )
    check_contains(errors, tftpl, "other than `components=...`")
    check_contains(errors, local_loop, "`/setup-tofu-project components=lint`")
    check_contains(errors, local_loop, "`/setup-tofu-project components=security`")
    after_completion = content.split("## After Completion", 1)[1]
    required = after_completion.split("Also mention these optional", 1)[0]

    check_contains(errors, instructions, "required config files")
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
    check_contains(errors, instructions, "/setup-tofu-project")
    check_contains(errors, multicloud, "without the\n`components=...` token")


def check_replaced_iac_structure_skills(errors: list[str]) -> None:
    check_replaced_skills(errors, IAC_STRUCTURE, REPLACED_IAC_STRUCTURE_SKILLS)


def check_local_quality_loop_skill(errors: list[str]) -> None:
    instructions = f"{LOCAL_LOOP}/instructions.md"
    skill = f"{LOCAL_LOOP}/skill.yaml"
    commitlint = f"{LOCAL_LOOP}/references/commitlint.md"

    check_component_skill(errors, LOCAL_LOOP, LOCAL_LOOP_COMPONENTS)
    check_contains(errors, skill, "allow-implicit-invocation: false")
    check_contains(errors, skill, "[rails-monorepo|tofu-infra|polyglot-oss]")
    check_contains(errors, skill, "comma-separated commitlint scopes")
    check_contains(errors, instructions, "never a\ncomponent list")
    check_contains(errors, instructions, "component-only run")
    check_contains(errors, instructions, "profile run")
    check_contains(errors, instructions, "`git-hooks` runs first")
    check_contains(errors, instructions, "do not ask which ones to set up")
    check_contains(errors, instructions, "`/setup-nix-flake components=lint`")
    check_contains(errors, instructions, "`/setup-nix-flake components=ci-lint`")
    check_contains(errors, instructions, "expects a Nix-flake project")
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
        "`/setup-local-quality-loop components=git-hooks`",
    )
    check_contains(errors, ci_lint, "`assets/commitlint/ci-steps.yml.template`")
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
    instructions = "config/claudius/skills/setup-c-lint/instructions.md"
    hooks = "config/claudius/skills/setup-c-lint/assets/hooks.nix.template"
    precommit = (
        "config/claudius/skills/setup-c-lint/assets/"
        "pre-commit-hooks.yaml.template"
    )
    script = (
        "config/claudius/skills/setup-c-lint/assets/"
        "clang-tidy-check.sh.template"
    )

    check_contains(errors, hooks, 'files = "\\\\.(c|cc|cpp|cxx|h|hh|hpp|hxx)$";')
    check_contains(errors, hooks, "pass_filenames = true")
    check_contains(errors, precommit, "\\.(c|cc|cpp|cxx|h|hh|hpp|hxx)$")
    check_contains(errors, script, "git ls-files '*.c' '*.cc' '*.cpp' '*.cxx'")
    check_contains(errors, script, 'exec clang-tidy -p "${build_dir}" "${files[@]}"')
    check_not_contains(errors, script, "No input files provided to clang-tidy.")
    check_contains(errors, instructions, "If `.clang-format` already exists")
    check_contains(errors, instructions, "If `.clang-tidy` already exists")
    check_contains(errors, instructions, "If the script already exists")


def check_just_lint_skill(errors: list[str]) -> None:
    instructions = f"{JUST}/references/lint.md"
    hooks = f"{JUST}/assets/lint/hooks.nix.template"

    check_contains(errors, hooks, 'mkHook "just-evaluate" "just --evaluate"')
    check_not_contains(errors, hooks, "just --evaluate --justfile")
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
    ]:
        check_contains(errors, instructions, needle)


def check_multicloud_iac_structure_skill(errors: list[str]) -> None:
    instructions = f"{IAC_STRUCTURE}/references/multicloud.md"

    check_contains(
        errors,
        instructions,
        "Determine the target clouds from `$ARGUMENTS`",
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
        "/setup-typescript-quality components=eslint profile=polyglot-oss",
    )
    check_contains(errors, main_instructions, "never a component list")
    check_contains(
        errors,
        quality_profile,
        "/setup-typescript-quality components=eslint profile=polyglot-oss",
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


def check_shell_template_formatting(errors: list[str]) -> None:
    shfmt = shutil.which("shfmt")
    if shfmt is None:
        errors.append("shfmt is required to validate shell skill templates")
        return

    skills_dir = ROOT / "config/claudius/skills"
    shell_templates = sorted(
        str(path.relative_to(ROOT))
        for pattern in ("*/assets/*.sh.template", "*/assets/*/*.sh.template")
        for path in skills_dir.glob(pattern)
    )
    if not shell_templates:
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


def check_codex_rendered_setup_skill_policy(errors: list[str]) -> None:
    claudius = os.environ.get("CLAUDIUS_BIN", "claudius")
    with tempfile.TemporaryDirectory(prefix="claudius-codex-render-") as temp_dir:
        env = os.environ.copy()
        env["XDG_CONFIG_HOME"] = str(ROOT / "config")
        result = subprocess.run(
            [
                claudius,
                "skills",
                "render",
                "--agent",
                "codex",
                "--output",
                temp_dir,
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
                "codex skill render failed: "
                f"{result.stderr.strip() or result.stdout.strip()}",
            )
            return

        for skill_dir in sorted((ROOT / "config/claudius/skills").glob("setup-*")):
            relative_policy_path = Path(skill_dir.name) / "agents/openai.yaml"
            policy_path = Path(temp_dir) / relative_policy_path
            if not policy_path.exists():
                errors.append(
                    (
                        "codex render: missing "
                        f"{relative_policy_path} for manual setup skill"
                    ),
                )
                continue
            policy = policy_path.read_text(encoding="utf-8")
            if "allow_implicit_invocation: false" not in policy:
                errors.append(
                    (
                        "codex render: "
                        f"{relative_policy_path} must disable implicit invocation"
                    ),
                )


def check_git_hooks_skill(errors: list[str]) -> None:
    instructions = f"{LOCAL_LOOP}/references/git-hooks.md"

    check_contains_normalized(errors, instructions, "report the proposed rename")
    check_contains_normalized(errors, instructions, "ask the user before changing it")
    check_contains(errors, instructions, "update all references consistently")


def check_ruby_lint_skill(errors: list[str]) -> None:
    template = "config/claudius/skills/setup-ruby-lint/assets/rubocop.yml.template"
    instructions = "config/claudius/skills/setup-ruby-lint/instructions.md"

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
        "/setup-assurance-governance",
    )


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
        ],
        "setup-tamarin-lint": [
            "--quit-on-warning",
            "symbolic model only",
            "exists-trace",
        ],
        "setup-kani": [
            "kani-harnesses.txt",
            "not concurrency evidence",
            "within the checked bounds",
            "TODO(user)",
        ],
        "setup-rust-lint": [
            "cargo deny check",
            "no-std-check.sh",
            "crate-deps-check.py",
            "does not qualify a toolchain",
        ],
        "setup-lean-lint": [
            "lake build --wfail",
            "Lean.collectAxioms",
            "sorryAx",
            "## Protected Files",
        ],
    }
    for name, needles in expectations.items():
        instructions = f"{skills}/{name}/instructions.md"
        for needle in needles:
            check_contains_normalized(errors, instructions, needle)
    profile = f"{skills}/setup-quality-profile/instructions.md"
    for name in expectations:
        check_contains(errors, profile, f"/{name}")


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
    check_not_contains(errors, instructions, 'e.g. `"myapp"`')
    template = (
        "config/claudius/skills/setup-python-lint/assets/"
        "pyproject.ruff.toml.template"
    )
    check_not_contains(errors, template, "ANN101")
    check_not_contains(errors, template, "ANN102")


def check_existing_file_merge_policy_details(errors: list[str]) -> None:
    expectations = {
        f"{LOCAL_LOOP}/references/commitlint.md": [
            "If the script already exists",
            "Merge the missing merge-base behavior",
        ],
        f"{RAILS_PROJECT}/references/erb.md": [
            "If `.erb-lint.yml` already exists",
            "If the initializer already exists",
            "If `.github/workflows/ci.yml` exists",
            "ask the user before",
            "Do NOT duplicate",
            "Preserve the existing workflow",
        ],
        "config/claudius/skills/setup-haskell-lint/instructions.md": [
            "If the script already exists",
            "Merge missing strict-check behavior",
        ],
        "config/claudius/skills/setup-lean-lint/instructions.md": [
            "If the script already exists",
            "Merge missing Lean quality checks",
        ],
        f"{LOCAL_LOOP}/references/secrets.md": [
            "include exactly one `--config .gitleaks.toml`",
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
            "preserve the current values",
        ],
        f"{NIX_FLAKE}/references/ci-lint.md": [
            "check whether equivalent commitlint or PR-title",
            "Do NOT duplicate them",
            "replacing or rewriting those steps",
        ],
        f"{RAILS_PROJECT}/references/sorbet.md": [
            "If `.rubocop.yml` exists",
            "ask the user before changing it",
            "existing plugin order",
        ],
        "config/claudius/skills/setup-ruby-lint/instructions.md": [
            "If `.rubocop.yml` already exists",
            "ask the user before changing",
            "Do NOT duplicate plugin",
            "existing plugin order",
        ],
    }
    for relative_path, needles in expectations.items():
        for needle in needles:
            check_contains(errors, relative_path, needle)
    check_contains_normalized(
        errors,
        f"{RAILS_PROJECT}/references/capybara.md",
        "Do not append duplicate rule blocks",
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
    check_just_skill(errors)
    check_replaced_just_skills(errors)
    check_just_lint_skill(errors)
    check_google_workspace_iac_skill(errors)
    check_multicloud_iac_structure_skill(errors)
    check_typed_eslint_profile_selection(errors)
    check_skill_catalog_inventory(errors)
    check_setup_skill_safety_policy(errors)
    check_codex_rendered_setup_skill_policy(errors)
    check_git_hooks_skill(errors)
    check_ruby_lint_skill(errors)
    check_command_style_skills(errors)
    check_assurance_governance_skills(errors)
    check_added_toolchain_lint_skills(errors)
    check_python_lint_placeholders(errors)
    check_existing_file_merge_policy_details(errors)
    check_shell_template_formatting(errors)

    if errors:
        print("Claudius skill guardrail checks failed:", file=sys.stderr)
        for error in errors:
            print(f"- {error}", file=sys.stderr)
        return 1
    print("Claudius skill guardrail checks passed.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

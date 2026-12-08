#!/usr/bin/env python3
"""Static checks of the stack workflow templates of the `ci` components.

Each stack skill's `ci` component creates one workflow from
``assets/ci/<file>.yml.template``. The templates are parsed with yq (after
their placeholders are replaced by neutral values) and checked against the
Job Naming table of the assured-rust-backend profile:

- the workflow and job names are exactly the profile's, in both directions
- the workflow grants `contents: read` and nothing else; no job widens it
- every job has its own runner and a timeout longer than the time limits of
  the scripts it runs, so that the script, not the runner, reports a timeout
- every checkout drops its credentials, and every `uses:` is pinned by SHA
- every script a step runs is shipped as a skill template
- the user-namespace step of the Lean validation job stays commented out

A missing tool, template, or profile row is a failure.
"""

from __future__ import annotations

import json
import re
import tempfile
from pathlib import Path

import _harness as h  # noqa: PLC2701 - the shared test helpers

PROFILE = "setup-quality-profile/references/assured-rust-backend.md"
# skill -> (workflow file the `ci` component creates, workflow name)
WORKFLOWS = {
    "setup-rust-lint": ("ci-rust.yml", "CI - Rust"),
    "setup-lean-lint": ("ci-lean.yml", "CI - Lean"),
    "setup-kani": ("ci-kani.yml", "CI - Kani"),
    "setup-tlaplus-lint": ("ci-tlaplus.yml", "CI - TLA+"),
    "setup-tamarin-lint": ("ci-tamarin.yml", "CI - Tamarin"),
    "setup-assurance-governance": ("ci-assurance.yml", "CI - Assurance"),
}
SHA_PIN = re.compile(r"^[^@\s]+@[0-9a-f]{40}$")
SCRIPT = re.compile(r"(?:\./|bash )scripts/([A-Za-z0-9_.-]+)")
CHECK_ONLY_VIOLATIONS = ("--fix", "cargo fix", "lake update", "--record-exceptions")


def template(skill: str) -> Path:
    return h.SKILLS / skill / "assets/ci" / f"{WORKFLOWS[skill][0]}.template"


def load(path: Path, tmp: Path) -> dict:
    yq = h.require_tool("yq")
    text = h.PLACEHOLDER.sub("placeholder", path.read_text(encoding="utf-8"))
    neutral = tmp / path.name.removesuffix(".template")
    neutral.write_text(text, encoding="utf-8")
    result = h.run([yq, "-o=json", ".", neutral])
    if result.returncode != 0:
        h.fail(f"{path}: yq failed:\n{result.output}")
    return json.loads(result.stdout)


def profile_jobs() -> dict[str, set[str]]:
    rows = re.findall(
        r"^\| `(CI - [^`]+)` \| `([^`]+)` \|",
        (h.SKILLS / PROFILE).read_text(encoding="utf-8"),
        re.MULTILINE,
    )
    if not rows:
        h.fail(f"{PROFILE}: no Job Naming rows found; nothing was checked")
    jobs: dict[str, set[str]] = {}
    for workflow, job in rows:
        jobs.setdefault(workflow, set()).add(job)
    return jobs


def shipped_scripts() -> set[str]:
    return {
        path.name.removesuffix(".template")
        for path in h.SKILLS.glob("*/assets/**/*.template")
    }


def env_seconds(*envs: dict, name: str) -> int:
    for env in envs:
        if name in (env or {}):
            return int(env[name])
    h.fail(f"{name} is not set in the job or step environment")
    raise AssertionError  # unreachable


def step_envs(job: dict) -> list[dict]:
    return [step.get("env") or {} for step in job.get("steps", [])]


# job name -> (multiplier, variable) terms of the scripts' own time limits
SCRIPT_LIMITS = {
    "Lean Proof Gate": (
        (2, "LEAN_PROOF_BUILD_TIMEOUT"),
        (1, "LEAN_PROOF_AUDIT_TIMEOUT"),
    ),
    "Rust Extraction": ((2, "EXTRACTION_TIMEOUT_SECONDS"),),
    "Kani Verify": ((1, "KANI_TIMEOUT_SECONDS"),),
    "TLA+ Model Check": ((1, "TLAPLUS_TLC_TIMEOUT_SECONDS"),),
    "Tamarin Prove": ((1, "TAMARIN_LOAD_TIMEOUT"), (1, "TAMARIN_PROVE_TIMEOUT")),
    "Negative Controls": ((1, "NEGATIVE_CONTROLS_TIMEOUT"),),
}


def script_limit(job: dict) -> int:
    """The longest time the job's scripts may run before they time out."""
    envs = [job.get("env") or {}, *step_envs(job)]
    terms = SCRIPT_LIMITS.get(job["name"], ())
    return sum(factor * env_seconds(*envs, name=name) for factor, name in terms)


def check_header(label: str, data: dict, name: str, expected: set[str]) -> list[str]:
    errors: list[str] = []
    if data.get("name") != name:
        errors.append(f"{label}: workflow name {data.get('name')!r}, want {name!r}")
    triggers = data.get("on") or {}
    if "pull_request" not in triggers or "push" not in triggers:
        errors.append(f"{label}: triggers {sorted(triggers)} lack pull_request or push")
    if data.get("permissions") != {"contents": "read"}:
        errors.append(f"{label}: permissions {data.get('permissions')!r}")
    names = {job.get("name") for job in (data.get("jobs") or {}).values()}
    if names != expected:
        errors.append(f"{label}: jobs {sorted(names)}, profile has {sorted(expected)}")
    return errors


def check_job(where: str, job: dict) -> list[str]:
    errors: list[str] = []
    if "permissions" in job:
        errors.append(f"{where}: sets its own permissions")
    if not job.get("runs-on"):
        errors.append(f"{where}: no runs-on")
    timeout = job.get("timeout-minutes")
    limit = script_limit(job)
    if not isinstance(timeout, int):
        errors.append(f"{where}: no timeout-minutes")
    elif timeout * 60 <= limit:
        errors.append(f"{where}: timeout {timeout} min is not longer than {limit} s")
    return errors


def check_step(where: str, step: dict, scripts: set[str]) -> list[str]:
    errors: list[str] = []
    uses = step.get("uses") or ""
    if uses and not SHA_PIN.match(uses):
        errors.append(f"{where}: {uses} is not pinned by SHA")
    credentials = (step.get("with") or {}).get("persist-credentials")
    if uses.startswith("actions/checkout@") and credentials is not False:
        errors.append(f"{where}: checkout keeps its credentials")
    run = step.get("run") or ""
    errors.extend(
        f"{where}: step {step.get('name')!r} is not check-only ({bad})"
        for bad in CHECK_ONLY_VIOLATIONS
        if bad in run
    )
    errors.extend(
        f"{where}: runs scripts/{script}, which no skill template ships"
        for script in SCRIPT.findall(run)
        if script not in scripts
    )
    if "sysctl" in run:
        errors.append(f"{where}: lifts a kernel restriction without the user")
    return errors


def check_workflow(
    skill: str,
    data: dict,
    expected: set[str],
    scripts: set[str],
) -> list[str]:
    label = f"{skill}/{template(skill).name}"
    errors = check_header(label, data, WORKFLOWS[skill][1], expected)
    for job_id, job in (data.get("jobs") or {}).items():
        where = f"{label}: job {job_id}"
        errors.extend(check_job(where, job))
        for step in job.get("steps", []):
            errors.extend(check_step(where, step, scripts))
    return errors


def test_templates_match_profile() -> None:
    expected = profile_jobs()
    scripts = shipped_scripts()
    errors: list[str] = []
    with tempfile.TemporaryDirectory(prefix="stack-ci-") as temp_dir:
        for skill, (_, name) in WORKFLOWS.items():
            path = template(skill)
            if not path.is_file():
                errors.append(f"{skill}: missing {path.relative_to(h.ROOT)}")
                continue
            if name not in expected:
                errors.append(f"{PROFILE}: no Job Naming row for {name}")
                continue
            data = load(path, Path(temp_dir))
            errors.extend(check_workflow(skill, data, expected[name], scripts))
    if errors:
        h.fail("\n".join(errors))


def test_instructions_name_the_workflow() -> None:
    # Each skill names the file its `ci` component creates, and none still
    # forbids creating it.
    errors: list[str] = []
    for skill, (file, _) in WORKFLOWS.items():
        texts = "\n".join(
            path.read_text(encoding="utf-8")
            for path in (h.SKILLS / skill).rglob("*.md")
        )
        if f".github/workflows/{file}" not in texts:
            errors.append(f"{skill}: no instruction names .github/workflows/{file}")
        if "invent a workflow file" in texts:
            errors.append(f"{skill}: still says not to invent a workflow file")
        hint = (h.SKILLS / skill / "skill.yaml").read_text(encoding="utf-8")
        if not re.search(r"components=[a-z,-]*\bci\b", hint):
            errors.append(f"{skill}: argument-hint lacks the ci component")
    if errors:
        h.fail("\n".join(errors))


def test_validation_sysctl_stays_a_user_decision() -> None:
    text = template("setup-lean-lint").read_text(encoding="utf-8")
    line = "#   run: sudo sysctl -w kernel.apparmor_restrict_unprivileged_userns=0"
    if line not in text:
        h.fail("ci-lean template: the user-namespace step is not present as a comment")
    if "__LEAN_VALIDATION_COMMAND__" not in text:
        h.fail("ci-lean template: the validation recipe is not left to the user")


if __name__ == "__main__":
    raise SystemExit(
        h.main(
            [
                ("templates match the profile", test_templates_match_profile),
                ("instructions name the workflow", test_instructions_name_the_workflow),
                (
                    "sysctl stays a user decision",
                    test_validation_sysctl_stays_a_user_decision,
                ),
            ],
        ),
    )

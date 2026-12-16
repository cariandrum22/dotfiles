#!/usr/bin/env python3
"""Exercise the deployed cache checker, bridge, login, remote hashes and preflight."""

import hashlib
import re
from pathlib import Path
from tempfile import TemporaryDirectory
from textwrap import indent

import _harness as h  # noqa: PLC2701 - the shared test helpers

SKILL = h.SKILLS / "setup-flakehub-cache"
ASSETS = SKILL / "assets"
WRITER = Path(".github/workflows/flakehub-cache.yml")
READER = Path("ops/security/flakehub-reader.sh")
PAIR = Path("scripts/cached-cold-job-pair.yml.snippet")
CHECK = Path("scripts/flakehub-cache-check.py")
PREFLIGHT = SKILL / "scripts/verify-hosted-flakehub-settings.sh"
HEADER = "name: CI\non: [pull_request, merge_group]\npermissions: {}\njobs:\n"
SWITCH = {
    "__CACHE_VAR__": "DEMO_FLAKEHUB_CACHE",
    "__READER_SCRIPT__": READER.as_posix(),
}
REPO = {"__OWNER__": "example", "__REPO__": "demo"}


def render(root: Path) -> None:
    reader = h.materialise(ASSETS / "flakehub-reader.sh.template", root / READER)
    writer = h.materialise(
        ASSETS / "flakehub-cache.yml.template",
        root / WRITER,
        {**SWITCH, "__DEFAULT_BRANCH__": "main"},
    )
    h.materialise(
        ASSETS / "flakehub-cache-policy.json.template",
        root / ".github/flakehub-cache-policy.json",
        {
            **SWITCH,
            **REPO,
            "__DEFAULT_BRANCH__": "main",
            "__READER_SHA256__": hashlib.sha256(reader.read_bytes()).hexdigest(),
            "__WRITER_SHA256__": hashlib.sha256(writer.read_bytes()).hexdigest(),
        },
    )
    h.materialise(ASSETS / PAIR.name, root / PAIR, {**SWITCH, **REPO})
    for name in (CHECK.name, "test-flakehub-cache.py"):
        h.materialise(ASSETS / f"{name}.template", root / "scripts" / name)


def bridge(pair: str) -> str:
    doc = SKILL / "references/shared-store-bridge.md"
    outputs, steps, shard = re.findall(
        r"```yaml\n(.*?)\n```",
        doc.read_text(encoding="utf-8"),
        re.DOTALL,
    )
    producer = pair.replace("check-", "shared-store-").replace(
        "  check:",
        "  shared-store:",
    )
    producer = producer.replace(
        "    steps:",
        indent(outputs, "    ") + "\n    steps:",
        2,
    )
    start = producer.index("      - &shared-store-build")
    end = producer.index("\n\n", start)
    producer = producer[:start] + indent(steps, "      ") + producer[end:]
    producer = producer.replace(
        "- *shared-store-build",
        "- *bundle\n      - *upload",
    )
    return producer + "\n" + indent(shard, "  ") + "\n"


def check_workflows(root: Path) -> None:
    pair = (root / PAIR).read_text(encoding="utf-8")
    ci = (root / WRITER).with_name("validation.yaml")
    for snippet in (pair, bridge(pair)):
        ci.write_text(HEADER + snippet)
        h.expect(h.run(["actionlint", WRITER, ci], root), 0)
        h.expect(h.run([h.python315(), CHECK], root), 0)
    bridge_mutations(root, ci)
    h.expect(h.run([h.python315(), "scripts/test-flakehub-cache.py"], root), 0)


def bridge_mutations(root: Path, ci: Path) -> None:
    original = ci.read_text(encoding="utf-8")
    for old, new, error in (
        ("nix store verify", "true", "bridge shard"),
        ("?secret-key=$key", "", "signed bundle"),
        (
            "${{ runner.temp }}/closure.tar",
            "${{ runner.temp }}/*",
            "upload policy",
        ),
        ("if-no-files-found: error", "if-no-files-found: ignore", "upload policy"),
        (
            "always() && needs.shared-store.result == 'success'",
            "always()",
            "bridge shard",
        ),
        (
            "shard: [1, 2]\n    runs-on: ubuntu-24.04",
            "shard: [1, 2]\n    runs-on: self-hosted",
            "bridge shard",
        ),
        (
            "closure-${{ steps.bundle.outputs.digest }}",
            "closure-${{ github.run_attempt }}",
            "bridge artifact name",
        ),
        (
            "name: closure-${{ needs.",
            "name: closure-${{ github.run_attempt }}-${{ needs.",
            "bridge shard",
        ),
        ("steps.bundle.outputs.digest", "false", "bridge digest"),
        ("id-token: none", "id-token: write", "bridge shard"),
        ("nix build --no-write-lock-file", "docker push", "bridge credentials"),
        (
            "nix build --no-write-lock-file",
            "echo ${{ secrets.TOKEN }}",
            "bridge credentials",
        ),
        ("runs-on: ubuntu-24.04", "runs-on: ubuntu-24.04-arm", "paired job overrides"),
    ):
        updated = (
            original.replace(old, new, 1)
            if old == "runs-on: ubuntu-24.04"
            else original.replace(old, new)
        )
        if updated == original:
            h.fail(f"missing bridge mutation target {old!r}")
        ci.write_text(updated, encoding="utf-8")
        h.expect(h.run([h.python315(), CHECK], root), 1, error)
    ci.write_text(original, encoding="utf-8")
    for script in (PREFLIGHT, root / READER):
        h.expect(h.run(["shellcheck", script], root), 0)
        h.expect(h.run(["shfmt", "-i", "2", "-d", script], root), 0)


def history(root: Path) -> None:
    tools = root / "history"
    h.stub_tool(tools, "git", "false\n")
    h.stub_tool(tools, "curl", exit_code=17)
    step = h.run(["yq", "-r", ".jobs.history.steps[-1].run", WRITER], root)
    h.expect(step, 0)

    def scan(code: int) -> None:
        env = {"RUNNER_TEMP": str(tools)}
        h.expect(h.run(["bash", "-c", step.stdout], root, env, path=[tools]), code)

    ignore = root / ".gitleaksignore"
    scan(17)
    ignore.write_text("ignored-fingerprint")
    scan(1)
    ignore.unlink()
    ignore.symlink_to("missing")
    scan(1)
    ignore.unlink()


def install(root: Path) -> None:
    tools = root / "install"
    h.stub_tool(tools, "uname", script='echo "$ARCH"')
    h.stub_tool(
        tools,
        "curl",
        script=r"""
[[ -z ${ACTIONS_ID_TOKEN_REQUEST_URL+x}${ACTIONS_ID_TOKEN_REQUEST_TOKEN+x} ]] || exit 5
[[ "$2" == */nix-installer-"$ARCH"-linux && $3 == -o ]] || exit 6
printf fixture > "$4"
""",
    )
    h.stub_tool(
        tools,
        "sudo",
        script=r"""
[[ -z ${ACTIONS_ID_TOKEN_REQUEST_URL+x}${ACTIONS_ID_TOKEN_REQUEST_TOKEN+x} ]] || exit 7
[[ -x "$1" && "$2 $3 $4" == "install linux --determinate" ]] || exit 8
[[ ${!#} == "$EXTRA_CONF" ]] || exit 9
touch installed
""",
    )
    h.stub_tool(tools, "determinate-nixd", exit_code=10)
    # Exercise the real hash check with an isolated test payload.
    fixture = root / "fixture.sh"
    script = (root / READER).read_text(encoding="utf-8")
    digest = hashlib.sha256(b"fixture").hexdigest()
    fixture.write_text(re.sub(r"sha=[a-f0-9]{64}", "sha=" + digest, script))
    env = {
        "ACTIONS_ID_TOKEN_REQUEST_URL": "unused",
        "ACTIONS_ID_TOKEN_REQUEST_TOKEN": "unused",
        "RUNNER_TEMP": str(tools),
        "NIX_CONFIG": "",
        "GITHUB_PATH": str(tools / "paths"),
        "EXTRA_CONF": "post-build-hook =",
    }
    for arch, helper, code in (
        ("armv7l", fixture, 2),
        ("x86_64", READER, 1),
        ("x86_64", fixture, 0),
        ("aarch64", fixture, 0),
    ):
        (root / "installed").unlink(missing_ok=True)
        env["ARCH"] = arch
        h.expect(h.run(["bash", helper, "install"], root, env, path=[tools]), code)
        if (root / "installed").exists() != (code == 0):
            h.fail(
                "installer invoked without a supported architecture and valid digest",
            )


def login(root: Path) -> None:
    tools = root / "login"
    h.stub_tool(
        tools,
        "nix",
        script=r"""
case "$3" in
  post-build-hook)
    if [[ $MODE == query ]]; then exit 1; fi
    if [[ $MODE == before || ( $MODE == after && -e logged-in ) ]]; then
      echo /hook
    fi ;;
  substituters)
    echo https://cache.nixos.org
    if [[ -e logged-in && $MODE != missing ]]; then
      echo https://cache.flakehub.com
    fi ;;
  *) exit 1 ;;
esac
""",
    )
    h.stub_tool(
        tools,
        "determinate-nixd",
        script=r"""
if [[ $3 == --help ]]; then [[ $MODE != legacy ]]; exit; fi
if [[ $MODE == legacy ]]; then [[ $2 == github-action ]] || exit 1; fi
if [[ $MODE == failed ]]; then exit 1; fi
touch logged-in
""",
    )
    env_file = root / "env"
    for mode in (
        "ok",
        "legacy",
        "query",
        "before",
        "after",
        "failed",
        "missing",
        "bad",
    ):
        (root / "logged-in").unlink(missing_ok=True)
        env_file.unlink(missing_ok=True)
        env = {
            "MODE": mode,
            "GITHUB_ENV": str(env_file),
            "NIX_CONFIG": "substituters = https://example.invalid/?token=x"
            if mode == "bad"
            else "",
        }
        success = mode in {"ok", "legacy"}
        h.expect(h.run(["bash", READER], root, env, path=[tools]), int(not success))
        if success != env_file.exists():
            h.fail(f"unexpected GITHUB_ENV write for {mode}")
        if mode in {"query", "before", "bad"} and (root / "logged-in").exists():
            h.fail(f"authenticated with bad initial hook for {mode}")


def verify_hashes(root: Path) -> None:
    tools = root / "verify"
    h.stub_tool(tools, "sleep")
    h.stub_tool(
        tools,
        "nix",
        script=r"""
[[ "$*" == 'path-info --store https://cache.flakehub.com '* ]] || exit 1
printf '%s\n' "$REMOTE"
""",
    )
    step = h.run(["yq", "-r", ".jobs.verify.steps[-1].run", WRITER], root)
    h.expect(step, 0)
    for remote, code in (
        ('{"a":{"narHash":"x"},"b":{"narHash":"y"}}', 0),
        ('{"a":{"narHash":"x"}}', 1),
        ('{"a":{"narHash":"x"},"b":{"narHash":"z"}}', 1),
        ("{}", 1),
    ):
        env = {"REMOTE": remote, "EXPECTED": '{"a":"x","b":"y"}'}
        h.expect(h.run(["bash", "-c", step.stdout], root, env, path=[tools]), code)


def inventory(root: Path) -> None:
    ci = (root / WRITER).with_name("extra.yml")
    extra = """name: Additional
on: pull_request
permissions: write-all
jobs:
  publish:
    runs-on: ubuntu-24.04-arm
    environment: release
    steps:
      - uses: DeterminateSystems/determinate-nix-action@PIN
      - run: |
          echo test
          cargo install tool
          gh release list
"""
    (root / "flake.nix").write_text("{}")
    ci.write_text(extra.replace("PIN", "f" * 40))
    h.expect(h.run([h.python315(), CHECK], root), 1, "implicit FlakeHub login")
    pre = [h.python315(), CHECK, "--preflight"]
    result = h.run(pre, root)
    for finding in (
        "publish environment=release id-token-write=True",
        "cache-overlap=True",
        "unlocked install",
        "no warm coverage for aarch64-linux",
    ):
        h.expect(result, 0, finding)
    ci.write_text(
        ci.read_text(encoding="utf-8").replace(
            "    steps:",
            "    permissions: {}\n    steps:",
        ),
    )
    h.expect(h.run([h.python315(), CHECK], root), 0)
    writer = root / WRITER
    original = writer.read_text(encoding="utf-8")
    writer.write_text(
        original.replace("[x86_64-linux]", "[x86_64-linux, aarch64-linux]"),
    )
    result = h.run(pre, root)
    h.expect(result, 0, "publish environment=release id-token-write=False")
    if "no warm coverage" in result.stdout:
        h.fail("native matrix coverage was missed")
    writer.write_text(original)
    ci.unlink()


def preflight(root: Path) -> None:
    tools = root / "preflight"
    h.stub_tool(tools, "python3", exit_code=3)
    (tools / "python3.15").symlink_to(h.python315())
    h.stub_tool(
        tools,
        "gh",
        script=r"""
[[ "$1 $2 $3" == 'api --method GET' ]] || exit 1
case "${!#}" in
  repos/example/demo) echo '{"default_branch":"main","visibility":"public"}' ;;
  */branches/main/protection)
    case $CASE in
      classic) echo '{"required_pull_request_reviews":
         {"required_approving_review_count":1},
         "required_status_checks":{"contexts":["lint"]}}' ;;
      split) echo '{"required_status_checks":{"checks":[{"context":"unit"}]}}' ;;
      zero-classic) echo '{"required_pull_request_reviews":
         {"required_approving_review_count":0},
         "required_status_checks":{"contexts":["lint"]},"restrictions":{}}' ;;
      *) exit 1 ;;
    esac ;;
  */rules/branches/main)
    case $CASE in
      weak) echo '[{"type":"copilot_code_review"}]' ;;
      classic|zero-classic) echo '[]' ;;
      denied-rules) exit 1 ;;
      *)
        count=1
        checks='[{"context":"lint"}]'
        if [[ $CASE == zero ]]; then count=0; fi
        if [[ $CASE == empty || $CASE == split ]]; then checks='[]'; fi
        printf '[{"type":"pull_request","parameters":
          {"required_approving_review_count":%s}}]\n' "$count"
        printf '[{"type":"required_status_checks","parameters":
          {"required_status_checks":%s}}]\n' "$checks" ;;
    esac ;;
  */branches/main) echo '{"protected":true}' ;;
  */environments\?*)
    echo '{"environments":[{"name":"flakehub-cache-reader"}]}'
    echo '{"environments":[{"name":"flakehub-cache-writer",
      "deployment_branch_policy":{"custom_branch_policies":true}}]}' ;;
  */deployment-branch-policies\?*)
    echo '{"branch_policies":[{"name":"main","type":"branch"}]}' ;;
  */variables?*)
    echo '{"variables":[{"name":"DEMO_FLAKEHUB_CACHE","value":"hidden"}]}' ;;
  */flakehub-cache-reader/secrets\?*)
    if [[ $CASE == denied ]]; then exit 1; fi
    if [[ $CASE == secret ]]; then echo '{"secrets":[{"name":"DEPLOY"}]}'
    else echo '{"secrets":[]}'; fi ;;
  */secrets\?*) echo '{"secrets":[]}' ;;
  *) echo '{}' ;;
esac
""",
    )
    (root / "flake.nix").write_text("src = self;")
    for case, code, message in (
        ("weak", 1, "approving review required"),
        ("zero", 1, "approving review required"),
        ("empty", 1, "required status check"),
        ("zero-classic", 1, "approving review required"),
        ("classic", 0, 'requirements: {"approvals":1,"checks":["lint"]}'),
        ("split", 0, 'requirements: {"approvals":1,"checks":["unit"]}'),
        ("denied-rules", 2, "UNKNOWN"),
        ("ok", 0, "existing variables name DEMO_FLAKEHUB_CACHE"),
        ("denied", 2, "UNKNOWN"),
        ("secret", 1, "flakehub-cache-reader secrets present"),
    ):
        result = h.run(
            ["bash", PREFLIGHT, "example/demo", "DEMO"],
            root,
            {"CASE": case},
            path=[tools],
        )
        h.expect(result, code, message)
        if "hidden" in result.stdout or "unfiltered src" not in result.stdout:
            h.fail("preflight leaked a value or missed a Nix risk")


def main() -> None:
    with TemporaryDirectory() as directory:
        root = Path(directory)
        render(root)
        check_workflows(root)
        history(root)
        install(root)
        login(root)
        verify_hashes(root)
        inventory(root)
        preflight(root)


if __name__ == "__main__":
    main()

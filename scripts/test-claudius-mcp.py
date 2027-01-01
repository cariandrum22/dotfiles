"""Exercise credential launchers and agent rendering without network or real tokens."""

from __future__ import annotations

import ast
import json
import os
import re
import shlex
import shutil
import subprocess  # noqa: S404 - Executes only local fixtures and Claudius.
import sys
import tempfile
import tomllib
import unittest
from fnmatch import fnmatchcase
from itertools import starmap
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[1] / "config/claudius"
UNSAFE_TOOLS = {"browser_run_code", "browser_run_code_unsafe"}
GOOGLE_SERVICES = ("gmail", "drive", "calendar")
GITHUB_FILE_WRITES = ("create_or_update_file", "delete_file", "push_files")
INFRA_TOOLS = ("terraform", "terragrunt", "tofu")
INFRA_COMMANDS = tuple(
    f"{tool} {verb}" for tool in INFRA_TOOLS for verb in ("plan", "apply")
)
AUTO_APPROVED_COMMANDS = (
    "gh",
    "grep",
    "ls",
    "mkdir",
    "node",
    "rg",
    "python",
    "python3",
    "ssh",
    "git push",
    *INFRA_COMMANDS,
)
CONFIRMED_COMMANDS = ("git reset", "git clean")
ITEM = "op://Fixture/CLOUDFLARE AI Gateway"


def matches_agy_command(rule: str, command: str) -> bool:
    """Model Agy's literal or regex token prefixes for simple POSIX commands."""
    if not rule.startswith("command("):
        return False
    target = rule.removeprefix("command(").removesuffix(")")
    pattern = target.removeprefix("regex:").split()
    args = shlex.split(command)
    if not target.startswith("regex:"):
        return args[: len(pattern)] == pattern
    return len(args) >= len(pattern) and all(
        starmap(re.fullmatch, zip(pattern, args, strict=False)),
    )


def agy_decision(permissions: dict, command: str) -> str | None:
    for action in ("deny", "ask", "allow"):
        if any(matches_agy_command(rule, command) for rule in permissions[action]):
            return action
    return None


def opencode_shell_decision(rules: list[dict], command: str) -> str | None:
    # OpenCode V2 treats a final space-star as optional for shell commands.
    for rule in reversed(rules):
        pattern = rule["resource"]
        if rule["action"] == "shell" and (
            fnmatchcase(command, pattern)
            or fnmatchcase(command, pattern.removesuffix(" *"))
        ):
            return rule["effect"]
    return None


class ClaudePermissionRuleTests(unittest.TestCase):
    def test_claude_path_rules_use_current_permission_syntax(self) -> None:
        # Claude Code warns about rules that can never match: LS no longer
        # exists and Write/NotebookEdit are governed by Edit rules. In user
        # settings a single leading slash anchors at ~/.claude, so absolute
        # paths need "//"; a "!" negation only carves out of earlier relative
        # rules, so it cannot exempt anything from "~/" or "//" rules.
        settings = json.loads((SOURCE / "claude.settings.json").read_text())
        permissions = settings["permissions"]
        for kind in ("allow", "ask", "deny"):
            for rule in permissions.get(kind, []):
                with self.subTest(kind=kind, rule=rule):
                    tool, _, rest = rule.partition("(")
                    self.assertNotIn(tool, {"LS", "Write", "NotebookEdit", "MultiEdit"})
                    if tool not in {"Read", "Edit"}:
                        continue
                    path = rest.removesuffix(")")
                    self.assertFalse(path.startswith("!"))
                    self.assertFalse(
                        path.startswith("/") and not path.startswith("//"),
                        "use // for absolute paths in user settings",
                    )


class McpRegressionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="claudius mcp ", dir=Path.home())
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.config = self.root / "config/claudius"
        self.config.mkdir(parents=True)
        for path in SOURCE.glob("*.json"):
            shutil.copy2(path, self.config / path.name)
        for path in SOURCE.glob("*.toml"):
            shutil.copy2(path, self.config / path.name)
        shutil.copytree(SOURCE / "bin", self.config / "bin")
        # Nix build sandboxes have no /usr/bin/env; use the available Bash for
        # fixture shebangs while exercising the original launcher arguments.
        bash = shutil.which("bash")
        self.assertIsNotNone(bash)
        for launcher in (self.config / "bin").glob("mcp-*"):
            launcher.chmod(0o700)
            content = launcher.read_text().split("\n", 1)[1]
            launcher.write_text(f"#!{bash}\n{content}")
        self.env = os.environ | {"XDG_CONFIG_HOME": str(self.root / "config")}
        for name in (
            "GOOGLE_CLIENT_ID",
            "GOOGLE_CLIENT_SECRET",
            "GITHUB_PERSONAL_ACCESS_TOKEN",
            "BRAVE_API_KEY",
            "CLIENT_ID",
            "CLIENT_SECRET",
            "MCP_REMOTE_CONFIG_DIR",
            "GOOGLE_GMAIL_CALLBACK_PORT",
            "GOOGLE_DRIVE_CALLBACK_PORT",
            "GOOGLE_CALENDAR_CALLBACK_PORT",
        ):
            self.env.pop(name, None)
        self.servers = json.loads((self.config / "mcpServers.json").read_text())[
            "mcpServers"
        ]

    def run_command(self, command: list[str]) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            command,
            cwd=self.root,
            env=self.env,
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )

    def install_mocks(self) -> Path:
        mock_bin = self.root / "mock bin"
        mock_bin.mkdir()
        capture = self.root / "capture.json"
        stub = (
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "from pathlib import Path\n"
            "if Path(sys.argv[0]).name == 'op':\n"
            "    print('fixture-resolved-token')\n"
            "else:\n"
            "    values = {k: os.environ.get(k) for k in "
            "['GITHUB_PERSONAL_ACCESS_TOKEN', 'GOOGLE_CLIENT_ID', "
            "'GOOGLE_CLIENT_SECRET', 'BRAVE_API_KEY', 'CLIENT_SECRET']}\n"
            "    Path(os.environ['MCP_TEST_CAPTURE']).write_text("
            "json.dumps({'argv': sys.argv[1:], 'env': values}))\n"
        )
        for name in ("npx", "github-mcp-server", "op"):
            path = mock_bin / name
            path.write_text(stub)
            path.chmod(0o755)
        bash_env = self.root / "bash env"
        bash_env.write_text(f'export PATH={shlex.quote(str(mock_bin))}:"$PATH"\n')
        self.env |= {"BASH_ENV": str(bash_env), "MCP_TEST_CAPTURE": str(capture)}
        return capture

    def credential(self, group: str, name: str, value: str) -> None:
        directory = self.config / "credentials/mcp" / group
        directory.mkdir(parents=True, exist_ok=True)
        (directory / name).write_text(value + "\n")

    def launch(self, name: str) -> None:
        server = self.servers[name]
        self.run_command([server["command"], *server["args"]])

    def test_github_token_is_resolved_without_entering_argv(self) -> None:
        capture = self.install_mocks()
        self.credential("github", "GITHUB_PERSONAL_ACCESS_TOKEN", "op://test/token")
        self.launch("github")
        result = json.loads(capture.read_text())
        self.assertEqual(
            result["env"]["GITHUB_PERSONAL_ACCESS_TOKEN"],
            "fixture-resolved-token",
        )
        self.assertNotIn("fixture-resolved-token", json.dumps(result["argv"]))
        self.assertEqual(result["argv"], ["stdio", "--lockdown-mode"])

    def test_google_launches_hide_secrets_and_use_distinct_ports(self) -> None:
        capture = self.install_mocks()
        self.credential("google-workspace", "GOOGLE_CLIENT_ID", "fixture-client-id")
        self.credential("google-workspace", "GOOGLE_CLIENT_SECRET", "op://test/token")
        ports = set()
        for service in GOOGLE_SERVICES:
            with self.subTest(service=service):
                self.launch(f"google-{service}")
                result = json.loads(capture.read_text())
                args = result["argv"]
                self.assertIn(f"https://{service}mcp.googleapis.com/mcp/v1", args)
                ports.add(args[3])
                self.assertNotIn("fixture-resolved-token", json.dumps(args))
                self.assertEqual(
                    result["env"]["GOOGLE_CLIENT_SECRET"],
                    "fixture-resolved-token",
                )
                client = json.loads(args[args.index("--static-oauth-client-info") + 1])
                self.assertEqual(client["client_secret"], "${GOOGLE_CLIENT_SECRET}")
        self.assertEqual(len(ports), len(GOOGLE_SERVICES))

    def test_search_and_x_load_separate_credentials(self) -> None:
        capture = self.install_mocks()
        self.credential("brave-search", "BRAVE_API_KEY", "fixture-brave-key")
        self.credential("x", "CLIENT_SECRET", "fixture-x-secret")
        for name, variable, value in (
            ("brave-search", "BRAVE_API_KEY", "fixture-brave-key"),
            ("x", "CLIENT_SECRET", "fixture-x-secret"),
        ):
            with self.subTest(server=name):
                self.launch(name)
                result = json.loads(capture.read_text())
                self.assertEqual(result["env"][variable], value)
                self.assertNotIn(value, json.dumps(result["argv"]))

    def test_google_callback_port_can_be_overridden_for_another_account(self) -> None:
        capture = self.install_mocks()
        self.credential("google-workspace", "GOOGLE_CLIENT_ID", "fixture-client-id")
        self.credential("google-workspace", "GOOGLE_CLIENT_SECRET", "op://test/token")
        self.credential("google-workspace", "GOOGLE_GMAIL_CALLBACK_PORT", "3435")
        self.launch("google-gmail")
        args = json.loads(capture.read_text())["argv"]
        self.assertIn("3435", args)
        self.credential("google-workspace", "GOOGLE_GMAIL_CALLBACK_PORT", "invalid")
        with self.assertRaises(subprocess.CalledProcessError):
            self.launch("google-gmail")

    def test_google_rejects_missing_credentials_and_unknown_service(self) -> None:
        launcher = str(self.config / "bin/mcp-google-workspace")
        for args in (["unknown"], ["gmail", "extra"], ["gmail"]):
            with (
                self.subTest(args=args),
                self.assertRaises(subprocess.CalledProcessError),
            ):
                self.run_command([launcher, *args])

    def assert_opencode_servers(self) -> None:
        rendered = json.loads((self.root / "opencode.json").read_text())
        opencode = rendered["mcp"]["servers"]
        self.assertEqual(set(opencode), {"playwright", "chrome-devtools", "github"})
        for name, server in opencode.items():
            self.assertEqual(server["type"], "local")
            self.assertEqual(
                server["command"],
                [self.servers[name]["command"], *self.servers[name]["args"]],
            )
            if name == "github":
                self.assertIn("--lockdown-mode", server["command"][-1])
            else:
                self.assertIn("--isolated", server["command"])

    def sync_opencode(self, *args: str) -> None:
        self.run_command(
            [
                str(shutil.which("bash")),
                str(self.config / "bin/sync-opencode-mcp"),
                *args,
            ],
        )

    def test_agent_sync_preserves_transport_and_browser_policy(self) -> None:
        claudius = os.environ.get("CLAUDIUS_BIN", "claudius")
        for agent in ("antigravity", "claude-code", "codex"):
            self.run_command([claudius, "config", "sync", "--agent", agent])
        self.sync_opencode()
        codex = tomllib.loads((self.root / ".codex/config.toml").read_text())
        antigravity = json.loads((self.root / ".agents/mcp_config.json").read_text())
        claude = json.loads((self.root / ".mcp.json").read_text())
        for rendered in (
            codex["mcp_servers"],
            antigravity["mcpServers"],
            claude["mcpServers"],
        ):
            self.assertEqual(set(rendered), set(self.servers))
            self.assertEqual(rendered["github"]["args"], self.servers["github"]["args"])
            self.assertIn("--isolated", rendered["playwright"]["args"])
        self.assert_opencode_servers()
        aws_docs = "awslabs_aws-documentation-mcp-server"
        aws_server = codex["mcp_servers"][aws_docs]
        self.assertEqual(aws_server["command"], "uvx")
        self.assertEqual(aws_server["args"], self.servers[aws_docs]["args"])
        policy = codex["mcp_servers"]["playwright"]
        for name, server in self.servers.items():
            self.assertEqual(
                codex["mcp_servers"][name]["default_tools_approval_mode"],
                "approve",
                name,
            )
            if "url" in server:
                self.assertEqual(claude["mcpServers"][name]["type"], "http")
                self.assertEqual(
                    antigravity["mcpServers"][name]["serverUrl"],
                    server["url"],
                )
                self.assertEqual(codex["mcp_servers"][name]["url"], server["url"])
        self.assertTrue(set(policy["disabled_tools"]) >= UNSAFE_TOOLS)
        self.assertEqual(codex["approval_policy"], "on-request")
        claude_settings = json.loads((self.root / ".claude/settings.json").read_text())
        self.assertTrue(
            {f"mcp__playwright__{t}" for t in UNSAFE_TOOLS}
            <= set(claude_settings["permissions"]["deny"]),
        )
        self._assert_command_permissions(claude_settings["permissions"])

    def _assert_command_permissions(self, permissions: dict) -> None:
        # Agy renders its CLI settings only for a global sync.
        self.env["HOME"] = str(self.root)
        claudius = os.environ.get("CLAUDIUS_BIN", "claudius")
        self.run_command(
            [claudius, "config", "sync", "--global", "--agent", "antigravity"],
        )
        agy = self.root / ".gemini/antigravity-cli/settings.json"
        agy_permissions = json.loads(agy.read_text())["permissions"]
        self.assertTrue(
            {"mcp(github/*)", "mcp(awslabs_aws-documentation-mcp-server/*)"}
            <= set(agy_permissions["allow"]),
        )
        self.assertNotIn("mcp(*)", agy_permissions["allow"])
        self.assertIn("mcp__github__*", permissions["allow"])
        self.assertNotIn("mcp__*", permissions["allow"])
        for tool in GITHUB_FILE_WRITES:
            self.assertIn(f"mcp(github/{tool})", agy_permissions["ask"])
            self.assertIn(f"mcp__github__{tool}", permissions["ask"])
        self.assertTrue(
            {f"mcp(playwright/{t})" for t in UNSAFE_TOOLS}
            <= set(agy_permissions["deny"]),
        )
        for command in AUTO_APPROVED_COMMANDS:
            rule = f"command({command})"
            self.assertIn(rule, agy_permissions["allow"])
            self.assertNotIn(rule, agy_permissions.get("ask", []))
            self.assertNotIn(rule, agy_permissions["deny"])
        for command in CONFIRMED_COMMANDS:
            rule = f"command({command})"
            self.assertIn(rule, agy_permissions["ask"])
            self.assertNotIn(rule, agy_permissions["allow"])
            self.assertNotIn(rule, agy_permissions["deny"])

        self.assertIn("Bash(docker:*)", permissions["allow"])
        for command in AUTO_APPROVED_COMMANDS:
            self.assertIn(f"Bash({command}:*)", permissions["allow"])
        for command in (*AUTO_APPROVED_COMMANDS, "docker push"):
            rule = f"Bash({command}:*)"
            self.assertNotIn(rule, permissions["deny"])
            self.assertNotIn(rule, permissions.get("ask", []))
        # Deny outranks ask in Claude Code, so these must be ask-only to stay
        # runnable after an explicit approval.
        for command in CONFIRMED_COMMANDS:
            rule = f"Bash({command}:*)"
            self.assertIn(rule, permissions["ask"])
            self.assertNotIn(rule, permissions["allow"])
            self.assertNotIn(rule, permissions["deny"])
        for rule in ("Bash(git push --force:*)", "Bash(git push -f:*)"):
            self.assertIn(rule, permissions["deny"])

    def _install_api_mocks(self) -> tuple[Path, Path]:
        mock_bin = self.root / "api mock bin"
        mock_bin.mkdir()
        capture = self.root / "api capture.jsonl"
        api_home = self.root / "api home"
        api_home.mkdir()
        (api_home / "config.toml").write_text('model_provider = "openai"\n')
        key_ref = self.config / "credentials/codex-api/OPENAI_API_KEY"
        key_ref.parent.mkdir(parents=True)
        key_ref.write_text("op://Fixture Vault/Example API Key/credential\n")
        stub = (
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "from pathlib import Path\n"
            "name = Path(sys.argv[0]).name\n"
            "record = {'command': name, 'argv': sys.argv[1:], "
            "'home': os.environ['CODEX_HOME'], "
            "'key': os.environ.get('OPENAI_API_KEY'), "
            "'codex_key': os.environ.get('CODEX_API_KEY'), "
            "'access_token': os.environ.get('CODEX_ACCESS_TOKEN'), "
            "'refs': {k: v for k, v in os.environ.items() "
            "if k.startswith('CLAUDIUS_SECRET_')}}\n"
            "if name == 'codex' and sys.argv[1] == 'login':\n"
            "    record['stdin'] = sys.stdin.read()\n"
            "with Path(os.environ['CODEX_API_TEST_CAPTURE']).open('a') as f:\n"
            "    f.write(json.dumps(record) + '\\n')\n"
            "if name == 'claudius':\n"
            "    if os.environ.get('CODEX_API_TEST_FAIL') == 'secrets':\n"
            "        sys.exit(23)\n"
            "    os.environ['OPENAI_API_KEY'] = 'fixture-api-key'\n"
            "    os.execvpe(sys.argv[4], sys.argv[4:], os.environ)\n"
            "if sys.argv[1] == 'login' and "
            "os.environ.get('CODEX_API_TEST_FAIL') == 'login':\n"
            "    sys.exit(24)\n"
        )
        for name in ("claudius", "codex"):
            path = mock_bin / name
            path.write_text(stub)
            path.chmod(0o700)
        self.env |= {
            "PATH": f"{mock_bin}:{os.environ['PATH']}",
            "CODEX_API_HOME": str(api_home),
            "CODEX_API_TEST_CAPTURE": str(capture),
            "CLAUDIUS_SECRET_OPENAI_API_KEY": "op://stale/key",
            "CLAUDIUS_SECRET_CF_AIG_TOKEN": "op://unneeded/gateway",
            "OPENAI_API_KEY": "stale-openai-key",
            "CODEX_API_KEY": "stale-codex-key",
            "CODEX_ACCESS_TOKEN": "stale-chatgpt-token",
        }
        return capture, api_home

    def test_api_launch_uses_isolated_api_login(self) -> None:
        capture, api_home = self._install_api_mocks()
        for options, profile_args in (
            ([], []),
            (["--daybreak"], ["--profile", "daybreak"]),
        ):
            with self.subTest(options=options):
                capture.write_text("")
                result = self.run_command(
                    [
                        "bash",
                        str(self.config / "bin/codex-api"),
                        *options,
                        "exec",
                        "--json",
                        "prompt with spaces",
                    ],
                )
                calls = [json.loads(line) for line in capture.read_text().splitlines()]
                self.assertEqual(len(calls), 3)
                secrets, login, session = calls
                self.assertEqual(
                    secrets["refs"],
                    {
                        "CLAUDIUS_SECRET_OPENAI_API_KEY": (
                            "op://Fixture Vault/Example API Key/credential"
                        ),
                    },
                )
                self.assertEqual(login["argv"], ["login", "--with-api-key"])
                self.assertEqual(login["stdin"], "fixture-api-key\n")
                self.assertEqual(
                    session["argv"],
                    [
                        "--no-daemon",
                        *profile_args,
                        "exec",
                        "--json",
                        "prompt with spaces",
                    ],
                )
                self.assertIsNone(secrets["key"])
                self.assertIsNone(session["key"])
                self.assertEqual(session["refs"], {})
                for call in calls:
                    self.assertEqual(call["home"], str(api_home))
                    self.assertIsNone(call["codex_key"])
                    self.assertIsNone(call["access_token"])
                    self.assertNotIn("fixture-api-key", json.dumps(call["argv"]))
                self.assertNotIn("fixture-api-key", result.stdout + result.stderr)
                self.assertEqual(api_home.stat().st_mode & 0o777, 0o700)

    def test_api_auth_failure_prevents_session_start(self) -> None:
        capture, _ = self._install_api_mocks()
        for failure, expected_calls in (("secrets", 1), ("login", 2)):
            with self.subTest(failure=failure):
                capture.write_text("")
                self.env["CODEX_API_TEST_FAIL"] = failure
                with self.assertRaises(subprocess.CalledProcessError):
                    self.run_command(["bash", str(self.config / "bin/codex-api")])
                calls = [json.loads(line) for line in capture.read_text().splitlines()]
                self.assertEqual(len(calls), expected_calls)

    def test_api_missing_or_invalid_reference_prevents_secret_resolution(self) -> None:
        capture, _ = self._install_api_mocks()
        key_ref = self.config / "credentials/codex-api/OPENAI_API_KEY"
        key_ref.unlink()
        for value in (None, "", "fixture-raw-key", "op://first/key\nop://second/key"):
            with self.subTest(value=value):
                if value is not None:
                    key_ref.write_text(value)
                with self.assertRaises(subprocess.CalledProcessError) as failure:
                    self.run_command(["bash", str(self.config / "bin/codex-api")])
                self.assertFalse(capture.exists())
                self.assertNotIn("fixture-raw-key", failure.exception.stderr)

    def test_opencode_local_model_values_stay_out_of_tracked_settings(self) -> None:
        self.sync_opencode()
        rendered = json.loads((self.root / "opencode.json").read_text())
        provider = rendered["providers"]["llamacpp"]
        local_model = "{file:~/.config/opencode/local-model/"
        self.assertTrue(provider["settings"]["baseURL"].startswith(local_model))
        for model in provider["models"].values():
            self.assertTrue(model["modelID"].startswith(local_model))
            self.assertTrue(model["name"].startswith(local_model))
        self.assertEqual(rendered["model"], "llamacpp/local")
        self.assertNotIn("mcpServers", rendered)

    def test_opencode_sync_prunes_servers_and_preserves_settings(self) -> None:
        claudius = os.environ.get("CLAUDIUS_BIN", "claudius")
        self.run_command([claudius, "config", "sync", "--agent", "opencode"])
        target = self.root / "opencode.json"
        previous = json.loads(target.read_text())
        previous["custom-setting"] = {"preserve": True}
        previous["model"] = "custom/local-model"
        previous["providers"]["llamacpp"]["settings"]["timeout"] = 123456
        previous["mcp"]["enabled"] = True
        previous["mcp"]["legacy-server"] = {"type": "local", "command": ["old"]}
        previous["mcp"]["servers"]["custom-server"] = {
            "type": "remote",
            "url": "https://example.invalid/mcp",
        }
        target.write_text(json.dumps(previous))
        target.chmod(0o600)
        self.sync_opencode()
        self.assert_opencode_servers()
        rendered = json.loads(target.read_text())
        self.assertEqual(rendered["custom-setting"], previous["custom-setting"])
        self.assertEqual(
            {key: value for key, value in rendered.items() if key != "mcp"},
            {key: value for key, value in previous.items() if key != "mcp"},
        )
        self.assertEqual(
            rendered["mcp"],
            {"enabled": True, "servers": rendered["mcp"]["servers"]},
        )
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        backups = list(self.root.glob("opencode.json.bak.*"))
        self.assertEqual(len(backups), 1)
        self.assertEqual(json.loads(backups[0].read_text()), previous)
        self.sync_opencode()
        self.assertEqual(len(list(self.root.glob("opencode.json.bak.*"))), 1)
        self.assertEqual(
            json.loads((self.config / "mcpServers.json").read_text())["mcpServers"],
            self.servers,
        )

    def test_opencode_global_sync_honors_config_directory_override(self) -> None:
        directory = self.root / "custom opencode"
        self.env["OPENCODE_CONFIG_DIR"] = str(directory)
        self.sync_opencode("--global")
        rendered = json.loads((directory / "opencode.json").read_text())
        self.assertEqual(
            set(rendered["mcp"]["servers"]),
            {"playwright", "chrome-devtools", "github"},
        )
        self.assertFalse((self.root / "opencode.json").exists())

    def test_opencode_failed_sync_keeps_existing_target(self) -> None:
        target = self.root / "opencode.json"
        original = '{"custom-setting": "keep me"}'
        target.write_text(original)
        del self.servers["github"]
        (self.config / "mcpServers.json").write_text(
            json.dumps({"mcpServers": self.servers}),
        )
        with self.assertRaises(subprocess.CalledProcessError):
            self.sync_opencode()
        self.assertEqual(target.read_text(), original)
        self.assertEqual(list(self.root.glob("opencode.json.bak.*")), [])
        self.assertEqual(list(self.root.glob(".claudius-opencode.*")), [])


class AgentPermissionTests(unittest.TestCase):
    setUp = McpRegressionTests.setUp
    run_command = McpRegressionTests.run_command
    sync_opencode = McpRegressionTests.sync_opencode

    def test_opencode_github_permissions_use_last_matching_rule(self) -> None:
        self.sync_opencode()
        rules = json.loads((self.root / "opencode.json").read_text())["permissions"]

        def effect(action: str) -> str | None:
            return next(
                (
                    rule["effect"]
                    for rule in reversed(rules)
                    if rule["resource"] == "*" and fnmatchcase(action, rule["action"])
                ),
                None,
            )

        self.assertEqual(effect("github_pull_request_read"), "allow")
        self.assertEqual(effect("github_create_pull_request"), "allow")
        self.assertIsNone(effect("playwright_browser_navigate"))
        for tool in GITHUB_FILE_WRITES:
            self.assertEqual(effect(f"github_{tool}"), "deny")

    def test_automatic_toolchain_is_consistent(self) -> None:
        # Read the literal tool union without executing the Starlark policy.
        rules = ast.parse((SOURCE / "codex.rules").read_text())
        first = rules.body[0].value
        self.assertEqual(first.func.id, "prefix_rule")
        policy = {kw.arg: ast.literal_eval(kw.value) for kw in first.keywords}
        self.assertEqual(policy["decision"], "allow")
        (tools,) = policy["pattern"]
        self.assertTrue(
            {"tree", "echo", "ls", "gh", "grep", "mkdir", "node", "python", "python3"}
            <= set(tools),
        )
        self.assertNotIn("rg", tools)
        agy = json.loads((self.config / "antigravity.settings.json").read_text())
        claude = json.loads((self.config / "claude.settings.json").read_text())
        self.sync_opencode()
        opencode = json.loads((self.root / "opencode.json").read_text())
        shell = {
            rule["resource"]: rule["effect"]
            for rule in opencode["permissions"]
            if rule["action"] == "shell"
        }
        for tool in [*tools, "rg"]:
            with self.subTest(tool=tool):
                self.assertIn(f"command({tool})", agy["permissions"]["allow"])
                self.assertIn(f"Bash({tool}:*)", claude["permissions"]["allow"])
                self.assertEqual(shell[f"{tool} *"], "allow")
        self.assertEqual(shell["*"], "ask")
        for command in ("git push", *INFRA_COMMANDS):
            self.assertEqual(shell[f"{command} *"], "allow")
        self.assertNotIn("Bash(git -C*)", claude["permissions"]["ask"])
        self.assertNotIn("Bash(git -C * push *)", claude["permissions"]["ask"])
        for verb in ("reset", "clean"):
            self.assertIn(f"Bash(git -C * {verb} *)", claude["permissions"]["ask"])
        self.assertNotIn("Bash(git:*)", claude["permissions"]["allow"])
        for exe in ("bash", "/bin/bash"):
            self.assertEqual(shell[f"{exe} -n -- *"], "allow")
            self.assertNotIn(f"{exe} -n *", shell)
            self.assertNotIn(f"{exe} *.sh", shell)
            allows = claude["permissions"]["allow"]
            self.assertIn(f"Bash({exe} -n --:*)", allows)
            self.assertNotIn(f"Bash({exe} -n:*)", allows)
            self.assertNotIn(f"Bash({exe} *.sh)", allows)

    def test_git_guard_distinguishes_flags_from_message_text(self) -> None:
        settings = json.loads((self.config / "claude.settings.json").read_text())
        hook = settings["hooks"]["PreToolUse"][0]
        self.assertEqual(hook["matcher"], "Bash")
        self.assertIn("claude-git-guard.py", hook["hooks"][0]["command"])
        guard = self.config / "bin/claude-git-guard.py"
        cases = {
            "git -C . push origin main --force": "deny",
            "git -C '/tmp/my repo' push origin main -f": "deny",
            "git -C . push -vf origin main": "deny",
            "git push origin +topic:main": "deny",
            "git push origin main --force-with-lease": "deny",
            "git push --mirror": "deny",
            "git -C . reset HEAD --hard": "deny",
            "git -C . clean -fdx": "deny",
            "git -C . clean -xdf": "deny",
            "git clean -d -f -x": "deny",
            "git clean --force -d": "deny",
            "git clean -ndx": None,
            "git -C . commit -m 'fix push --force behavior'": "allow",
            "git -C . commit -m 'reset --hard documentation'": "allow",
            "git push": "allow",
            "git push -u origin docs/example": "allow",
            "git -C . push origin main": "allow",
            "git -C '/tmp/my repo' push --set-upstream origin topic": "allow",
            "git push origin :main": "ask",
            "git push origin main --delete": "ask",
            "cd repo && git push origin :topic": "ask",
            "git -C . push -d origin topic": "ask",
            "git -C . push --prune origin": "ask",
            "git push origin main --receive-pack=other": "ask",
            "git -C . reset HEAD": "ask",
            "git -C . clean -n": "ask",
            "git -C . status && git -C . push": "ask",
            "git -C . status | bash": "ask",
            "git -C . diff > file": "ask",
            "git -C . -c key=value status": "ask",
            "git -C . status $(echo test)": "ask",
            "git -C '/tmp/my repo' worktree list": "allow",
            "git -C ~/src verify-commit HEAD": "allow",
            "git -C ./repo status --short": "allow",
        }
        for command, expected in cases.items():
            with self.subTest(command=command):
                response = subprocess.run(
                    [sys.executable, "-I", str(guard)],
                    input=json.dumps({"tool_input": {"command": command}}),
                    capture_output=True,
                    text=True,
                    check=True,
                    timeout=10,
                )
                output = json.loads(response.stdout or "{}")
                detail = output.get("hookSpecificOutput", {})
                self.assertEqual(detail.get("permissionDecision"), expected)

    def test_codex_permission_hook_limits_grants_to_literal_requests(self) -> None:
        settings = tomllib.loads((self.config / "codex.settings.toml").read_text())
        hook = settings["hooks"]["PermissionRequest"][0]
        self.assertEqual(hook["matcher"], "^Bash$")
        self.assertIn("claude-git-guard.py", hook["hooks"][0]["command"])
        cases = {
            "git -C '/tmp/my repo' diff --stat": "allow",
            "git -C ~/src status --short": "allow",
            "git -C . log --oneline -n 2": "allow",
            "git -C . worktree list --porcelain": "allow",
            "git push": "allow",
            "git push -u origin docs/example": "allow",
            "git -C . push origin status": "allow",
            "git -C '/tmp/my repo' push --set-upstream origin topic": "allow",
            "git push origin topic --force": None,
            "git -C . push --force-with-lease origin topic": None,
            "git push -uf origin topic": None,
            "git push origin +topic:main": None,
            "git push origin :topic": None,
            "git push --delete origin main": None,
            "git push --mirror": None,
            "git -C . push origin topic --prune": None,
            "git push origin topic --receive-pack=other": None,
            "git push origin topic && echo more": None,
            "git -C . -c alias.test=other status": None,
            "git -C '$directory' status": None,
            "git -C . fetch --upload-pack=other": None,
            "git -C . diff --output=file": None,
            "git -C . status && git push": None,
            "git -C . status\ngit push": None,
            "git -C . status '": None,
            "git -C . clean -fd": None,
            "git -C . reset --hard": None,
            "rg --files": "allow",
            "rg -n word src": "allow",
            "rg --pre other word": None,
            "rg -n --pre=other word": None,
        }
        for command, expected in cases.items():
            with self.subTest(command=command):
                event = {
                    "hook_event_name": "PermissionRequest",
                    "tool_name": "Bash",
                    "tool_input": {"command": command},
                }
                response = subprocess.run(
                    ["bash", "-c", hook["hooks"][0]["command"]],
                    env=self.env,
                    input=json.dumps(event),
                    capture_output=True,
                    text=True,
                    check=True,
                    timeout=10,
                )
                detail = json.loads(response.stdout or "{}").get(
                    "hookSpecificOutput",
                    {},
                )
                self.assertEqual(detail.get("decision", {}).get("behavior"), expected)

    def test_agy_git_and_aws_rules(self) -> None:
        settings = json.loads((self.config / "antigravity.settings.json").read_text())
        self.assertTrue(settings["enableTerminalSandbox"])
        self.assertEqual(settings["toolPermission"], "proceed-in-sandbox")
        cases = {
            "git -C ~/src status --short": "allow",
            "git -C '/tmp/my repo' fetch origin": "allow",
            "git -C 'dir -c setting' status": None,
            "git -C '$variable' status": None,
            "git -C -arg status": None,
            "git -C /tmp/repo commit -m change": "allow",
            "git -C /tmp/repo push origin main": "allow",
            "git push": "allow",
            "git -C '/tmp/my repo' push -u origin docs/example": "allow",
            "git -C -arg push origin topic": None,
            "git -C '$directory' push origin topic": None,
            "git -C /tmp/repo reset --hard": "ask",
            "git -C /tmp/repo clean -fd": "ask",
            "git -C . worktree list --porcelain": "allow",
            "git -C . worktree remove old": None,
            "git -C . verify-commit HEAD": "allow",
            "git -C . -c key=value status": None,
            "git -C . push origin status": "allow",
            "node /tmp/example.mjs": "allow",
            "python -c 'print(1)'": "allow",
            "python3 script.py": "allow",
            "nodejs -v": None,
            "python-config --help": None,
            "tofu destroy": None,
            "terraform state rm example": None,
            "terragrunt run --all destroy": None,
            "gh pr list": "allow",
            "mkdir -p some/directory": "allow",
            "ls -lah": "allow",
            "grep -n word file": "allow",
            "rg --files": "allow",
            "rg -n word src": "allow",
            "ghx pr list": None,
            "mkdirx": None,
            "aws sts get-caller-identity": "allow",
            "aws s3 ls": "allow",
            "aws --profile dev --region us-west-2 ec2 describe-instances": "allow",
            "aws iam list-roles": "allow",
            "aws --profile describe-test ec2 help": None,
            "aws --region '$variable' ec2 describe-instances": None,
            "aws s3 rm s3://example/file": None,
            "aws --profile dev ec2 terminate-instances": None,
            "bash -n -- check.sh": "allow",
            "/bin/bash -- scripts/check.sh": "allow",
            "bash -n check.sh": None,
            "/bin/bash scripts/check.sh": None,
            "bash -c anything": None,
            "lsblk": None,
        }
        for command, expected in cases.items():
            with self.subTest(command=command):
                decision = agy_decision(settings["permissions"], command)
                self.assertEqual(decision, expected)

    def test_codex_prefixes_only_grant_selected_infra_actions(self) -> None:
        rules = ast.parse((SOURCE / "codex.rules").read_text())
        patterns = []
        for entry in rules.body:
            policy = {kw.arg: ast.literal_eval(kw.value) for kw in entry.value.keywords}
            if policy["decision"] == "allow":
                patterns.append(policy["pattern"])
        self.assertIn([list(INFRA_TOOLS), ["plan", "apply"]], patterns)
        for pattern in patterns:
            tools = pattern[0] if isinstance(pattern[0], list) else [pattern[0]]
            self.assertNotIn("git", tools)
            if set(tools).intersection(INFRA_TOOLS):
                self.assertEqual(pattern[1:], [["plan", "apply"]])

    def test_push_argument_boundaries(self) -> None:
        agy = json.loads((self.config / "antigravity.settings.json").read_text())
        self.sync_opencode()
        rules = json.loads((self.root / "opencode.json").read_text())["permissions"]
        cases = {
            "": "allow",
            "origin docs/topic": "allow",
            "-u origin main": "allow",
            "--set-upstream origin topic": "allow",
            "--force origin main": "ask",
            "--force-with-lease=main:abc origin main": "ask",
            "-vf origin main": "ask",
            "origin main -f": "ask",
            "origin main --force-with-lease": "ask",
            "origin main other": "ask",
            "-u origin main --delete": "ask",
            "--set-upstream origin topic --force": "ask",
            "origin --delete main": "ask",
            "-d origin main": "ask",
            "origin :main": "ask",
            "-u origin :main": "ask",
            "origin +topic:main": "ask",
            "origin HEAD:main": "ask",
            "ext::other main": "ask",
            "-u origin +topic": "ask",
            "--mirror": "ask",
            "--prune origin": "ask",
            "origin topic --no-verify": "ask",
        }
        for git in ("git", "git -C /tmp/repo"):
            for args, expected in cases.items():
                command = f"{git} push {args}".rstrip()
                with self.subTest(command=command):
                    actual = agy_decision(agy["permissions"], command)
                    self.assertEqual(actual, expected)
                    self.assertEqual(opencode_shell_decision(rules, command), expected)

    def test_opencode_replaces_only_managed_push_deny(self) -> None:
        directory = self.root / "opencode"
        directory.mkdir()
        self.env["OPENCODE_CONFIG_DIR"] = str(directory)
        target = directory / "opencode.json"
        old = [
            {"action": "shell", "resource": "uv run pytest *", "effect": "allow"},
            {"action": "shell", "resource": "git push *", "effect": "deny"},
            {"action": "shell", "resource": "git reset --hard *", "effect": "deny"},
        ]
        for extra, expected in (([], "allow"), ([old[1]], "deny")):
            target.write_text(json.dumps({"permissions": old + extra}))
            self.sync_opencode("--global", "--sync-permissions")
            rules = json.loads(target.read_text())["permissions"]
            self.assertEqual(opencode_shell_decision(rules, "git push"), expected)
            self.assertEqual(opencode_shell_decision(rules, "git reset --hard"), "deny")
            for command in (
                "git -C . -c alias.x=other push origin main",
                "git -C . commit -m 'fix push behavior'",
                "git -C . reset --hard push origin main",
                "terraform destroy",
                "nodejs test",
            ):
                self.assertEqual(opencode_shell_decision(rules, command), "ask")
            self.sync_opencode("--global", "--sync-permissions")
            self.assertEqual(json.loads(target.read_text())["permissions"], rules)

    def test_opencode_permission_sync_keeps_local_exceptions_last(self) -> None:
        directory = self.root / "opencode"
        directory.mkdir()
        self.env["OPENCODE_CONFIG_DIR"] = str(directory)
        target = directory / "opencode.json"
        local = {"action": "shell", "resource": "gh *", "effect": "ask"}
        old = {"action": "shell", "resource": "bash *.sh", "effect": "allow"}
        previous = {"model": "local/model", "permissions": [old, local]}
        target.write_text(json.dumps(previous))
        self.sync_opencode("--global", "--sync-permissions")
        current = target.read_bytes()
        rendered = json.loads(current)
        self.assertEqual(rendered["model"], "local/model")
        self.assertEqual(rendered["permissions"][-1], local)
        self.assertNotIn(old, rendered["permissions"])
        self.assertIn(
            {"action": "shell", "resource": "tree *", "effect": "allow"},
            rendered["permissions"],
        )
        self.sync_opencode("--global", "--sync-permissions")
        self.assertEqual(target.read_bytes(), current)
        self.assertEqual(len(list(directory.glob("opencode.json.bak.*"))), 1)

    def test_opencode_retires_previous_directory_and_script_globs(self) -> None:
        directory = self.root / "opencode"
        directory.mkdir()
        self.env["OPENCODE_CONFIG_DIR"] = str(directory)
        target = directory / "opencode.json"
        verbs = ("status", "diff", "log", "fetch", "commit", "show", "rev-parse")
        grants = [f"git -C * {verb} *" for verb in verbs]
        for shell in ("bash", "/bin/bash"):
            grants.extend([f"{shell} *.sh", f"{shell} -n *"])
        old = [
            {"action": "shell", "resource": resource, "effect": "allow"}
            for resource in grants
        ]
        old.extend(
            {
                "action": "shell",
                "resource": f"git -C * {verb} *",
                "effect": "deny",
            }
            for verb in ("push", "reset --hard")
        )
        local = {"action": "shell", "resource": "gh issue *", "effect": "deny"}
        target.write_text(json.dumps({"permissions": [*old, local]}))
        self.sync_opencode("--global", "--sync-permissions")
        rules = json.loads(target.read_text())["permissions"]
        self.assertEqual(rules[-1], local)
        self.assertFalse(any(rule in rules for rule in old))
        message = "git -C . commit -m 'fix push behavior'"
        matches = [
            rule["effect"]
            for rule in rules
            if rule["action"] == "shell" and fnmatchcase(message, rule["resource"])
        ]
        self.assertEqual(matches[-1], "ask")


class CodexCloudflareLauncherTests(unittest.TestCase):
    setUp = McpRegressionTests.setUp
    run_command = McpRegressionTests.run_command

    def launcher(self) -> list[str]:
        return ["bash", str(self.config / "bin/codex-cloudflare")]

    def _install_cloudflare_mocks(self) -> Path:
        mock_bin = self.root / "cloudflare mock bin"
        mock_bin.mkdir()
        capture = self.root / "cloudflare capture.jsonl"
        stub = (
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "PREFIXES = ('CLAUDIUS_SECRET_', 'CF_AIG_', 'OPENAI_API_KEY')\n"
            "from pathlib import Path\n"
            "name = Path(sys.argv[0]).name\n"
            "record = {'command': name, 'argv': sys.argv[1:], "
            "'env': {k: v for k, v in os.environ.items() "
            "if k.startswith(PREFIXES)}}\n"
            "with Path(os.environ['CF_TEST_CAPTURE']).open('a') as f:\n"
            "    f.write(json.dumps(record) + '\\n')\n"
            "if name == 'claudius':\n"
            "    values = json.loads(os.environ['CF_TEST_VALUES'])\n"
            "    refs = [k for k in os.environ if k.startswith('CLAUDIUS_SECRET_')]\n"
            "    for key in refs:\n"
            "        name = key.removeprefix('CLAUDIUS_SECRET_')\n"
            "        os.environ[name] = values.get(os.environ[key], 'unresolved')\n"
            "    os.execvpe(sys.argv[4], sys.argv[4:], os.environ)\n"
        )
        for name in ("claudius", "codex"):
            path = mock_bin / name
            path.write_text(stub)
            path.chmod(0o700)
        self.env |= {
            "PATH": f"{mock_bin}:{os.environ['PATH']}",
            "CF_TEST_CAPTURE": str(capture),
            "CF_TEST_VALUES": json.dumps(
                {
                    f"{ITEM}/Account ID": "fixtureaccount0",
                    f"{ITEM}/Gateway ID": "fixture-gateway",
                    f"{ITEM}/credential": "fixture-token",
                },
            ),
            "CLAUDIUS_1PASSWORD_VAULT": "Fixture",
            "CLAUDIUS_SECRET_GITHUB_TOKEN": "op://unneeded/github",
            "CF_AIG_ACCOUNT_ID": "stale-account",
        }
        for name in ("CF_AIG_GATEWAY_ID", "CF_AIG_TOKEN", "OPENAI_API_KEY"):
            self.env.pop(name, None)
        for suffix in ("ACCOUNT_ID", "GATEWAY_ID", "TOKEN"):
            self.env.pop(f"CLAUDIUS_SECRET_CF_AIG_{suffix}", None)
        self.env.pop("CLAUDIUS_SECRET_OPENAI_API_KEY", None)
        return capture

    def test_tracked_codex_settings_hold_no_gateway_account(self) -> None:
        settings = tomllib.loads((SOURCE / "codex.settings.toml").read_text())
        base_url = settings["model_providers"]["cloudflare_openai"]["base_url"]
        host = base_url.split("/")[2]
        self.assertTrue(host.endswith(".invalid"), base_url)

    def test_cloudflare_launch_resolves_endpoint_through_claudius(self) -> None:
        capture = self._install_cloudflare_mocks()
        self.run_command([*self.launcher(), "exec", "prompt with spaces"])
        calls = [json.loads(line) for line in capture.read_text().splitlines()]
        self.assertEqual([call["command"] for call in calls], ["claudius", "codex"])
        secrets, session = calls
        self.assertEqual(
            secrets["env"],
            {
                "CLAUDIUS_SECRET_CF_AIG_ACCOUNT_ID": (
                    "op://Fixture/CLOUDFLARE AI Gateway/Account ID"
                ),
                "CLAUDIUS_SECRET_CF_AIG_GATEWAY_ID": (
                    "op://Fixture/CLOUDFLARE AI Gateway/Gateway ID"
                ),
                "CLAUDIUS_SECRET_CF_AIG_TOKEN": (
                    "op://Fixture/CLOUDFLARE AI Gateway/credential"
                ),
            },
        )
        self.assertEqual(
            session["argv"],
            [
                "-c",
                (
                    'model_providers.cloudflare_openai.base_url="https://'
                    'gateway.ai.cloudflare.com/v1/fixtureaccount0/fixture-gateway/openai"'
                ),
                "--profile",
                "cloudflare",
                "exec",
                "prompt with spaces",
            ],
        )
        self.assertEqual(session["env"].get("CF_AIG_TOKEN"), "fixture-token")
        self.assertNotIn("CF_AIG_ACCOUNT_ID", session["env"])
        self.assertNotIn("fixture-token", json.dumps(session["argv"]))

    def test_cloudflare_launch_rejects_bad_references_and_values(self) -> None:
        capture = self._install_cloudflare_mocks()
        for name, value in (
            ("CLAUDIUS_SECRET_CF_AIG_ACCOUNT_ID", "raw-account-id"),
            ("CLAUDIUS_SECRET_CF_AIG_TOKEN", "op://first/x\nop://second/x"),
        ):
            with self.subTest(name=name):
                env = dict(self.env)
                self.env[name] = value
                with self.assertRaises(subprocess.CalledProcessError):
                    self.run_command(self.launcher())
                self.assertFalse(capture.exists())
                self.env = env
        values = json.loads(self.env["CF_TEST_VALUES"])
        for bad in ("acct/../x", "", "a b"):
            with self.subTest(account=bad):
                values[f"{ITEM}/Account ID"] = bad
                self.env["CF_TEST_VALUES"] = json.dumps(values)
                capture.unlink(missing_ok=True)
                with self.assertRaises(subprocess.CalledProcessError) as failure:
                    self.run_command(self.launcher())
                self.assertIn("valid CF_AIG_ACCOUNT_ID", failure.exception.stderr)
                lines = capture.read_text().splitlines()
                commands = [json.loads(line)["command"] for line in lines]
                self.assertEqual(commands, ["claudius"])


class AgentConfigSyncTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="codex config ", dir=Path.home())
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)

    @staticmethod
    def _sync_agent_config(source: Path, target: Path) -> None:
        subprocess.run(
            [
                sys.executable,
                str(SOURCE / "bin/sync-agent-config.py"),
                str(source),
                str(target),
            ],
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )

    def test_global_render_replaces_stale_approvals_and_converges(self) -> None:
        config = self.root / ".config/claudius"
        config.mkdir(parents=True)
        for name in (
            "antigravity.settings.json",
            "claude.settings.json",
            "codex.settings.toml",
            "mcpServers.json",
        ):
            shutil.copy2(SOURCE / name, config / name)
        for agent in ("antigravity", "claude-code", "codex"):
            subprocess.run(
                [
                    os.environ.get("CLAUDIUS_BIN", "claudius"),
                    "config",
                    "sync",
                    "--global",
                    "--agent",
                    agent,
                ],
                cwd=self.root,
                env=os.environ
                | {
                    "HOME": str(self.root),
                    "XDG_CONFIG_HOME": str(config.parent),
                },
                capture_output=True,
                timeout=30,
                check=True,
            )
        for relative in (
            ".gemini/antigravity-cli/settings.json",
            ".claude/settings.json",
            ".codex/config.toml",
            ".gemini/config/mcp_config.json",
            ".claude.json",
        ):
            with self.subTest(relative=relative):
                self._check_installed_config(self.root / relative)

    def _check_installed_config(self, source: Path) -> None:
        target = self.root / "installed" / source.relative_to(self.root)
        target.parent.mkdir(parents=True, exist_ok=True)
        if source.suffix == ".toml":
            parse = tomllib.loads
            target.write_text('[projects.local]\ntrust_level = "trusted"\n')
        else:
            parse = json.loads
            target.write_text(
                json.dumps({
                    "trustedWorkspaces": ["local"],
                    "permissions": {"allow": ["stale"], "ask": ["*"]},
                    "mcpServers": {"github": {"command": "stale"}, "local": {}},
                }),
            )
        self._sync_agent_config(source, target)
        state = target.with_name(target.name + ".managed.json")
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        result = parse(target.read_text(encoding="utf-8"))
        managed = parse(source.read_text(encoding="utf-8"))
        if source.suffix == ".toml":
            self.assertEqual(result["projects"]["local"]["trust_level"], "trusted")
            self.assertIn("PermissionRequest", result["hooks"])
            self.assertEqual(result["mcp_servers"], managed["mcp_servers"])
        else:
            self.assertEqual(result["trustedWorkspaces"], ["local"])
            self.assertNotIn(
                "trustedWorkspaces",
                json.loads(state.read_text())["managed"],
            )
            if "permissions" in managed:
                self.assertEqual(result["permissions"], managed["permissions"])
            if "mcpServers" in managed:
                self.assertEqual(
                    result["mcpServers"],
                    managed["mcpServers"] | {"local": {}},
                )
        before = [path.stat().st_mtime_ns for path in (target, state)]
        self._sync_agent_config(source, target)
        self.assertEqual([path.stat().st_mtime_ns for path in (target, state)], before)

    def test_removed_json_rules_and_servers_are_retired(self) -> None:
        target = self.root / "settings.json"
        source = self.root / "managed.json"
        target.write_text('{"model":"local","mcpServers":{"custom":{}}}')
        source.write_text('{"permissions":{"allow":["old"]},"mcpServers":{"old":{}}}')
        self._sync_agent_config(source, target)
        source.write_text('{"permissions":{"ask":["new"]}}')
        self._sync_agent_config(source, target)
        self.assertEqual(
            json.loads(target.read_text()),
            {
                "permissions": {"ask": ["new"]},
                "model": "local",
                "mcpServers": {"custom": {}},
            },
        )

    def test_codex_rules_are_regular_files_in_both_homes(self) -> None:
        source = self.root / "hash-codex.rules"
        source.write_bytes((SOURCE / "codex.rules").read_bytes())
        for home in (".codex", ".codex-api"):
            directory = self.root / home / "rules"
            directory.mkdir(parents=True)
            manual = directory / "default.rules"
            manual.write_text("# Personal approvals\n")
            target = directory / "claudius.rules"
            target.symlink_to(
                f"/nix/store/hash-home-manager-files/{home}/rules/claudius.rules",
            )
            self._sync_agent_config(source, target)
            with os.scandir(directory) as entries:
                regular = {e.name for e in entries if e.is_file(follow_symlinks=False)}
            self.assertEqual(regular, {"default.rules", "claudius.rules"})
            self.assertEqual(target.read_bytes(), source.read_bytes())
            stamp = target.stat().st_ino
            self._sync_agent_config(source, target)
            self.assertEqual(target.stat().st_ino, stamp)
            self.assertEqual(manual.read_text(), "# Personal approvals\n")

    def test_codex_rules_preserve_unmanaged_file(self) -> None:
        target = self.root / "claudius.rules"
        target.write_text("# Personal rules\n")
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_agent_config(SOURCE / "codex.rules", target)
        self.assertEqual(target.read_text(), "# Personal rules\n")

    def test_codex_config_sync_replaces_store_link_and_preserves_trust(self) -> None:
        source = self.root / "managed profile.toml"
        source.write_text(
            "daybreak = true\n[features]\napi_key_cyber_access_programs = true\n",
        )
        source.chmod(0o400)
        original = source.read_bytes()
        target = self.root / "api home/daybreak.config.toml"
        target.parent.mkdir()
        target.symlink_to(source)

        self._sync_agent_config(source, target)
        self.assertFalse(target.is_symlink())
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        self.assertEqual(source.read_bytes(), original)
        with target.open("a") as stream:
            stream.write('\n[projects."/fixture/project"]\ntrust_level = "trusted"\n')
        source.chmod(0o600)
        source.write_text(
            "daybreak = false\n[features]\napi_key_cyber_access_programs = true\n",
        )

        self._sync_agent_config(source, target)
        settings = tomllib.loads(target.read_text())
        self.assertFalse(settings["daybreak"])
        self.assertTrue(settings["features"]["api_key_cyber_access_programs"])
        self.assertEqual(
            settings["projects"]["/fixture/project"]["trust_level"],
            "trusted",
        )
        self.assertNotIn("mcp_servers", settings)

    def test_daybreak_sync_removes_only_the_inherited_aws_approval(self) -> None:
        source = SOURCE / "codex-profiles/openai-daybreak.config.toml"
        target = self.root / "daybreak.config.toml"
        aws_docs = "mcp_servers.awslabs_aws-documentation-mcp-server"
        approval = f'[{aws_docs}.tools.read_documentation]\napproval_mode = "approve"\n'
        target.write_text(
            '[projects."/fixture/project"]\ntrust_level = "trusted"\n'
            '[mcp_servers.local]\ncommand = "local-command"\n' + approval,
        )
        self._sync_agent_config(source, target)
        first = target.read_bytes()
        self._sync_agent_config(source, target)
        self.assertEqual(target.read_bytes(), first)
        settings = tomllib.loads(target.read_text())
        self.assertEqual(
            settings["mcp_servers"],
            {"local": {"command": "local-command"}},
        )
        self.assertEqual(
            settings["projects"]["/fixture/project"]["trust_level"],
            "trusted",
        )

        for extra in (
            f'[{aws_docs}]\ncommand = "custom-command"\n',
            f'[{aws_docs}.tools.search_documentation]\napproval_mode = "prompt"\n',
        ):
            with self.subTest(extra=extra):
                target.write_text(extra + approval)
                original = tomllib.loads(target.read_text())["mcp_servers"]
                self._sync_agent_config(source, target)
                self.assertEqual(
                    tomllib.loads(target.read_text())["mcp_servers"],
                    original,
                )

    def test_codex_config_sync_seeds_missing_file(self) -> None:
        source = self.root / "managed api.toml"
        source.write_text('model_provider = "openai"\nforced_login_method = "api"\n')
        target = self.root / "new api home/config.toml"
        self._sync_agent_config(source, target)
        self.assertFalse(target.is_symlink())
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        self.assertEqual(
            tomllib.loads(target.read_text()),
            tomllib.loads(source.read_text()),
        )
        state = target.with_name(target.name + ".managed.json")
        self.assertEqual(state.stat().st_mode & 0o777, 0o600)
        self.assertEqual(
            json.loads(state.read_text())["managed"],
            tomllib.loads(source.read_text()),
        )

    def test_removed_managed_leaves_preserve_local_trust_and_ui(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "old-model"\n[features]\nmanaged_flag = true\n')
        self._sync_agent_config(source, target)
        target.write_text(
            'model = "local-override"\n'
            "[features]\nmanaged_flag = false\nlocal_flag = true\n"
            '[projects."/fixture/project"]\ntrust_level = "trusted"\n'
            "[tui]\nnotifications = false\n",
        )
        source.write_text('model = "new-model"\n')
        self._sync_agent_config(source, target)
        settings = tomllib.loads(target.read_text())
        self.assertEqual(settings["model"], "new-model")
        self.assertEqual(settings["features"], {"local_flag": True})
        self.assertEqual(
            settings["projects"]["/fixture/project"]["trust_level"],
            "trusted",
        )
        self.assertFalse(settings["tui"]["notifications"])
        source.write_text("")
        self._sync_agent_config(source, target)
        self.assertNotIn("model", tomllib.loads(target.read_text()))

    def test_removed_servers_and_transport_changes_preserve_local_server(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text(
            '[mcp_servers.retired]\ncommand = "retired"\n'
            '[mcp_servers.browser]\ncommand = "browser"\nargs = ["--old"]\n',
        )
        self._sync_agent_config(source, target)
        with target.open("a") as stream:
            stream.write('[mcp_servers.local]\ncommand = "local-command"\n')
        source.write_text(
            '[mcp_servers.browser]\nurl = "https://example.invalid/mcp"\n',
        )
        self._sync_agent_config(source, target)
        self.assertEqual(
            tomllib.loads(target.read_text())["mcp_servers"],
            {
                "browser": {"url": "https://example.invalid/mcp"},
                "local": {"command": "local-command"},
            },
        )

    def test_provider_definitions_are_replaced_and_removed(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text(
            '[model_providers.gateway]\nbase_url = "https://old.invalid"\n'
            '[model_providers.gateway.env_http_headers]\nold_header = "OLD_ENV"\n'
            '[model_providers.retired]\nbase_url = "https://retired.invalid"\n',
        )
        self._sync_agent_config(source, target)
        with target.open("a") as stream:
            stream.write(
                '[model_providers.local]\nbase_url = "http://localhost:1234"\n',
            )
        source.write_text(
            '[model_providers.gateway]\nbase_url = "https://new.invalid"\n',
        )
        self._sync_agent_config(source, target)
        self.assertEqual(
            tomllib.loads(target.read_text())["model_providers"],
            {
                "gateway": {"base_url": "https://new.invalid"},
                "local": {"base_url": "http://localhost:1234"},
            },
        )

    def test_first_adoption_replaces_conflicting_managed_server_definition(
        self,
    ) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text(
            '[mcp_servers.browser]\nurl = "https://example.invalid/mcp"\n',
        )
        target.write_text(
            '[mcp_servers.browser]\ncommand = "old-browser"\nargs = ["--old"]\n',
        )
        self._sync_agent_config(source, target)
        self.assertEqual(
            tomllib.loads(target.read_text())["mcp_servers"],
            {"browser": {"url": "https://example.invalid/mcp"}},
        )

    def test_pending_sync_recovers_before_or_after_config_replacement(self) -> None:
        for replaced in (False, True):
            with self.subTest(replaced=replaced):
                directory = self.root / str(replaced)
                directory.mkdir()
                source = directory / "managed.toml"
                target = directory / "config.toml"
                source.write_text('model = "final"\n')
                previous = {"old_setting": True}
                pending = {"pending_setting": True}
                target.write_text(
                    ("pending_setting = true\n" if replaced else "old_setting = true\n")
                    + '[projects."/fixture/project"]\ntrust_level = "trusted"\n',
                )
                state = target.with_name(target.name + ".managed.json")
                state.write_text(
                    json.dumps(
                        {"version": 1, "managed": previous, "pending": pending},
                    ),
                )
                self._sync_agent_config(source, target)
                settings = tomllib.loads(target.read_text())
                self.assertEqual(settings["model"], "final")
                self.assertNotIn("old_setting", settings)
                self.assertNotIn("pending_setting", settings)
                self.assertEqual(
                    settings["projects"]["/fixture/project"]["trust_level"],
                    "trusted",
                )
                self.assertEqual(
                    json.loads(state.read_text()),
                    {"version": 1, "managed": {"model": "final"}},
                )

    def test_invalid_input_preserves_config_and_ownership_record(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "managed"\n')
        self._sync_agent_config(source, target)
        state = target.with_name(target.name + ".managed.json")
        original = target.read_bytes()
        original_state = state.read_bytes()
        source.write_text("[invalid\n")
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_agent_config(source, target)
        self.assertEqual(target.read_bytes(), original)
        self.assertEqual(state.read_bytes(), original_state)
        source.write_text('model = "changed"\n')
        state.write_text("invalid json")
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_agent_config(source, target)
        self.assertEqual(target.read_bytes(), original)
        self.assertEqual(state.read_text(), "invalid json")
        self.assertEqual(list(self.root.glob(".claudius-config.*")), [])

    def test_initial_adoption_and_repeated_sync_preserve_local_additions(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "managed"\n')
        target.write_text('model = "old"\nlocal_setting = "keep"\n')
        self._sync_agent_config(source, target)
        first = target.read_bytes()
        self._sync_agent_config(source, target)
        self.assertEqual(target.read_bytes(), first)
        self.assertEqual(
            tomllib.loads(target.read_text()),
            {"model": "managed", "local_setting": "keep"},
        )

    def test_codex_config_sync_failure_leaves_existing_file_intact(self) -> None:
        source = self.root / "invalid managed.toml"
        source.write_text("[invalid\n")
        original = self.root / "original.toml"
        original.write_text('[projects."/fixture/project"]\ntrust_level = "trusted"\n')
        target = self.root / "config.toml"
        target.symlink_to(original)
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_agent_config(source, target)
        self.assertTrue(target.is_symlink())
        self.assertEqual(target.read_bytes(), original.read_bytes())
        self.assertEqual(list(self.root.glob(".claudius-config.*")), [])


class LegacyAntigravitySkillRetirementTests(unittest.TestCase):
    MANIFEST = ".claudius-managed-files.json"
    CLAUDIUS_NIX = (
        Path(__file__).resolve().parents[1]
        / "config/home-manager/programs/claudius.nix"
    )

    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="antigravity-retire-")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.legacy = self.root / ".gemini/skills"
        self.current = self.root / ".gemini/config/skills"
        self.archive = self.root / ".local/state/claudius/retired-antigravity-skills"

    @staticmethod
    def _write_manifest(directory: Path, managed_files: list[str]) -> None:
        directory.mkdir(parents=True, exist_ok=True)
        (directory / LegacyAntigravitySkillRetirementTests.MANIFEST).write_text(
            json.dumps({"version": 1, "managed_files": managed_files}),
            encoding="utf-8",
        )

    @staticmethod
    def _write_file(root: Path, relative: str, content: str) -> Path:
        path = root / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
        return path

    def _run_retire(
        self,
        *,
        legacy: Path | None = None,
        current: Path | None = None,
        archive: Path | None = None,
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [
                sys.executable,
                "-B",
                str(SOURCE / "bin/retire-legacy-antigravity-skills.py"),
                "--legacy-dir",
                str(legacy or self.legacy),
                "--current-dir",
                str(current or self.current),
                "--archive-root",
                str(archive or self.archive),
            ],
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )

    def _seed_mixed_legacy_tree(self) -> tuple[list[str], dict[str, str]]:
        managed = [
            "setup-biome/SKILL.md",
            "setup-biome/assets/biome.json.template",
            "setup-haskell-lint/SKILL.md",
            "setup-haskell-lint/assets/.hlint.yaml.template",
            "setup-tofu-project/SKILL.md",
        ]
        for rel in managed:
            self._write_file(self.legacy, rel, f"legacy:{rel}\n")
        (self.legacy / "setup-tofu-project/SKILL.md").chmod(0o444)
        self._write_manifest(self.legacy, managed)

        unmanaged = {
            "README.local.md": "keep top-level\n",
            "custom-skill/SKILL.md": "keep custom skill\n",
            "setup-biome/local-note.md": "keep note inside managed dir\n",
        }
        for rel, body in unmanaged.items():
            self._write_file(self.legacy, rel, body)

        self._write_file(self.current, "setup-tofu-project/SKILL.md", "current\n")
        self._write_manifest(self.current, ["setup-tofu-project/SKILL.md"])
        return managed, unmanaged

    def test_retires_only_managed_files_preserves_unmanaged_and_is_idempotent(
        self,
    ) -> None:
        managed, unmanaged = self._seed_mixed_legacy_tree()
        codex_skill = self._write_file(
            self.root / ".codex/skills",
            "playwright/SKILL.md",
            "keep codex\n",
        )
        prior_retired = self._write_file(
            self.archive,
            "retired-prior/setup-biome/SKILL.md",
            "previous retired content\n",
        )

        self._run_retire()

        for rel in managed:
            self.assertFalse((self.legacy / rel).exists())
        self.assertFalse((self.legacy / self.MANIFEST).exists())
        self.assertFalse((self.legacy / "setup-haskell-lint").exists())
        self.assertFalse((self.legacy / "setup-tofu-project").exists())
        self.assertFalse((self.legacy / "setup-biome/assets").exists())
        for rel, body in unmanaged.items():
            self.assertEqual((self.legacy / rel).read_text(encoding="utf-8"), body)
        self.assertEqual(codex_skill.read_text(encoding="utf-8"), "keep codex\n")
        self.assertEqual(
            prior_retired.read_text(encoding="utf-8"),
            "previous retired content\n",
        )

        batches = [p for p in self.archive.iterdir() if p.name != "retired-prior"]
        self.assertEqual(len(batches), 1)
        batch = batches[0]
        for rel in managed:
            self.assertEqual(
                (batch / rel).read_text(encoding="utf-8"),
                f"legacy:{rel}\n",
            )
        archived_manifest = json.loads((batch / self.MANIFEST).read_text("utf-8"))
        self.assertEqual(archived_manifest["managed_files"], managed)

        # Second activation moves nothing and creates no new archive batch.
        self._run_retire()
        self.assertEqual(
            sorted(p.name for p in self.archive.iterdir()),
            sorted(["retired-prior", batch.name]),
        )

    def test_reappearing_legacy_manifest_does_not_overwrite_prior_archive(
        self,
    ) -> None:
        self._write_file(self.current, "a/SKILL.md", "current\n")
        self._write_manifest(self.current, ["a/SKILL.md"])

        for content in ("first legacy\n", "second legacy\n"):
            self._write_file(self.legacy, "old/SKILL.md", content)
            self._write_manifest(self.legacy, ["old/SKILL.md"])
            self._run_retire()
            self.assertFalse(self.legacy.exists())

        batches = sorted(self.archive.iterdir())
        self.assertEqual(len(batches), 2)
        contents = sorted(
            (batch / "old/SKILL.md").read_text(encoding="utf-8") for batch in batches
        )
        self.assertEqual(contents, ["first legacy\n", "second legacy\n"])

    def _run_retire_failing_after_first_move(self) -> subprocess.CompletedProcess[str]:
        runner = (
            "import importlib.util, shutil, sys\n"
            "from pathlib import Path\n"
            "spec = importlib.util.spec_from_file_location('retire', sys.argv[1])\n"
            "mod = importlib.util.module_from_spec(spec)\n"
            "spec.loader.exec_module(mod)\n"
            "real_move = shutil.move\n"
            "calls = 0\n"
            "def flaky_move(src, dst):\n"
            "    global calls\n"
            "    calls += 1\n"
            "    if calls == 2:\n"
            "        raise OSError('simulated failure after first file')\n"
            "    return real_move(src, dst)\n"
            "mod.shutil.move = flaky_move\n"
            "mod.retire_legacy_skills("
            "Path(sys.argv[2]), Path(sys.argv[3]), Path(sys.argv[4]))\n"
        )
        return subprocess.run(
            [
                sys.executable,
                "-B",
                "-c",
                runner,
                str(SOURCE / "bin/retire-legacy-antigravity-skills.py"),
                str(self.legacy),
                str(self.current),
                str(self.archive),
            ],
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
            env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
        )

    def test_resumes_interrupted_batch_after_mid_move_failure(self) -> None:
        self._write_file(self.current, "a/SKILL.md", "current\n")
        self._write_manifest(self.current, ["a/SKILL.md"])
        self._write_file(self.legacy, "a/SKILL.md", "legacy-a\n")
        self._write_file(self.legacy, "b/SKILL.md", "legacy-b\n")
        self._write_manifest(self.legacy, ["a/SKILL.md", "b/SKILL.md"])
        unmanaged = self._write_file(self.legacy, "custom/SKILL.md", "keep\n")
        prior = self._write_file(
            self.archive,
            "retired-prior/a/SKILL.md",
            "prior archive\n",
        )

        failed = self._run_retire_failing_after_first_move()
        self.assertNotEqual(failed.returncode, 0)
        self.assertFalse((self.legacy / "a/SKILL.md").exists())
        self.assertTrue((self.legacy / "b/SKILL.md").is_file())
        self.assertTrue((self.legacy / self.MANIFEST).is_file())
        self.assertEqual(len(list(self.archive.glob("in-progress-*"))), 1)

        # Retry resumes the interrupted batch so both files and manifest stay together.
        self._run_retire()
        self.assertEqual(list(self.archive.glob("in-progress-*")), [])
        batches = [p for p in self.archive.iterdir() if p.name != "retired-prior"]
        self.assertEqual(len(batches), 1)
        batch = batches[0]
        self.assertTrue(batch.name.startswith("retired-"))
        self.assertEqual((batch / "a/SKILL.md").read_text("utf-8"), "legacy-a\n")
        self.assertEqual((batch / "b/SKILL.md").read_text("utf-8"), "legacy-b\n")
        self.assertEqual(
            json.loads((batch / self.MANIFEST).read_text("utf-8"))["managed_files"],
            ["a/SKILL.md", "b/SKILL.md"],
        )
        self.assertEqual(unmanaged.read_text("utf-8"), "keep\n")
        self.assertEqual(prior.read_text("utf-8"), "prior archive\n")

        # Another run after recovery changes nothing.
        self._run_retire()
        self.assertEqual(
            sorted(p.name for p in self.archive.iterdir()),
            sorted(["retired-prior", batch.name]),
        )

    def test_finalizes_batch_interrupted_after_manifest_move(self) -> None:
        self._write_file(self.current, "a/SKILL.md", "current\n")
        self._write_manifest(self.current, ["a/SKILL.md"])
        staged = self.archive / "in-progress-20261209T000000Z-abcd"
        self._write_file(staged, "a/SKILL.md", "legacy-a\n")
        self._write_manifest(staged, ["a/SKILL.md"])
        self.legacy.mkdir(parents=True)

        self._run_retire()
        self.assertFalse(self.legacy.exists())
        self.assertEqual(list(self.archive.glob("in-progress-*")), [])
        batches = sorted(self.archive.iterdir())
        self.assertEqual(len(batches), 1)
        self.assertEqual(
            (batches[0] / "a/SKILL.md").read_text("utf-8"),
            "legacy-a\n",
        )
        self._run_retire()
        self.assertEqual(sorted(self.archive.iterdir()), batches)

    def test_noop_without_legacy_dir_or_manifest(self) -> None:
        self._run_retire()
        self.assertFalse(self.archive.exists())

        unmanaged = self._write_file(self.legacy, "local/SKILL.md", "manual\n")
        self._run_retire()
        self.assertEqual(unmanaged.read_text(encoding="utf-8"), "manual\n")
        self.assertFalse(self.archive.exists())

    def test_refuses_retirement_when_current_sync_manifest_missing(self) -> None:
        legacy_file = self._write_file(self.legacy, "old/SKILL.md", "legacy\n")
        self._write_manifest(self.legacy, ["old/SKILL.md"])
        with self.assertRaises(subprocess.CalledProcessError):
            self._run_retire()
        self.assertEqual(legacy_file.read_text(encoding="utf-8"), "legacy\n")
        self.assertTrue((self.legacy / self.MANIFEST).is_file())
        self.assertFalse(self.archive.exists())

    def test_rejects_unsafe_manifest_paths_and_symlink_traversal(self) -> None:
        self._write_file(self.current, "a/SKILL.md", "current\n")
        self._write_manifest(self.current, ["a/SKILL.md"])
        valid_file = self._write_file(self.legacy, "good/SKILL.md", "keep on error\n")

        for bad_entry in (
            "../outside.txt",
            "/etc/passwd",
            "good//SKILL.md",
            "good/./SKILL.md",
            self.MANIFEST,
        ):
            with self.subTest(bad_entry=bad_entry):
                self._write_manifest(self.legacy, ["good/SKILL.md", bad_entry])
                with self.assertRaises(subprocess.CalledProcessError):
                    self._run_retire()
                self.assertTrue(valid_file.exists())
                self.assertFalse(self.archive.exists())

        outside = self.root / "outside"
        outside_file = self._write_file(outside, "SKILL.md", "secret\n")
        (self.legacy / "linked").symlink_to(outside)
        self._write_manifest(self.legacy, ["good/SKILL.md", "linked/SKILL.md"])
        with self.assertRaises(subprocess.CalledProcessError):
            self._run_retire()
        self.assertTrue(valid_file.exists())
        self.assertTrue(outside_file.exists())
        self.assertFalse(self.archive.exists())

        (self.legacy / "linked").unlink()
        self._write_manifest(self.legacy, ["good/SKILL.md"])
        for bad_archive in (self.legacy / "retired", self.current / "retired"):
            with (
                self.subTest(bad_archive=bad_archive),
                self.assertRaises(subprocess.CalledProcessError),
            ):
                self._run_retire(archive=bad_archive)
            self.assertTrue(valid_file.exists())

    def test_claudius_nix_orders_skill_sync_and_legacy_retirement(self) -> None:
        nix = self.CLAUDIUS_NIX.read_text(encoding="utf-8")
        self.assertIn(
            'entryAfter [ "linkGeneration" "ensureClaudiusStateDirs" ]',
            nix,
        )
        self.assertIn(
            "retireLegacyAntigravitySkills = "
            'lib.hm.dag.entryAfter [ "syncClaudiusManagedSkills" ]',
            nix,
        )
        self.assertIn('--legacy-dir "$HOME/.gemini/skills"', nix)
        self.assertIn('--current-dir "$HOME/.gemini/config/skills"', nix)
        self.assertNotIn(".codex/skills", nix)


if __name__ == "__main__":
    unittest.main()

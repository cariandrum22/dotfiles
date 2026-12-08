"""Exercise credential launchers and agent rendering without network or real tokens."""

from __future__ import annotations

import json
import os
import shlex
import shutil
import subprocess  # noqa: S404 - Executes only local fixtures and Claudius.
import sys
import tempfile
import tomllib
import unittest
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[1] / "config/claudius"
UNSAFE_TOOLS = {"browser_run_code", "browser_run_code_unsafe"}
GOOGLE_SERVICES = ("gmail", "drive", "calendar")
ITEM = "op://Fixture/CLOUDFLARE AI Gateway"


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
        self.assertEqual(set(opencode), {"playwright", "chrome-devtools"})
        for name, server in opencode.items():
            self.assertEqual(server["type"], "local")
            self.assertEqual(
                server["command"],
                [self.servers[name]["command"], *self.servers[name]["args"]],
            )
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
        self.assertEqual(
            aws_server["tools"],
            {"read_documentation": {"approval_mode": "approve"}},
        )
        policy = codex["mcp_servers"]["playwright"]
        for name, server in self.servers.items():
            if "url" in server:
                self.assertEqual(claude["mcpServers"][name]["type"], "http")
                self.assertEqual(
                    antigravity["mcpServers"][name]["serverUrl"],
                    server["url"],
                )
                self.assertEqual(codex["mcp_servers"][name]["url"], server["url"])
        self.assertTrue(set(policy["disabled_tools"]) >= UNSAFE_TOOLS)
        self.assertEqual(policy["default_tools_approval_mode"], "prompt")
        self.assertEqual(
            codex["mcp_servers"]["github"]["default_tools_approval_mode"],
            "writes",
        )
        self.assertEqual(codex["approval_policy"], "on-request")
        claude_settings = json.loads((self.root / ".claude/settings.json").read_text())
        self.assertTrue(
            {f"mcp__playwright__{t}" for t in UNSAFE_TOOLS}
            <= set(claude_settings["permissions"]["deny"]),
        )
        # Antigravity merges these settings only on global sync, so check the
        # source instead of writing to the real ~/.gemini during the test.
        antigravity_settings = json.loads(
            (SOURCE / "antigravity.settings.json").read_text(),
        )
        self.assertTrue(
            {f"mcp(playwright/{t})" for t in UNSAFE_TOOLS}
            <= set(antigravity_settings["permissions"]["deny"]),
        )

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
            {"playwright", "chrome-devtools"},
        )
        self.assertFalse((self.root / "opencode.json").exists())

    def test_opencode_failed_sync_keeps_existing_target(self) -> None:
        target = self.root / "opencode.json"
        original = '{"custom-setting": "keep me"}'
        target.write_text(original)
        (self.config / "mcpServers.json").write_text('{"mcpServers": {}}')
        with self.assertRaises(subprocess.CalledProcessError):
            self.sync_opencode()
        self.assertEqual(target.read_text(), original)
        self.assertEqual(list(self.root.glob("opencode.json.bak.*")), [])
        self.assertEqual(list(self.root.glob(".claudius-opencode.*")), [])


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


class CodexConfigSyncTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="codex config ", dir=Path.home())
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)

    @staticmethod
    def _sync_codex_config(source: Path, target: Path) -> None:
        subprocess.run(
            [
                sys.executable,
                str(SOURCE / "bin/sync-codex-config.py"),
                str(source),
                str(target),
            ],
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )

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

        self._sync_codex_config(source, target)
        self.assertFalse(target.is_symlink())
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        self.assertEqual(source.read_bytes(), original)
        with target.open("a") as stream:
            stream.write('\n[projects."/fixture/project"]\ntrust_level = "trusted"\n')
        source.chmod(0o600)
        source.write_text(
            "daybreak = false\n[features]\napi_key_cyber_access_programs = true\n",
        )

        self._sync_codex_config(source, target)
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
        self._sync_codex_config(source, target)
        first = target.read_bytes()
        self._sync_codex_config(source, target)
        self.assertEqual(target.read_bytes(), first)
        settings = tomllib.loads(target.read_text())
        self.assertEqual(
            settings["mcp_servers"], {"local": {"command": "local-command"}},
        )
        self.assertEqual(
            settings["projects"]["/fixture/project"]["trust_level"], "trusted",
        )

        for extra in (
            f'[{aws_docs}]\ncommand = "custom-command"\n',
            f'[{aws_docs}.tools.search_documentation]\napproval_mode = "prompt"\n',
        ):
            with self.subTest(extra=extra):
                target.write_text(extra + approval)
                original = tomllib.loads(target.read_text())["mcp_servers"]
                self._sync_codex_config(source, target)
                self.assertEqual(
                    tomllib.loads(target.read_text())["mcp_servers"], original,
                )

    def test_codex_config_sync_seeds_missing_file(self) -> None:
        source = self.root / "managed api.toml"
        source.write_text('model_provider = "openai"\nforced_login_method = "api"\n')
        target = self.root / "new api home/config.toml"
        self._sync_codex_config(source, target)
        self.assertFalse(target.is_symlink())
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        self.assertEqual(
            tomllib.loads(target.read_text()),
            tomllib.loads(source.read_text()),
        )
        state = target.with_name(target.name + ".managed.json")
        self.assertEqual(state.stat().st_mode & 0o777, 0o600)
        self.assertEqual(
            json.loads(state.read_text())["managed"], tomllib.loads(source.read_text()),
        )

    def test_removed_managed_leaves_preserve_local_trust_and_ui(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "old-model"\n[features]\nmanaged_flag = true\n')
        self._sync_codex_config(source, target)
        target.write_text(
            'model = "local-override"\n'
            "[features]\nmanaged_flag = false\nlocal_flag = true\n"
            '[projects."/fixture/project"]\ntrust_level = "trusted"\n'
            "[tui]\nnotifications = false\n",
        )
        source.write_text('model = "new-model"\n')
        self._sync_codex_config(source, target)
        settings = tomllib.loads(target.read_text())
        self.assertEqual(settings["model"], "new-model")
        self.assertEqual(settings["features"], {"local_flag": True})
        self.assertEqual(
            settings["projects"]["/fixture/project"]["trust_level"], "trusted",
        )
        self.assertFalse(settings["tui"]["notifications"])
        source.write_text("")
        self._sync_codex_config(source, target)
        self.assertNotIn("model", tomllib.loads(target.read_text()))

    def test_removed_servers_and_transport_changes_preserve_local_server(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text(
            '[mcp_servers.retired]\ncommand = "retired"\n'
            '[mcp_servers.browser]\ncommand = "browser"\nargs = ["--old"]\n',
        )
        self._sync_codex_config(source, target)
        with target.open("a") as stream:
            stream.write('[mcp_servers.local]\ncommand = "local-command"\n')
        source.write_text(
            '[mcp_servers.browser]\nurl = "https://example.invalid/mcp"\n',
        )
        self._sync_codex_config(source, target)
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
        self._sync_codex_config(source, target)
        with target.open("a") as stream:
            stream.write(
                '[model_providers.local]\nbase_url = "http://localhost:1234"\n',
            )
        source.write_text(
            '[model_providers.gateway]\nbase_url = "https://new.invalid"\n',
        )
        self._sync_codex_config(source, target)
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
        self._sync_codex_config(source, target)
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
                self._sync_codex_config(source, target)
                settings = tomllib.loads(target.read_text())
                self.assertEqual(settings["model"], "final")
                self.assertNotIn("old_setting", settings)
                self.assertNotIn("pending_setting", settings)
                self.assertEqual(
                    settings["projects"]["/fixture/project"]["trust_level"], "trusted",
                )
                self.assertEqual(
                    json.loads(state.read_text()),
                    {"version": 1, "managed": {"model": "final"}},
                )

    def test_invalid_input_preserves_config_and_ownership_record(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "managed"\n')
        self._sync_codex_config(source, target)
        state = target.with_name(target.name + ".managed.json")
        original = target.read_bytes()
        original_state = state.read_bytes()
        source.write_text("[invalid\n")
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_codex_config(source, target)
        self.assertEqual(target.read_bytes(), original)
        self.assertEqual(state.read_bytes(), original_state)
        source.write_text('model = "changed"\n')
        state.write_text("invalid json")
        with self.assertRaises(subprocess.CalledProcessError):
            self._sync_codex_config(source, target)
        self.assertEqual(target.read_bytes(), original)
        self.assertEqual(state.read_text(), "invalid json")
        self.assertEqual(list(self.root.glob(".claudius-codex.*")), [])

    def test_initial_adoption_and_repeated_sync_preserve_local_additions(self) -> None:
        source = self.root / "managed.toml"
        target = self.root / "config.toml"
        source.write_text('model = "managed"\n')
        target.write_text('model = "old"\nlocal_setting = "keep"\n')
        self._sync_codex_config(source, target)
        first = target.read_bytes()
        self._sync_codex_config(source, target)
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
            self._sync_codex_config(source, target)
        self.assertTrue(target.is_symlink())
        self.assertEqual(target.read_bytes(), original.read_bytes())
        self.assertEqual(list(self.root.glob(".claudius-codex.*")), [])


if __name__ == "__main__":
    unittest.main()

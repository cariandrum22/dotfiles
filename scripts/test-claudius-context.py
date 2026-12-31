"""Exercise context enrollment with the pinned CLI and isolated agent homes."""

import os
import shutil
import stat
import subprocess  # noqa: S404 - Runs the installed CLI and the repository helper.
import sys
import tempfile
import tomllib
import unittest
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[1] / "config/claudius"
CLI = os.environ["CLAUDIUS_BIN"]
HELPER = SOURCE / "bin/sync-global-context.py"
RULES = [
    "configuration-symmetry-and-promotion",
    "deployment-execution-policy",
    "directive-persistence",
]
PRIVATE = b"fixture for one reader"
PREFIX = b"Personal text\r\n\r\n"
SUFFIX = b"\r\nOther text\r\n"


class ContextTests(unittest.TestCase):
    def setUp(self) -> None:
        temp = tempfile.TemporaryDirectory(dir=Path.home())
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name).resolve()
        self.work = self.home / "workspace"
        self.work.mkdir()
        self.env = {
            "HOME": str(self.home),
            "XDG_CONFIG_HOME": str(self.home / ".config"),
            "GEMINI_CLI_SYSTEM_SETTINGS_PATH": str(self.home / "system.json"),
            "GEMINI_CLI_SYSTEM_DEFAULTS_PATH": str(self.home / "defaults.json"),
            "CLAUDIUS_CLAUDE_CODE_MANAGED_DIR": str(self.home / "managed"),
            "CLAUDIUS_CODEX_SYSTEM_CONFIG_PATH": str(self.home / "codex.toml"),
            "CLAUDIUS_OPENCODE_SYSTEM_DIR": str(self.home / "system"),
        }
        self.root = self.home / ".config/claudius"
        self.root.mkdir(parents=True)
        manifest = SOURCE / "global_context.toml"
        (self.root / manifest.name).symlink_to(manifest)
        self.assertEqual(tomllib.loads(manifest.read_text())["rules"], RULES)
        (self.root / "rules").mkdir()
        for name in RULES:
            rule = SOURCE / "rules" / f"{name}.md"
            shutil.copyfile(rule, self.root / "rules" / rule.name)
        self.enabled = self.home / ".local/state/claudius/context-sync.enabled"
        self.codex = self.home / ".codex/AGENTS.md"
        self.codex.parent.mkdir()
        self.codex.write_bytes(PREFIX)
        self.codex.chmod(0o600)
        self.dedicated = self.home / ".gemini/config/AGENTS.md"
        self.common = (
            self.codex,
            self.home / ".claude/CLAUDE.md",
            self.home / ".gemini/GEMINI.md",
            self.home / ".config/opencode/AGENTS.md",
        )

    def run_command(self, *args: str, code: int = 0) -> bytes:
        result = subprocess.run(
            args,
            env=self.env,
            cwd=self.work,
            capture_output=True,
            check=False,
        )
        output = result.stdout + result.stderr
        self.assertNotIn(PRIVATE, output)
        self.assertEqual(result.returncode, code, output)
        return output

    def native(self, option: str, code: int = 0) -> bytes:
        return self.run_command(
            CLI,
            "context",
            "sync",
            "--global",
            "--agent",
            "all",
            option,
            code=code,
        )

    def helper(self, action: str, code: int = 0) -> None:
        self.run_command(
            sys.executable,
            "-I",
            "-B",
            str(HELPER),
            CLI,
            action,
            code=code,
        )

    def overlay(self, agent: str) -> Path:
        folder = self.root / "rules.private" / agent
        folder.parent.mkdir(mode=0o700, exist_ok=True)
        folder.mkdir(mode=0o700)
        path = folder / "sample.md"
        path.write_bytes(PRIVATE)
        path.chmod(0o600)
        return path

    def test_unenrolled_home_stays_untouched(self) -> None:
        self.helper("activate")
        self.assertFalse(self.enabled.parent.exists())
        self.helper("enable", code=1)
        self.assertFalse(self.enabled.exists())
        self.assertEqual(self.codex.read_bytes(), PREFIX)
        self.assertFalse(any(p.exists() for p in self.common[1:]))
        self.assertFalse(self.dedicated.exists())

    def test_verified_updates_preserve_local_bytes_and_scope(self) -> None:
        self.overlay("codex")
        (self.home / ".gemini").mkdir()
        (self.home / ".gemini/settings.json").write_text(
            '{"context":{"fileName":["AGENTS.md"]}}',
        )
        self.native("--dry-run")
        self.assertEqual(self.codex.read_bytes(), PREFIX)
        self.native("--backup")
        self.codex.write_bytes(self.codex.read_bytes() + SUFFIX)
        self.helper("enable")
        self.assertEqual(stat.S_IMODE(self.enabled.stat().st_mode), 0o600)
        self.codex.write_bytes(self.codex.read_bytes().replace(PRIVATE, b"drift"))
        self.native("--check", code=1)
        self.helper("activate")
        self.native("--check")
        self.assertTrue(self.codex.read_bytes().startswith(PREFIX))
        self.assertTrue(self.codex.read_bytes().endswith(SUFFIX))
        self.assertEqual(stat.S_IMODE(self.codex.stat().st_mode), 0o600)
        self.assertFalse(self.dedicated.exists())
        self.assertFalse((self.home / ".gemini/AGENTS.md").exists())
        self.assertFalse((self.home / ".codex-api/AGENTS.md").exists())
        for path in self.common:
            body = path.read_bytes()
            self.assertEqual(body.count(PRIVATE), int(path == self.codex))
            for name in RULES:
                rule = (self.root / "rules" / f"{name}.md").read_bytes().strip()
                self.assertEqual(body.count(rule), 1)
        before = [p.stat().st_mtime_ns for p in self.common]
        self.helper("activate")
        self.assertEqual(before, [p.stat().st_mtime_ns for p in self.common])
        self.helper("disable")
        self.assertFalse(self.enabled.exists())

    def test_missing_private_input_disarms_future_updates(self) -> None:
        source = self.overlay("antigravity")
        self.native("--backup")
        self.helper("enable")
        before = self.dedicated.read_bytes()
        self.assertIn(PRIVATE, before)
        for path in self.common:
            self.assertNotIn(PRIVATE, path.read_bytes())
        source.unlink()
        self.helper("activate", code=1)
        self.assertFalse(self.enabled.exists())
        self.helper("activate")
        self.assertEqual(self.dedicated.read_bytes(), before)

    def test_enrollment_checks_drift_without_repairing_it(self) -> None:
        self.native("--backup")
        rule = (self.root / "rules" / f"{RULES[0]}.md").read_bytes().strip()
        self.codex.write_bytes(self.codex.read_bytes().replace(rule, b"## Drift"))
        self.helper("enable", code=1)
        self.assertFalse(self.enabled.exists())
        self.assertIn(b"## Drift", self.codex.read_bytes())

    def test_public_update_reaches_each_common_file_once(self) -> None:
        self.native("--backup")
        self.helper("enable")
        rule = self.root / "rules" / f"{RULES[0]}.md"
        change = b"New public instruction."
        rule.write_bytes(rule.read_bytes() + b"\n" + change + b"\n")
        self.helper("activate")
        for path in self.common:
            self.assertEqual(path.read_bytes().count(change), 1)
        self.native("--check")
        self.assertFalse(self.dedicated.exists())

    def test_missing_marker_blocks_first_append(self) -> None:
        self.native("--backup")
        self.helper("enable")
        self.codex.write_bytes(PREFIX)
        self.helper("activate", code=1)
        self.assertFalse(self.enabled.exists())
        self.assertEqual(self.codex.read_bytes(), PREFIX)

    def test_redirected_profile_is_rejected(self) -> None:
        self.native("--backup")
        self.helper("enable")
        self.env["CODEX_HOME"] = str(self.home / ".codex-api")
        self.helper("activate", code=1)
        self.assertFalse(self.enabled.exists())
        self.assertFalse((self.home / ".codex-api").exists())


if __name__ == "__main__":
    unittest.main()

"""Gate Home Manager context updates on an explicit, verified first migration."""

import argparse
import os
import stat
import subprocess  # noqa: S404 - Nix passes the pinned executable.
import sys
import tempfile
from pathlib import Path

HOME = Path.home()
STATE = HOME / ".local/state/claudius"
ENABLED = STATE / "context-sync.enabled"
PRIVATE_MODE = 0o600
PROFILES = {
    "CLAUDE_CONFIG_DIR": HOME / ".claude",
    "CODEX_HOME": HOME / ".codex",
    "XDG_CONFIG_HOME": HOME / ".config",
    "OPENCODE_CONFIG_DIR": HOME / ".config/opencode",
}
TARGETS = (
    ".claude/CLAUDE.md",
    ".codex/AGENTS.md",
    ".gemini/GEMINI.md",
    ".config/opencode/AGENTS.md",
)


def migrated() -> bool:
    """Never let activation append a first block or redirect a private profile."""
    for key, default in PROFILES.items():
        if Path(os.environ.get(key, str(default))) != default:
            return False
    targets = list(TARGETS)
    dedicated = HOME / ".config/claudius/rules.private/antigravity"
    if dedicated.exists() and any(p.suffix == ".md" for p in dedicated.iterdir()):
        targets.append(".gemini/config/AGENTS.md")
    for relative in targets:
        path = HOME / relative
        if not stat.S_ISREG(path.lstat().st_mode):
            return False
        # Claudius validates marker structure, permissions and links before writing.
        with path.open("rb") as stream:
            if not any(
                line.rstrip(b"\r\n") == b"<!-- claudius:managed:start -->"
                for line in stream
            ):
                return False
    return True


def sync(binary: str, *, apply: bool) -> None:
    """Keep discovery independent of the directory that invoked Home Manager."""
    command = [binary, "context", "sync", "--global", "--agent", "all"]
    with tempfile.TemporaryDirectory(dir=STATE) as workspace:
        commands = [command] if apply else []
        commands.append([*command, "--check"])
        for invocation in commands:
            subprocess.run(  # noqa: S603
                invocation,
                cwd=workspace,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                check=True,
            )


def main() -> None:
    """Disarm before writes so interruptions and failed checks require review."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary")
    parser.add_argument("action", choices=("enable", "disable", "activate"))
    args = parser.parse_args()
    if args.action == "disable":
        ENABLED.unlink(missing_ok=True)
        return
    if args.action == "activate":
        try:
            info = ENABLED.lstat()
        except FileNotFoundError:
            return
        if (
            not stat.S_ISREG(info.st_mode)
            or info.st_uid != os.getuid()
            or stat.S_IMODE(info.st_mode) != PRIVATE_MODE
            or info.st_nlink != 1
        ):
            sys.exit("Invalid context sync enrollment. Review local state.")
        ENABLED.unlink()
    else:
        STATE.mkdir(mode=0o700, parents=True, exist_ok=True)
        ENABLED.unlink(missing_ok=True)

    if not migrated():
        sys.exit("Context sync stopped. Review the default profiles and migration.")
    sync(args.binary, apply=args.action == "activate")
    ENABLED.touch(mode=PRIVATE_MODE, exist_ok=False)


if __name__ == "__main__":
    try:
        main()
    except (OSError, subprocess.CalledProcessError):
        sys.exit("Context sync stopped. Review local state before enabling.")

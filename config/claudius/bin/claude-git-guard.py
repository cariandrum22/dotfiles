"""Deny destructive Git flags without matching text inside commit messages.

This PreToolUse hook adds denials only. Claude Code's own permission checks
still decide every other command, including commands with a -C option.
"""

import json
import re
import shlex
import sys
from pathlib import Path


def subcommand(argv: list[str]) -> int:
    """Find the verb after Git's global options and any separate values."""
    index = 1
    while index < len(argv) and argv[index].startswith("-"):
        option = argv[index]
        index += 2 if option in {"-C", "-c", "--git-dir", "--work-tree"} else 1
    return index


def force_option(arg: str) -> bool:
    """Recognize force flags, including f in a bundle of short options."""
    return arg.startswith("--force") or bool(re.fullmatch(r"-[a-zA-Z]*f[a-zA-Z]*", arg))


def destructive_git(argv: list[str]) -> bool:
    """Check the actual subcommand, never the contents of a commit message."""
    if not argv or Path(argv[0]).name != "git":
        return False
    index = subcommand(argv)
    if index >= len(argv):
        return False
    verb = argv[index]
    args = argv[index + 1 :]
    flags = args[: args.index("--")] if "--" in args else args
    if verb == "push":
        return (
            any(force_option(arg) for arg in flags)
            or "--mirror" in flags
            or any(arg.startswith("+") for arg in args)
        )
    if verb == "reset":
        return "--hard" in flags
    return verb == "clean" and any(force_option(arg) for arg in flags)


def check(command: str) -> bool:
    """Inspect simple commands and chains without evaluating any shell text."""
    lexer = shlex.shlex(command, posix=True, punctuation_chars=";&|\n")
    lexer.whitespace_split = True
    lexer.whitespace = " \t\r"
    argv = []
    for token in lexer:
        if token in {";", "&&", "||", "|", "&", "\n"}:
            if destructive_git(argv):
                return True
            argv = []
        else:
            argv.append(token)
    return destructive_git(argv)


if __name__ == "__main__":
    command = json.load(sys.stdin)["tool_input"]["command"]
    if "git" not in command:
        sys.exit(0)
    try:
        blocked = check(command)
    except ValueError:
        # Quoting or shell syntax outside shlex's grammar cannot grant access.
        decision = "ask"
        reason = "Review the shell syntax before running this command."
    else:
        if not blocked:
            sys.exit(0)
        decision = "deny"
        reason = "Destructive Git operation blocked by the dotfiles policy."
    json.dump(
        {
            "hookSpecificOutput": {
                "hookEventName": "PreToolUse",
                "permissionDecision": decision,
                "permissionDecisionReason": reason,
            },
        },
        sys.stdout,
    )

"""Deny destructive Git flags without matching text inside commit messages.

This PreToolUse hook adds denials only. Claude Code's own permission checks
still decide every other command, including commands with a -C option.
"""

import json
import shlex
import sys
from pathlib import Path


def destructive_git(argv: list[str]) -> bool:
    """Check direct Git invocations, skipping Git's directory arguments."""
    if not argv or Path(argv[0]).name != "git":
        return False
    index = 1
    while index < len(argv) and argv[index].startswith("-C"):
        index += 2 if argv[index] == "-C" else 1
    if index >= len(argv):
        return False
    verb = argv[index]
    args = argv[index + 1 :]
    flags = args[: args.index("--")] if "--" in args else args
    if verb == "push":
        return any(arg.startswith(("--force", "+")) or arg == "-f" for arg in args)
    if verb == "reset":
        return "--hard" in flags
    return verb == "clean" and "-fdx" in flags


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

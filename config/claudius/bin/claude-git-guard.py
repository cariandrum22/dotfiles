"""Check Claude Code Bash calls and handle selected Codex approval requests.

Only grant access to a single literal command. A glob after git -C can consume
both the path and other arguments, including the actual subcommand.
"""

import json
import re
import shlex
import sys
from pathlib import Path

GIT_VERBS = frozenset(
    [
        "add",
        "blame",
        "commit",
        "describe",
        "diff",
        "fetch",
        "grep",
        "log",
        "ls-files",
        "ls-remote",
        "merge-base",
        "rev-list",
        "rev-parse",
        "show",
        "status",
        "verify-commit",
        "verify-tag",
    ],
)
GIT_FLAGS = frozenset(
    [
        "--",
        "-1",
        "-A",
        "-b",
        "-m",
        "-n",
        "-p",
        "-s",
        "-sb",
        "-u",
        "-v",
        "--abbrev-ref",
        "--branch",
        "--cached",
        "--check",
        "--count",
        "--decorate",
        "--graph",
        "--left-right",
        "--name-only",
        "--name-status",
        "--no-patch",
        "--oneline",
        "--porcelain",
        "--porcelain=v1",
        "--porcelain=v2",
        "--short",
        "--show-toplevel",
        "--staged",
        "--stat",
        "--verify",
    ],
)


def routine_push(args: list[str]) -> bool:
    """Accept a default push or a named remote with at most one literal ref."""
    if args[:1] in (["-u"], ["--set-upstream"]):
        args = args[1:]
    return not args[2:] and all(re.fullmatch(r"\w[\w./-]*", arg) for arg in args)


def routine_command(command: str) -> bool:
    """Accept literal arguments, excluding shell evaluation and compound commands."""
    if not re.fullmatch(r"""[\w ./~@+,:=%^'"-]+""", command):
        return False
    args = shlex.split(command)
    if args[:1] == ["rg"]:
        flags = {"-n", "-i", "-l", "-F", "-S", "--files", "--hidden", "--"}
        return all(not arg.startswith("-") or arg in flags for arg in args[1:])
    if args[:2] == ["git", "push"]:
        return routine_push(args[2:])
    if args[:2] != ["git", "-C"] or not args[3:]:
        return False
    if not re.fullmatch(r"[\w./~@+][\w./~@+-]*( [\w./~@+][\w./~@+-]*)*", args[2]):
        return False
    verb, *tail = args[3:]
    return routine_directory_git(verb, tail)


def routine_directory_git(verb: str, tail: list[str]) -> bool:
    """Check the verb after a validated git -C directory."""
    if verb == "push":
        return routine_push(tail)
    if verb == "worktree":
        return tail in (["list"], ["list", "--porcelain"])
    if verb in {"branch", "remote", "tag"}:
        return tail in ([], ["--list"], ["--show-current"], ["-v"])
    return verb in GIT_VERBS and all(
        (arg in GIT_FLAGS if arg.startswith("-") else "::" not in arg) for arg in tail
    )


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


def claude_decision(command: str) -> tuple[str, str] | None:
    """Preserve destructive-operation denials and prompt on other -C forms."""
    if "git" not in command:
        return None
    try:
        if check(command):
            return "deny", "Destructive Git operation blocked by the dotfiles policy."
        if command.lstrip().startswith("git ") and routine_command(command):
            return "allow", "Routine Git operation with literal arguments."
    except ValueError:
        return "ask", "Review the shell syntax before running this command."
    if re.search(r"\bgit\s+-C|(?:^|[;&|\n])\s*git\s+push\b", command):
        return "ask", "Review the Git operation or shell syntax."
    return None


def hook_output(event: dict) -> dict | None:
    """Use the appropriate response protocol, with no Codex fallback approval."""
    command = event["tool_input"]["command"]
    if sys.argv[1:] == ["--codex"]:
        if (
            event.get("hook_event_name") != "PermissionRequest"
            or event.get("tool_name") != "Bash"
        ):
            return None
        try:
            if routine_command(command):
                return {
                    "hookEventName": "PermissionRequest",
                    "decision": {"behavior": "allow"},
                }
        except ValueError:
            return None
        return None
    if result := claude_decision(command):
        decision, reason = result
        return {
            "hookEventName": "PreToolUse",
            "permissionDecision": decision,
            "permissionDecisionReason": reason,
        }
    return None


if __name__ == "__main__":
    if output := hook_output(json.load(sys.stdin)):
        json.dump({"hookSpecificOutput": output}, sys.stdout)

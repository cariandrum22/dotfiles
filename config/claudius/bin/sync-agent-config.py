"""Install Claudius-rendered settings while retaining agent-owned local state."""

from __future__ import annotations

import argparse
import copy
import json
import os
import tempfile
import tomllib
from pathlib import Path

import tomli_w

OWNED_ENTRIES = {("mcp_servers",), ("mcpServers",), ("model_providers",)}


def remove_managed(local: dict, managed: dict, path: tuple[str, ...] = ()) -> None:
    """Remove owned leaves; server/provider definitions are owned as a whole."""
    for key, value in managed.items():
        if key not in local:
            continue
        if (
            isinstance(value, dict)
            and isinstance(local[key], dict)
            and path not in OWNED_ENTRIES
        ):
            remove_managed(local[key], value, (*path, key))
            if not local[key]:
                del local[key]
        else:
            del local[key]


def merge_settings(local: dict, managed: dict, path: tuple[str, ...] = ()) -> None:
    """Apply declared values while retaining unowned table entries."""
    for key, value in managed.items():
        if (
            isinstance(value, dict)
            and isinstance(local.get(key), dict)
            and path not in OWNED_ENTRIES
        ):
            merge_settings(local[key], value, (*path, key))
        else:
            local[key] = copy.deepcopy(value)


def atomic_write(path: Path, content: str) -> None:
    """Replace a file through a private temporary sibling."""
    descriptor, name = tempfile.mkstemp(prefix=".claudius-config.", dir=path.parent)
    staged = Path(name)
    try:
        with os.fdopen(descriptor, "w", encoding="utf-8") as stream:
            stream.write(content)
            stream.flush()
            os.fsync(stream.fileno())
        staged.replace(path)
    finally:
        staged.unlink(missing_ok=True)


def sorted_tables(value: object) -> object:
    """Keep serialization stable across repeated ownership reconciliation."""
    if isinstance(value, dict):
        return {key: sorted_tables(value[key]) for key in sorted(value)}
    if isinstance(value, list):
        return [sorted_tables(item) for item in value]
    return value


def sync_rules(source: Path, target: Path) -> None:
    """Install the managed Codex policy as a discoverable regular file."""
    rules = source.read_text(encoding="utf-8")
    if target.is_symlink():
        # linkGeneration normally unlinks the old managed link. If one
        # remains, replace the link itself and never write through it.
        home = target.parent.parent.name
        managed = f"/nix/store/*-home-manager-files/{home}/rules/claudius.rules"
        if home not in {".codex", ".codex-api"} or not target.readlink().match(managed):
            message = f"Refusing to replace unmanaged link at {target}"
            raise ValueError(message)
    elif target.exists():
        if not target.is_file():
            message = f"Expected a regular file at {target}"
            raise ValueError(message)
        current = target.read_text(encoding="utf-8")
        if current == rules:
            return
        if not current.startswith("# Managed by Home Manager (Claudius).\n"):
            message = f"Refusing to overwrite unmanaged rules at {target}"
            raise ValueError(message)
    target.parent.mkdir(parents=True, exist_ok=True)
    atomic_write(target, rules)


def read_state(state_path: Path) -> dict:
    """Read the last completed sync and any interrupted update."""
    state = (
        json.loads(state_path.read_text(encoding="utf-8"))
        if state_path.exists()
        else {"version": 1}
    )
    if not isinstance(state, dict) or state.get("version") != 1:
        message = "Unsupported Claudius managed-state version"
        raise ValueError(message)
    for name in ("managed", "pending"):
        if not isinstance(state.get(name, {}), dict):
            message = "Invalid Claudius managed-state record"
            raise TypeError(message)
    return state


def retire_daybreak_stub(local: dict) -> None:
    """Remove an obsolete AWS approval stub from the API profile."""
    # Older API Daybreak profiles can contain this tool approval without the
    # server transport. The base config now provides both. Remove only the
    # redundant stub so a profile edit can pass Codex's transport validation.
    servers = local.get("mcp_servers")
    aws_docs = "awslabs_aws-documentation-mcp-server"
    if isinstance(servers, dict) and servers.get(aws_docs) == {
        "tools": {"read_documentation": {"approval_mode": "approve"}},
    }:
        del servers[aws_docs]
        if not servers:
            del local["mcp_servers"]


def sync(source: Path, target: Path) -> None:
    """Reconcile managed values without rewriting unchanged live agent files."""
    is_json = target.suffix == ".json"
    parse = json.loads if is_json else tomllib.loads
    managed = parse(source.read_text(encoding="utf-8"))
    original = target.read_text(encoding="utf-8") if target.exists() else None
    local = parse(original) if original is not None else {}
    state_path = target.with_name(target.name + ".managed.json")
    state = read_state(state_path)
    for name in ("managed", "pending"):
        remove_managed(local, state.get(name, {}))
    merge_settings(local, managed)
    if target.name == "daybreak.config.toml":
        retire_daybreak_stub(local)
    completed = {"version": 1, "managed": managed}
    unchanged = (
        original is not None and not target.is_symlink() and parse(original) == local
    )
    if unchanged and state == completed:
        return
    rendered = (
        json.dumps(local, ensure_ascii=False, indent=2) + "\n"
        if is_json
        else tomli_w.dumps(sorted_tables(local))
    )

    # Record both generations before replacing the config. If interrupted, the
    # next sync can remove either generation's owned settings and retry safely.
    pending = {"version": 1, "managed": state.get("managed", {}), "pending": managed}
    if "pending" in state:
        merge_settings(pending["managed"], state["pending"])
    target.parent.mkdir(parents=True, exist_ok=True)
    if not unchanged:
        if target.exists() and target.read_text(encoding="utf-8") != original:
            message = f"Agent modified {target} during sync"
            raise RuntimeError(message)
        atomic_write(state_path, json.dumps(pending))
        atomic_write(target, rendered)
    atomic_write(state_path, json.dumps(completed))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("target", type=Path)
    arguments = parser.parse_args()
    if (
        arguments.source.suffix == ".rules"
        and arguments.target.name == "claudius.rules"
    ):
        sync_rules(arguments.source, arguments.target)
    else:
        sync(arguments.source, arguments.target)

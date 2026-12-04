"""Keep forwarded agents reachable without restarting the local agents.

launchd supervises the source process. Each SSH connection owns different Unix
sockets; the receiver publishes them through one atomically replaced symlink.
The heartbeat also expires a receiver whose SSH client disappeared while roaming.
"""

from __future__ import annotations

import contextlib
import fcntl
import json
import os
import re
import secrets
import select
import shlex
import signal
import socket
import stat
import subprocess  # noqa: S404
import sys
import time
from pathlib import Path
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from collections.abc import Iterator
    from types import FrameType
    from typing import IO

MAX_PROTOCOL_LINE = 128


def private_directory(path: Path) -> None:
    path.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid():
        msg = f"Not an owned directory: {path}"
        raise RuntimeError(msg)
    if info.st_mode & 0o077:
        msg = f"Directory must be private (0700): {path}"
        raise RuntimeError(msg)


def read_line(stream: IO[str], timeout: float) -> str:
    """Read a bounded protocol line, including a timeout for partial lines."""
    deadline = time.monotonic() + timeout
    data = bytearray()
    while len(data) < MAX_PROTOCOL_LINE:
        remaining = deadline - time.monotonic()
        if remaining <= 0 or not select.select([stream], [], [], remaining)[0]:
            msg = "Agent tunnel heartbeat timed out"
            raise TimeoutError(msg)
        byte = os.read(stream.fileno(), 1)
        if not byte:
            msg = "Agent tunnel closed"
            raise EOFError(msg)
        if byte == b"\n":
            return data.decode("ascii")
        data.extend(byte)
    msg = "Invalid agent tunnel protocol line"
    raise RuntimeError(msg)


def send_line(stream: IO[str], line: str) -> None:
    stream.write(line + "\n")
    stream.flush()


def socket_paths(runtime: Path, token: str) -> dict[str, Path]:
    if not re.fullmatch(r"[0-9a-f]{16}", token):
        msg = "Invalid connection token"
        raise ValueError(msg)
    return {name: runtime / f"df-{name}-{token}.sock" for name in ("ssh", "gpg")}


@contextlib.contextmanager
def publication_lock(root: Path) -> Iterator[None]:
    with (root / "publish.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        yield


def points_to(link: Path, target: Path) -> bool:
    return link.is_symlink() and link.readlink() == target


def check_socket(path: Path) -> None:
    info = path.lstat()
    if not stat.S_ISSOCK(info.st_mode) or info.st_uid != os.getuid():
        msg = f"Not an owned socket: {path}"
        raise RuntimeError(msg)
    with socket.socket(socket.AF_UNIX) as probe:
        probe.settimeout(5)
        probe.connect(str(path))


class Publication:
    """Publish a pair of sockets and only clean up this connection's generation."""

    def __init__(self, runtime: Path, gpg_socket: Path, token: str) -> None:
        self.sockets = socket_paths(runtime, token)
        self.root = runtime / "dotfiles-agents"
        self.generation = self.root / token
        self.current = self.root / "current"
        self.gpg_socket = gpg_socket
        private_directory(runtime)
        private_directory(self.root)

    def publish(self) -> None:
        for path in self.sockets.values():
            check_socket(path)
        self.generation.mkdir(mode=0o700)
        for name, path in self.sockets.items():
            (self.generation / name).symlink_to(path)
        with publication_lock(self.root):
            self.install_gpg_link()
            temporary = self.root / (self.generation.name + ".next")
            temporary.symlink_to(self.generation)
            temporary.replace(self.current)

    def install_gpg_link(self) -> None:
        target = self.current / "gpg"
        private_directory(self.gpg_socket.parent)
        if points_to(self.gpg_socket, target):
            return
        # Never unlink a local agent's socket or a legacy SSH forward here.
        if os.path.lexists(self.gpg_socket):
            msg = f"Agent socket is still occupied; finish migration: {self.gpg_socket}"
            raise RuntimeError(msg)
        self.gpg_socket.symlink_to(target)

    def is_current(self) -> bool:
        return points_to(self.current, self.generation)

    def close(self) -> None:
        with publication_lock(self.root):
            if self.is_current():
                self.current.unlink()
            for name in self.sockets:
                (self.generation / name).unlink(missing_ok=True)
            if self.generation.exists():
                self.generation.rmdir()
            (self.root / (self.generation.name + ".next")).unlink(missing_ok=True)
        # The names are unique to this SSH connection, including after timeout.
        for path in self.sockets.values():
            path.unlink(missing_ok=True)


def gpg_socket_path(gpgconf: str) -> Path:
    result = subprocess.check_output(
        [gpgconf, "--list-dirs", "agent-socket"],
        text=True,
        timeout=10,
    )
    # A named --list-dirs query returns an unescaped path.
    return Path(result.strip())


def ensure_gpg_agent(connect_agent: str) -> None:
    # A normal client request starts a missing local agent and leaves a live one
    # running. gpg-connect-agent can exit zero even without an Assuan reply.
    reply = subprocess.check_output(
        [connect_agent, "GETINFO pid", "/bye"],
        text=True,
        timeout=10,
    )
    if not re.fullmatch(r"D [0-9]+\nOK\n", reply):
        msg = "Local GPG agent did not return its PID"
        raise RuntimeError(msg)


def receive(config: dict[str, str], token: str) -> None:
    runtime = Path(config["runtimeDirectory"])
    publication = Publication(runtime, gpg_socket_path(config["gpgconf"]), token)
    try:
        publication.publish()
        receive_heartbeats(publication)
    finally:
        publication.close()


def receive_heartbeats(publication: Publication) -> None:
    send_line(sys.stdout, "ready")
    while publication.is_current():
        if read_line(sys.stdin, 60) != "ping":
            msg = "Unexpected heartbeat"
            raise RuntimeError(msg)
        send_line(sys.stdout, "pong")


def ssh_command(config: dict[str, str], token: str) -> list[str]:
    paths = socket_paths(Path(config["runtimeDirectory"]), token)
    return [
        config["ssh"],
        "-F",
        config["sshConfig"],
        "-T",
        "-R",
        f"{paths['ssh']}:{config['sshAgentSocket']}",
        "-R",
        f"{paths['gpg']}:{gpg_socket_path(config['gpgconf'])}",
        config["host"],
        shlex.join([config["receiver"], token]),
    ]


def send_heartbeats(child: subprocess.Popen[str], connect_agent: str) -> None:
    if child.stdin is None or child.stdout is None:
        msg = "SSH protocol pipes are unavailable"
        raise RuntimeError(msg)
    if read_line(child.stdout, 60) != "ready":
        msg = "Agent receiver did not become ready"
        raise RuntimeError(msg)
    print("Agent forwarding connected", file=sys.stderr, flush=True)
    while True:
        send_line(child.stdin, "ping")
        if read_line(child.stdout, 45) != "pong":
            msg = "Unexpected receiver response"
            raise RuntimeError(msg)
        ensure_gpg_agent(connect_agent)
        time.sleep(15)


def supervise_connection(command: list[str], connect_agent: str) -> None:
    child = subprocess.Popen(
        command,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
    )
    try:
        send_heartbeats(child, connect_agent)
    finally:
        child.terminate()
        try:
            child.wait(timeout=5)
        except subprocess.TimeoutExpired:
            child.kill()
            child.wait()
        if child.stdin is not None:
            child.stdin.close()
        if child.stdout is not None:
            child.stdout.close()


def source(config: dict[str, str]) -> None:
    state = Path(config["stateDirectory"])
    private_directory(state)
    with (state / "source.lock").open("a") as lock:
        # A manual invocation must not compete with the launchd job.
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        check_socket(Path(config["sshAgentSocket"]))
        ensure_gpg_agent(config["connectAgent"])
        check_socket(gpg_socket_path(config["gpgconf"]))
        command = ssh_command(config, secrets.token_hex(8))
        supervise_connection(command, config["connectAgent"])


def stop(_signum: int, _frame: FrameType | None) -> None:
    raise SystemExit(0)


def main() -> int:
    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGHUP, stop)
    os.umask(0o077)
    try:
        run()
    except (
        OSError,
        EOFError,
        RuntimeError,
        ValueError,
        subprocess.SubprocessError,
    ) as exc:
        print(f"Agent forwarding: {exc}", file=sys.stderr, flush=True)
        return 1
    return 0


def run() -> None:
    config = json.loads(Path(sys.argv[2]).read_text(encoding="utf-8"))
    if sys.argv[1] == "source":
        source(config)
    elif sys.argv[1] == "receive":
        receive(config, sys.argv[3])
    else:
        msg = "Expected source or receive"
        raise ValueError(msg)


if __name__ == "__main__":
    sys.exit(main())

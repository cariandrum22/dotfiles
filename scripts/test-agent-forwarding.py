"""Exercise real Unix sockets and overlapping receiver processes without keys."""

from __future__ import annotations

import contextlib
import io
import json
import os
import shutil
import signal
import socket
import subprocess  # noqa: S404
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest.mock import patch

import agent_forwarding as forwarding


class ForwardingTests(unittest.TestCase):
    def setUp(self) -> None:
        # Short paths also fit macOS's smaller sockaddr_un.sun_path.
        self.temp = tempfile.TemporaryDirectory(prefix="af-", dir="/tmp")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name).resolve()
        self.runtime = self.root / "run"
        forwarding.private_directory(self.runtime)
        self.gpg = self.runtime / "gnupg/S.gpg-agent"

    def sockets(self, token: str) -> dict[str, socket.socket]:
        sockets = {}
        for name, path in forwarding.socket_paths(self.runtime, token).items():
            listener = socket.socket(socket.AF_UNIX)
            self.addCleanup(listener.close)
            listener.bind(str(path))
            listener.listen(16)
            listener.settimeout(2)
            sockets[name] = listener
        return sockets

    def publication(self, token: str) -> forwarding.Publication:
        publication = forwarding.Publication(self.runtime, self.gpg, token)
        self.addCleanup(publication.close)
        return publication

    def test_old_connection_cleanup_cannot_remove_new_forward(self) -> None:
        first_token, second_token = "a" * 16, "b" * 16
        self.sockets(first_token)
        second_sockets = self.sockets(second_token)
        first = self.publication(first_token)
        second = self.publication(second_token)
        first.publish()
        second.publish()
        first.close()
        self.assertTrue(second.is_current())
        # Drain the startup probe, then communicate through the fixed GPG path.
        second_sockets["gpg"].accept()[0].close()
        with socket.socket(socket.AF_UNIX) as client:
            client.connect(str(self.gpg))
            with second_sockets["gpg"].accept()[0] as server:
                server.sendall(b"new connection")
                self.assertEqual(client.recv(64), b"new connection")
        self.assertEqual(
            (second.current / "ssh").resolve(),
            second.sockets["ssh"],
        )

    def test_disconnect_and_reconnect_preserve_client_paths(self) -> None:
        first_token, second_token = "a" * 16, "b" * 16
        self.sockets(first_token)
        first = self.publication(first_token)
        first.publish()
        target = self.gpg.readlink()
        first.close()
        self.assertTrue(self.gpg.is_symlink())
        self.assertFalse(self.gpg.exists())
        self.sockets(second_token)
        second = self.publication(second_token)
        second.publish()
        self.assertEqual(self.gpg.readlink(), target)
        self.assertEqual(self.gpg.resolve(), second.sockets["gpg"])

    def test_existing_local_agent_socket_is_never_replaced(self) -> None:
        forwarding.private_directory(self.gpg.parent)
        with socket.socket(socket.AF_UNIX) as local:
            local.bind(str(self.gpg))
            before = self.gpg.stat().st_ino
            self.sockets("a" * 16)
            publication = self.publication("a" * 16)
            with self.assertRaisesRegex(RuntimeError, "finish migration"):
                publication.publish()
            self.assertEqual(self.gpg.stat().st_ino, before)

    def test_failed_second_forward_keeps_current_pair(self) -> None:
        self.sockets("a" * 16)
        first = self.publication("a" * 16)
        first.publish()
        second = self.publication("b" * 16)
        with self.assertRaises(FileNotFoundError):
            second.publish()
        second.close()
        self.assertTrue(first.is_current())
        self.assertEqual(self.gpg.resolve(), first.sockets["gpg"])

    def test_receiver_rejects_untrusted_paths(self) -> None:
        with self.assertRaises(ValueError):
            forwarding.socket_paths(self.runtime, "../outside")
        self.runtime.chmod(0o755)
        with self.assertRaisesRegex(RuntimeError, "0700"):
            self.publication("a" * 16)

    def test_heartbeat_timeout_including_partial_line(self) -> None:
        read_fd, write_fd = os.pipe()
        with os.fdopen(read_fd) as reader, os.fdopen(write_fd, "w") as writer:
            writer.write("partial")
            writer.flush()
            with self.assertRaises(TimeoutError):
                forwarding.read_line(reader, 0.02)

    def test_gpgconf_named_path_is_not_percent_decoded(self) -> None:
        path = "/home/user%20name/.gnupg/S.gpg-agent"
        with patch.object(forwarding.subprocess, "check_output", return_value=path):
            self.assertEqual(forwarding.gpg_socket_path("gpgconf"), Path(path))

    def start_receiver(
        self,
        token: str,
        *,
        wait_ready: bool = True,
    ) -> subprocess.Popen[str]:
        gpgconf = self.root / "gpgconf"
        gpgconf.write_text(f"#!/bin/sh\nprintf '%s\\n' '{self.gpg}'\n")
        gpgconf.chmod(0o700)
        settings = self.root / "receiver.json"
        settings.write_text(
            json.dumps({
                "runtimeDirectory": str(self.runtime),
                "gpgconf": str(gpgconf),
            }),
        )
        process = subprocess.Popen(
            [
                sys.executable,
                str(Path(forwarding.__file__)),
                "receive",
                str(settings),
                token,
            ],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        self.addCleanup(self.stop_receiver, process)
        if process.stdout is None:
            self.fail("Missing receiver stdout")
        if wait_ready:
            self.assertEqual(forwarding.read_line(process.stdout, 5), "ready")
        return process

    @staticmethod
    def stop_receiver(process: subprocess.Popen[str]) -> None:
        if process.poll() is None:
            process.terminate()
            process.wait(timeout=5)
        for stream in (process.stdin, process.stdout, process.stderr):
            if stream is not None:
                stream.close()

    def test_live_receiver_overlap_and_eof(self) -> None:
        self.sockets("a" * 16)
        first = self.start_receiver("a" * 16)
        self.sockets("b" * 16)
        second = self.start_receiver("b" * 16)
        first.send_signal(signal.SIGTERM)
        self.assertEqual(first.wait(timeout=5), 0)
        self.assertEqual(
            self.gpg.resolve(),
            forwarding.socket_paths(self.runtime, "b" * 16)["gpg"],
        )
        if second.stdin is None or second.stdout is None:
            self.fail("Missing receiver pipes")
        forwarding.send_line(second.stdin, "ping")
        self.assertEqual(forwarding.read_line(second.stdout, 5), "pong")
        second.stdin.close()
        self.assertEqual(second.wait(timeout=5), 1)
        self.assertFalse(self.gpg.exists())

    def test_receiver_timeout_unpublishes_sockets(self) -> None:
        self.sockets("a" * 16)
        with (
            patch.object(forwarding, "gpg_socket_path", return_value=self.gpg),
            patch.object(forwarding, "read_line", side_effect=TimeoutError),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaises(TimeoutError),
        ):
            forwarding.receive(
                {"runtimeDirectory": str(self.runtime), "gpgconf": ""},
                "a" * 16,
            )
        self.assertFalse(self.gpg.exists())
        self.assertFalse((self.runtime / "dotfiles-agents/current").is_symlink())

    def test_source_timeout_terminates_ssh_for_launchd_retry(self) -> None:
        with (
            patch.object(forwarding.subprocess, "Popen") as popen,
            patch.object(forwarding, "read_line", side_effect=["ready", TimeoutError]),
            contextlib.redirect_stderr(io.StringIO()),
            self.assertRaises(TimeoutError),
        ):
            forwarding.supervise_connection(["ssh"], "gpg-connect-agent")
        popen.return_value.terminate.assert_called_once()
        popen.return_value.wait.assert_called_once_with(timeout=5)

    def test_receiver_clients_cannot_start_an_agent_during_an_outage(self) -> None:
        repository = Path(__file__).resolve().parents[1]
        (self.root / "common.conf").symlink_to(
            repository / "config/gnupg/receiver-common.conf",
        )
        with patch.dict(os.environ, GNUPGHOME=str(self.root)):
            self.gpg = forwarding.gpg_socket_path("gpgconf")
            for token in ("a" * 16, "b" * 16):
                # An ordinary client may run before first publication or while
                # the fixed socket is a dangling link between generations.
                subprocess.run(
                    ["gpg-connect-agent", "GETINFO pid", "/bye"],
                    capture_output=True,
                    timeout=10,
                    check=False,
                )
                try:
                    self.assertFalse(self.gpg.exists())
                finally:
                    if self.gpg.is_socket():
                        self.stop_test_agent()
                self.sockets(token)
                publication = self.publication(token)
                publication.publish()
                self.assertEqual(self.gpg.resolve(), publication.sockets["gpg"])
                publication.close()

    def stop_test_agent(self) -> None:
        subprocess.run(
            ["gpgconf", "--homedir", str(self.root), "--kill", "gpg-agent"],
            check=True,
            timeout=10,
        )

    def test_heartbeat_restores_stopped_agent_on_same_connection(self) -> None:
        self.sockets("a" * 16)
        receiver = self.start_receiver("a" * 16, wait_ready=False)
        stopped = False

        def agent_pid() -> str:
            response = subprocess.check_output(
                ["gpg-connect-agent", "--no-autostart", "GETINFO pid", "/bye"],
                text=True,
                timeout=10,
            )
            self.assertRegex(response, r"^D [0-9]+\nOK\n$")
            return response

        def after_heartbeat(_interval: float) -> None:
            nonlocal stopped
            if stopped:
                self.assertNotEqual(agent_pid(), original_pid)
                raise StopIteration
            self.assertEqual(agent_pid(), original_pid)
            self.stop_test_agent()
            stopped = True

        self.addCleanup(self.stop_test_agent)
        with patch.dict(os.environ, GNUPGHOME=str(self.root)):
            forwarding.ensure_gpg_agent("gpg-connect-agent")
            original_pid = agent_pid()
            with (
                patch.object(forwarding, "time", wraps=time) as clock,
                self.assertRaises(StopIteration),
            ):
                clock.sleep.side_effect = after_heartbeat
                forwarding.send_heartbeats(receiver, "gpg-connect-agent")

    @unittest.skipUnless(shutil.which("elvish"), "Elvish is not installed")
    def test_elvish_marker_replaces_stale_socket_even_during_outage(self) -> None:
        repository = Path(__file__).resolve().parents[1]
        module = "./config/elvish/lib/agent-forwarding"
        config_home = self.root / "config"
        marker = config_home / "agent-forwarding/ssh-auth-sock"
        marker.parent.mkdir(parents=True)
        environment = dict(
            os.environ,
            XDG_CONFIG_HOME=str(config_home),
            SSH_AUTH_SOCK="/old/vscode.sock",
        )
        command = [
            "elvish",
            "-norc",
            "-c",
            f"use {module}; agent-forwarding:refresh; echo $E:SSH_AUTH_SOCK",
        ]
        self.assertEqual(
            subprocess.check_output(
                command,
                env=environment,
                cwd=repository,
                text=True,
            ).strip(),
            "/old/vscode.sock",
        )
        marker.write_text("/stable/but-disconnected/ssh\n", encoding="utf-8")
        self.assertEqual(
            subprocess.check_output(
                command,
                env=environment,
                cwd=repository,
                text=True,
            ).strip(),
            "/stable/but-disconnected/ssh",
        )


if __name__ == "__main__":
    unittest.main()

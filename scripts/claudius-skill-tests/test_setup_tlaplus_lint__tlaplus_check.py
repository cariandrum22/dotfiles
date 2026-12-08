#!/usr/bin/env python3
# ruff: noqa: E501, S404
"""Behavior test of setup-tlaplus-lint/assets/tlaplus-check.sh.template (model mode).

tlc is a stub that prints output recorded from TLC 2.19 (nixpkgs tlaplus
1.7.4) for two models: M, which reaches 3 distinct states, and Z, whose Init
no state satisfies (0 distinct states; TLC still prints "No error has been
found" and exits 0). Paths in the recording are shortened. `timeout` is a
stub that runs its command. Set CLAUDIUS_TEST_BASH to run with another bash.
"""

import os
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TEMPLATE = (
    REPO / "config/claudius/skills/setup-tlaplus-lint/assets/tlaplus-check.sh.template"
)
BASH = os.environ.get("CLAUDIUS_TEST_BASH", "bash")

LOGS = {
    "M": """\
TLC2 Version 2.19 of 08 August 2024 (rev: 5a47802)
Running breadth-first search Model-Checking with fp 28 and seed -2834013135563467612 with 1 worker on 10 cores with 14564MB heap and 64MB offheap memory (Mac OS X 27.2.1 aarch64, Azul Systems, Inc. 1.8.0_492 x86_64, MSBDiskFPSet, DiskStateQueue).
Parsing file /work/M.tla
Parsing file /work/Naturals.tla
Semantic processing of module Naturals
Semantic processing of module M
Starting... (2026-12-08 09:44:50)
Computing initial states...
Finished computing initial states: 1 distinct state generated at 2026-12-08 09:44:50.
Model checking completed. No error has been found.
  Estimates of the probability that TLC did not check all reachable states
  because two distinct states had the same fingerprint:
  calculated (optimistic):  val = 1.6E-19
4 states generated, 3 distinct states found, 0 states left on queue.
The depth of the complete state graph search is 3.
The average outdegree of the complete state graph is 1 (minimum is 0, the maximum 1 and the 95th percentile is 1).
Finished in 00s at (2026-12-08 09:44:50)
""",
    "Z": """\
TLC2 Version 2.19 of 08 August 2024 (rev: 5a47802)
Running breadth-first search Model-Checking with fp 98 and seed -8272743498406875306 with 1 worker on 10 cores with 14564MB heap and 64MB offheap memory (Mac OS X 27.2.1 aarch64, Azul Systems, Inc. 1.8.0_492 x86_64, MSBDiskFPSet, DiskStateQueue).
Parsing file /work/Z.tla
Semantic processing of module Z
Starting... (2026-12-08 09:44:42)
Computing initial states...
Finished computing initial states: 0 distinct states generated at 2026-12-08 09:44:42.
Model checking completed. No error has been found.
  Estimates of the probability that TLC did not check all reachable states
  because two distinct states had the same fingerprint:
  calculated (optimistic):  val = 0.0
0 states generated, 0 distinct states found, 0 states left on queue.
The depth of the complete state graph search is 1.
Finished in 00s at (2026-12-08 09:44:42)
""",
}

STUB = """#!/bin/sh
for arg in "$@"; do spec="$arg"; done
cat "$TLC_LOG_DIR/$(basename "$spec" .tla).log"
"""

FAILURES: list[str] = []


def run(models: str, records: dict[str, str]) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        repo = root / "repo"
        bin_dir = root / "bin"
        logs = root / "logs"
        for path in (repo, bin_dir, logs):
            path.mkdir()
        for name, text in LOGS.items():
            (logs / f"{name}.log").write_text(text, encoding="utf-8")
        for name, text in (("tlc", STUB), ("timeout", '#!/bin/sh\nshift\nexec "$@"\n')):
            (bin_dir / name).write_text(text, encoding="utf-8")
            (bin_dir / name).chmod(stat.S_IRWXU)
        script = repo / "tlaplus-check.sh"
        script.write_text(TEMPLATE.read_text(encoding="utf-8"), encoding="utf-8")
        for module in ("M", "Z"):
            (repo / f"{module}.tla").write_text(
                f"---- MODULE {module} ----\n====\n",
                encoding="utf-8",
            )
            (repo / f"{module}.cfg").write_text(
                "INIT Init\nNEXT Next\n",
                encoding="utf-8",
            )
        for name, text in records.items():
            (repo / name).write_text(text, encoding="utf-8")
        (repo / "tla-models.txt").write_text(models, encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = f"{bin_dir}{os.pathsep}{env.get('PATH', '')}"
        env["TLC_LOG_DIR"] = str(logs)
        for key in (
            "TLA2TOOLS_JAR",
            "TLAPLUS_MODELS_FILE",
            "TLAPLUS_TLC_TIMEOUT_SECONDS",
        ):
            env.pop(key, None)
        return subprocess.run(
            [BASH, str(script), "model"],
            cwd=repo,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )


def expect(
    name: str,
    result: subprocess.CompletedProcess[str],
    code: int,
    text: str,
) -> None:
    output = result.stdout + result.stderr
    if result.returncode != code or text not in output:
        FAILURES.append(
            f"{name}: expected exit {code} with {text!r}, got {result.returncode}:\n{output}",
        )
    else:
        print(f"ok - {name}")


def main() -> int:
    if not TEMPLATE.is_file():
        sys.stderr.write(f"precondition failed: {TEMPLATE} missing\n")
        return 1
    records = {
        "M.cfg.assumptions.md": "Bounds reviewed.\n",
        "Z.cfg.assumptions.md": "Bounds reviewed.\n",
    }
    expect(
        "pass",
        run("M.tla M.cfg\n", records),
        0,
        "tlaplus-check: ok M.tla M.cfg (bounded run",
    )
    # M-07 item 3: 0 distinct states is a run that checked nothing.
    expect(
        "M-07.3 zero distinct states",
        run("Z.tla Z.cfg\n", records),
        1,
        "Z.cfg: TLC found no distinct state; nothing was checked",
    )
    expect(
        "pending assumptions record",
        run("M.tla M.cfg\n", {"M.cfg.assumptions.md": "TODO(user)\n"}),
        1,
        "still contains TODO(user)",
    )
    expect(
        "no model listed",
        run("# none\n", records),
        1,
        "lists no model executions; nothing was checked",
    )

    if FAILURES:
        sys.stderr.write("\n\n".join(FAILURES) + "\n")
        sys.stderr.write(f"{len(FAILURES)} case(s) failed\n")
        return 1
    print("all tlaplus-check cases passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

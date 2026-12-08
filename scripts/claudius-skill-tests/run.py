#!/usr/bin/env python3
"""Run every behavior test of the Claudius skill templates.

Discovers ``test_*.py`` next to this file, runs each in its own process with
the current interpreter, and prints a summary. Fails when any test fails,
times out, or when no test is found (nothing was checked).

Usage: run.py [NAME-SUBSTRING ...]   (run only the matching tests)
"""

from __future__ import annotations

import os
import subprocess  # noqa: S404 - Runs only the tests in this directory.
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

HERE = Path(__file__).resolve().parent
TIMEOUT = 900
MINIMUM_PYTHON = (3, 15)
# A git hook exports these for the outer repository; the tests' own fixture
# repositories would otherwise read and write the outer index.
OUTER_GIT_ENV = (
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_INDEX_FILE",
    "GIT_OBJECT_DIRECTORY",
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_COMMON_DIR",
    "GIT_PREFIX",
    "GIT_NAMESPACE",
    "GIT_QUARANTINE_PATH",
)


def run_one(test: Path) -> tuple[Path, int, str, float]:
    start = time.monotonic()
    env = {k: v for k, v in os.environ.items() if k not in OUTER_GIT_ENV}
    try:
        result = subprocess.run(
            [sys.executable, str(test)],
            cwd=HERE.parents[1],
            env=env,
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
            check=False,
            stdin=subprocess.DEVNULL,
        )
    except subprocess.TimeoutExpired as error:
        output = f"{error.stdout or ''}{error.stderr or ''}\ntimed out after {TIMEOUT}s"
        return test, 124, output, time.monotonic() - start
    return (
        test,
        result.returncode,
        result.stdout + result.stderr,
        time.monotonic() - start,
    )


def main(argv: list[str]) -> int:
    if sys.version_info < MINIMUM_PYTHON:
        print(
            "claudius skill behavior tests: Python 3.15 or newer is required, "
            f"running {sys.version.split()[0]}",
            file=sys.stderr,
        )
        return 1
    tests = sorted(HERE.glob("test_*.py"))
    if argv:
        tests = [test for test in tests if any(word in test.name for word in argv)]
    if not tests:
        print(
            f"claudius skill behavior tests: no test_*.py found in {HERE}"
            + (f" matching {argv}" if argv else "")
            + "; nothing was checked",
            file=sys.stderr,
        )
        return 1

    workers = max(1, min(len(tests), os.cpu_count() or 1))
    with ThreadPoolExecutor(max_workers=workers) as pool:
        results = list(pool.map(run_one, tests))

    failed = [result for result in results if result[1] != 0]
    for test, code, _output, seconds in results:
        status = "ok  " if code == 0 else "FAIL"
        print(f"{status} {test.name} ({seconds:.1f}s)")
    for test, code, output, _seconds in failed:
        print(f"\n--- {test.name} exited {code} ---", file=sys.stderr)
        print(output.rstrip(), file=sys.stderr)
    print(
        f"\n{len(results) - len(failed)} passed, {len(failed)} failed "
        f"of {len(results)} behavior test file(s)",
    )
    return 1 if failed else 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))

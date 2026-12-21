#!/usr/bin/env python3
"""Run the whole test suite on one machine in about two minutes.

    python scripts/ci/full_suite.py run               # all tests but the nightly-only ones
    python scripts/ci/full_suite.py run --all         # every test, as the nightly run
    python scripts/ci/full_suite.py refresh JUNIT...  # refresh default timings and nightly-only tests
    python scripts/ci/full_suite.py refresh --all JUNIT...  # refresh full run timings only

``run`` starts one pytest process per worker. Each process collects only its
own files; pytest-xdist would collect the whole suite in every worker. Files in
``serial_tests.txt`` watch shared folders and run alone afterwards.

``nightly_only_tests.txt`` lists the tests left to the nightly run. Only this
script reads it: plain ``pytest``, the nightly shards, the pull request gate and
the release workflow run the same tests as before.
``full_suite_seconds.json`` balances the default run. ``nightly_seconds.json``
includes the slow cases, so the longest files can start on separate workers.
"""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
CI = ROOT / "scripts/ci"
NIGHTLY_ONLY = CI / "nightly_only_tests.txt"
SECONDS = CI / "full_suite_seconds.json"
ALL_SECONDS = CI / "nightly_seconds.json"
SERIAL = CI / "serial_tests.txt"
REPORTS = ROOT / "reports/full-suite"
HEADER = """\
# Tests that only the nightly run executes; scripts/ci/full_suite.py leaves them out.
# An entry names a file, a class or a test function (all its parameters).
# Rewrite with: python scripts/ci/full_suite.py refresh JUNIT...
"""


def read_list(path: Path) -> list[str]:
    if not path.is_file():
        return []
    lines = (line.strip() for line in path.read_text(encoding="utf-8").splitlines())
    return [line for line in lines if line and not line.startswith("#")]


def test_files(root: Path = ROOT) -> list[str]:
    """Candidate test files. pytest still applies its own ignore rules to them."""
    found = {path for pattern in ("test_*.py", "*_test.py") for path in (root / "tests").rglob(pattern)}
    return sorted(path.relative_to(root).as_posix() for path in found)


def split(files: list[str], seconds: dict[str, float], workers: int, root: Path = ROOT) -> list[list[str]]:
    """Longest file first, each to the least loaded process."""
    def cost(name: str) -> float:
        # Collection and unlisted files: about a second per megabyte plus a fixed part.
        return seconds.get(name, 0.0) + 0.01 + (root / name).stat().st_size / 4e5

    shares: list[list[str]] = [[] for _ in range(workers)]
    load = [0.0] * workers
    for name in sorted(files, key=lambda item: (-cost(item), item)):
        index = load.index(min(load))
        shares[index].append(name)
        load[index] += cost(name)
    return shares


def start(label: str, files: list[str], nightly_only: list[str], extra: list[str], temp: str) -> subprocess.Popen:
    share = REPORTS / f"{label}.json"
    share.write_text(json.dumps({"files": files, "nightly_only": nightly_only}), encoding="utf-8")
    env = dict(os.environ, FULL_SUITE_SHARD=str(share))
    env["PYTHONPATH"] = os.pathsep.join(filter(None, (str(CI), env.get("PYTHONPATH"))))
    env.setdefault("LLM_WIKI_PATH", str(ROOT))
    env["PATH"] = os.pathsep.join((str(Path(sys.executable).parent), env.get("PATH", "")))  # ruff and others
    # Processes that share pytest's temp root delete each other's old folders.
    env["PYTEST_DEBUG_TEMPROOT"] = str(Path(temp) / label)
    Path(env["PYTEST_DEBUG_TEMPROOT"]).mkdir()
    for name in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
        env.setdefault(name, "1")  # one process per core already
    command = [sys.executable, "-m", "pytest", "tests", "-p", "shard_plugin", "-p", "no:randomly", "-p", "no:sugar",
               "--no-header", "-q", "-rfE", "--tb=short", "--continue-on-collection-errors",
               f"--junitxml={REPORTS / label}.xml", "-o", "junit_family=xunit1", *extra]
    if nightly_only:
        command += ["-m", "not slow"]
    log = (REPORTS / f"{label}.log").open("w", encoding="utf-8")
    return subprocess.Popen(command, cwd=ROOT, env=env, stdout=log, stderr=subprocess.STDOUT)


def report(label: str, code: int) -> None:
    lines = (REPORTS / f"{label}.log").read_text(encoding="utf-8", errors="replace").splitlines()
    for line in lines:
        if line.startswith(("FAILED ", "ERROR ")):
            print(line)
    result = [line for line in lines if re.search(r" in [0-9.]+s\b", line)]
    print(f"{label}: exit {code}; {result[-1].strip('= ') if result else 'no result line, see the log'}")


def file_seconds(*, include_nightly: bool) -> dict[str, float]:
    path = ALL_SECONDS if include_nightly else SECONDS
    return json.loads(path.read_text(encoding="utf-8")) if path.is_file() else {}


def command_run(args: argparse.Namespace) -> int:
    began = time.monotonic()
    REPORTS.mkdir(parents=True, exist_ok=True)
    for old in REPORTS.glob("*.xml"):
        old.unlink()
    nightly_only = [] if args.all else read_list(NIGHTLY_ONLY)
    seconds = file_seconds(include_nightly=args.all)
    serial = [name for name in read_list(SERIAL) if (ROOT / name).is_file()]
    skipped = {*serial, *nightly_only}  # a file listed whole need not be collected
    shares = split([name for name in test_files() if name not in skipped], seconds, args.workers)
    with tempfile.TemporaryDirectory(prefix="full-suite-", ignore_cleanup_errors=True) as temp:
        runs = {f"process-{i + 1}": start(f"process-{i + 1}", share, nightly_only, args.pytest_args, temp)
                for i, share in enumerate(shares) if share}
        codes = {label: process.wait() for label, process in runs.items()}
        if serial:
            codes["serial"] = start("serial", serial, nightly_only, args.pytest_args, temp).wait()
    for label, code in codes.items():
        report(label, code)
    print(f"full suite: {time.monotonic() - began:.0f} s with {args.workers} processes; logs in {REPORTS}")
    return 0 if all(code in (0, 5) for code in codes.values()) else 1  # 5: no test left to run


def node(case: ET.Element) -> tuple[str, str]:
    """File and node ID, without parameters, of a JUnit (xunit1) case."""
    name = case.get("file") or ""
    if name and not name.startswith("tests/"):  # a Hypothesis state machine reports the library's file
        words = (case.get("classname") or "").split(".")
        paths = ("/".join(words[:end]) + ".py" for end in range(len(words), 0, -1))
        name = next((path for path in paths if (ROOT / path).is_file()), "")
    module = name.removesuffix(".py").replace("/", ".")
    inner = (case.get("classname") or "").removeprefix(module).strip(".")
    parts = [name, *[part for part in inner.split(".") if part], (case.get("name") or "").split("[", 1)[0]]
    return name, "::".join(parts)


def measure(paths: list[Path]) -> tuple[dict[str, list[float]], dict[str, str]]:
    times: dict[str, list[float]] = defaultdict(list)
    files: dict[str, str] = {}
    for path in paths:
        for case in ET.parse(path).getroot().iter("testcase"):
            name, nodeid = node(case)
            if name:
                times[nodeid].append(float(case.get("time") or 0))
                files[nodeid] = name
    return times, files


def write_seconds(path: Path, times: Counter[str], minimum: float) -> None:
    weights = {name: round(value, 1) for name, value in sorted(times.items()) if value > minimum}
    path.write_text(json.dumps(weights, indent=0) + "\n", encoding="utf-8")


def command_refresh(args: argparse.Namespace) -> int:
    """A function is nightly-only when its tests take longer than the limit on average.

    With ``--add`` the JUnit files come from a run without the listed tests. When a
    file that already has entries still holds a test over a second, its cost is a
    shared fixture that moved to the next test, so the whole file is listed.
    """
    paths = [found for path in args.junit for found in (sorted(path.rglob("*.xml")) if path.is_dir() else [path])]
    times, files = measure(paths)
    if getattr(args, "all", False):
        # The nightly sweep alone can take as long as a full share of other files.
        # Keep its weight out of the default run, which deselects those cases.
        totals: Counter[str] = Counter()
        for nodeid, values in times.items():
            totals[files[nodeid]] += sum(values)
        write_seconds(ALL_SECONDS, totals, minimum=1.0)
        return 0
    keep = set(read_list(NIGHTLY_ONLY)) if args.add else set()
    listed = keep | {nodeid for nodeid, values in times.items() if sum(values) / len(values) > args.limit}
    partly = {entry.split("::", 1)[0] for entry in keep}
    listed |= {files[nodeid] for nodeid, values in times.items()
               if files[nodeid] in partly and max(values) > 1.0}
    listed = {entry for entry in listed if "::" not in entry or entry.split("::", 1)[0] not in listed}
    NIGHTLY_ONLY.write_text(HEADER + "".join(f"{entry}\n" for entry in sorted(listed)), encoding="utf-8")
    rest: Counter[str] = Counter()
    for nodeid, values in times.items():
        if nodeid not in listed and files[nodeid] not in listed:
            rest[files[nodeid]] += sum(values)
    write_seconds(SECONDS, rest, minimum=0.3)
    print(f"{len(listed)} nightly-only entries; {sum(rest.values()):.0f} s left in {len(rest)} files")
    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    runner = commands.add_parser("run", help="run the suite")
    runner.add_argument("--workers", type=int, default=os.cpu_count() or 4)
    runner.add_argument("--all", action="store_true", help="include the nightly-only tests")
    runner.add_argument("pytest_args", nargs="*", help="extra pytest arguments, after --")
    refresh = commands.add_parser("refresh", help="rewrite the nightly-only list and the file times")
    refresh.add_argument("junit", nargs="+", type=Path)
    refresh.add_argument("--limit", type=float, default=0.05, help="seconds per test")
    mode = refresh.add_mutually_exclusive_group()
    mode.add_argument("--all", action="store_true", help="update only the file weights for run --all")
    mode.add_argument("--add", action="store_true", help="keep the entries already listed")
    args = parser.parse_args(argv)
    return {"run": command_run, "refresh": command_refresh}[args.command](args)


if __name__ == "__main__":
    raise SystemExit(main())

"""Find unmarked tests that would start licensed OrcFxAPI work on a licensed host.

``tests/contracts/test_solver_marker_coverage.py`` scans test source statically
and does not follow calls into ``src``.  This audit covers that gap at run time:
it puts a recording stand-in for ``OrcFxAPI`` first on ``PYTHONPATH``, so every
``import OrcFxAPI`` succeeds as it would on a licensed host, runs pytest with
the repository's default ``solver`` deselection, and reports each test that
called a licence-taking entry point (``Model``, ``Diffraction`` and any method
reached through them).  Version probes (``DLLVersion``, ``Version``) are not
counted.

The stand-in returns placeholder objects, so tests written for an absent
OrcFxAPI may fail under it; a failure here is not evidence of a failure on a
licensed host.  Only the recorded calls are the audit's result.

Usage (from the repository root, in the test environment)::

    python scripts/ci/orcfxapi_reach_audit.py tests/solvers tests/orcawave -- -n 4

Exit status: 0 when no unmarked test reaches OrcFxAPI, 1 when any does,
2 when pytest could not run.  Issue #5278.
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

PROBES = {"DLLVersion", "Version"}
LICENSED_ROOTS = {"Model", "Diffraction"}

FAKE_MODULE = '''\
"""Recording stand-in for OrcFxAPI (orcfxapi_reach_audit.py)."""
import json, os

_LOG = os.environ["ORCFXAPI_REACH_LOG"]


def _record(name):
    test = os.environ.get("PYTEST_CURRENT_TEST", "<collection>")
    with open(_LOG, "a", encoding="utf-8") as fh:
        fh.write(json.dumps({"test": test, "call": name}) + "\\n")


class _Placeholder:
    def __init__(self, name):
        object.__setattr__(self, "_name", name)

    def __getattr__(self, attr):
        if attr.startswith("__"):
            raise AttributeError(attr)
        return _Placeholder(self._name + "." + attr)

    def __setattr__(self, attr, value):
        pass

    def __call__(self, *args, **kwargs):
        _record(self._name)
        return _Placeholder(self._name + "()")

    def __iter__(self):
        return iter(())

    def __len__(self):
        return 0

    def __getitem__(self, key):
        return _Placeholder(self._name + "[]")


class OrcaFlexError(Exception):
    pass


class DLLError(Exception):
    pass


def DLLVersion():
    _record("DLLVersion")
    return "0.0-audit"


def __getattr__(name):
    if name.startswith("__"):
        raise AttributeError(name)
    return _Placeholder(name)
'''


def licensed(call: str) -> bool:
    """True for a call rooted at a licence-taking constructor."""
    root = call.split(".", 1)[0].removesuffix("()").split("(", 1)[0]
    return call not in PROBES and root in LICENSED_ROOTS


def summarise(lines: list[str]) -> dict[str, list[str]]:
    """Map each test id to the sorted licensed calls it made."""
    reaches: dict[str, set[str]] = {}
    for line in lines:
        if not line.strip():
            continue
        record = json.loads(line)
        if not licensed(record["call"]):
            continue
        test = record["test"].rsplit(" (", 1)[0]
        reaches.setdefault(test, set()).add(record["call"])
    return {test: sorted(calls) for test, calls in sorted(reaches.items())}


def main(argv: list[str] | None = None) -> int:
    argv = list(sys.argv[1:] if argv is None else argv)
    extra: list[str] = []
    if "--" in argv:
        cut = argv.index("--")
        argv, extra = argv[:cut], argv[cut + 1 :]
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("paths", nargs="+", help="test files or directories")
    parser.add_argument("--json", type=Path, help="also write the result here")
    args = parser.parse_args(argv)

    with tempfile.TemporaryDirectory(prefix="orcfxapi-audit-") as tmp:
        tmp_path = Path(tmp)
        (tmp_path / "OrcFxAPI.py").write_text(FAKE_MODULE, encoding="utf-8")
        log = tmp_path / "calls.jsonl"
        log.touch()
        env = dict(os.environ)
        env["PYTHONPATH"] = os.pathsep.join(
            p for p in (str(tmp_path), env.get("PYTHONPATH", "")) if p
        )
        env["ORCFXAPI_REACH_LOG"] = str(log)
        cmd = [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider",
               "-m", "not solver", *args.paths, *extra]
        proc = subprocess.run(cmd, env=env, check=False)
        if proc.returncode not in (0, 1):  # 1 = some tests failed under the stand-in
            print(f"pytest did not complete (exit {proc.returncode})", file=sys.stderr)
            return 2
        reaches = summarise(log.read_text(encoding="utf-8").splitlines())

    if args.json:
        args.json.write_text(json.dumps(reaches, indent=2) + "\n", encoding="utf-8")
    if not reaches:
        print("No unmarked test reached OrcFxAPI.")
        return 0
    print(f"{len(reaches)} unmarked test(s) reached OrcFxAPI:")
    for test, calls in reaches.items():
        print(f"  {test}: {', '.join(calls)}")
    return 1


if __name__ == "__main__":
    raise SystemExit(main())

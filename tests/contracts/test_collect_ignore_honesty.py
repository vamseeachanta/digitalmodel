# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Every ``tests/conftest.py`` ``collect_ignore`` entry must still be needed (#1923).

The audit in #1923 found ``collect_ignore`` entries whose stated reasons did
not survive measurement: modules hidden as "not collectable" that collected
and passed, and one entry that was wholly inert because the module already
skipped itself with ``pytest.importorskip``.  A comment cannot be trusted to
stay true, so this guard measures each entry instead.

``collect_ignore`` is not consulted for a path named explicitly on the command
line, so collecting every entry by name shows what the entry is hiding.  Each
entry must be in exactly one of two states:

* collection fails (an import error), which is what the list is for; or
* the module collects, and it is named in ``COLLECTS_BUT_RED`` with the
  measured reason it is still excluded.

A module that skips itself at collection is an inert entry and fails the
guard: the skip already keeps it out of the run, and the entry only hides
that skip reason from the summary.  A module that collects but is not in the
ledger fails the guard: its tests may be green and nobody would know.
"""

from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
MARKITDOWN_CONVERTER = "tests/workflows/standalone/markitdown/test_converter.py"

# These modules collect when their dependencies are available. Each key names
# a live collect_ignore entry and its value records the runtime failure.
COLLECTS_BUT_RED = {
    "tests/workflows/orcawave/test_mcp_server_init.py": (
        "2 of 2 fail: OrcaWaveMCPServer uses a pre-2.x FastMCP API (#4980)"
    ),
    "tests/workflows/orcawave/test_end_to_end.py": (
        "3 of 11 fail importing the removed src.mcp.orcawave tree"
    ),
    MARKITDOWN_CONVERTER: (
        "3 tests patch markitdown.MarkItDown after converter.py imported the class"
    ),
    "tests/hydrodynamics/hull_library/test_hull_library_expansion.py": (
        "WRK-110 hull profiles, panels and catalog entries are not in data/"
    ),
}

PLUGIN = '''
import json
from pathlib import Path

modules = {}

def pytest_collectreport(report):
    if "::" not in report.nodeid and report.nodeid.endswith(".py"):
        modules[report.nodeid] = report.outcome

def pytest_sessionfinish(session, exitstatus):
    counts = {}
    for item in session.items:
        path = item.nodeid.split("::", 1)[0]
        counts[path] = counts.get(path, 0) + 1
    Path("collection.json").write_text(
        json.dumps({"modules": modules, "items": counts}), encoding="utf-8"
    )
'''


def _collect_ignore_entries(root: Path = ROOT) -> list[str]:
    """Load ``collect_ignore`` from tests/conftest.py as root-relative paths."""
    conftest = root / "tests" / "conftest.py"
    spec = importlib.util.spec_from_file_location("_dm1923_tests_conftest", conftest)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    entries = list(getattr(module, "collect_ignore", []))
    assert entries, "tests/conftest.py defines no collect_ignore entries"
    return [
        (conftest.parent / entry).resolve().relative_to(root).as_posix()
        for entry in entries
    ]


def _collect(entries: list[str], work: Path) -> tuple[dict, str]:
    env = {
        key: value for key, value in os.environ.items()
        if not key.startswith(("GIT_", "PYTEST_"))
    }
    env["PYTHONDONTWRITEBYTECODE"] = "1"
    env["PYTHONPATH"] = os.pathsep.join(map(str, (work, ROOT / "src")))
    (work / "collect_ignore_probe.py").write_text(PLUGIN, encoding="utf-8")
    completed = subprocess.run(
        [sys.executable, "-m", "pytest", "-c", str(ROOT / "pytest.ini"),
         "--rootdir", str(ROOT), *[str(ROOT / entry) for entry in entries],
         "--collect-only", "-q", "-p", "no:cacheprovider", "-p", "no:randomly",
         "-p", "collect_ignore_probe", "--basetemp", str(work / "temp")],
        cwd=work, env=env, capture_output=True, text=True, timeout=300,
        creationflags=subprocess.CREATE_NO_WINDOW if os.name == "nt" else 0,
    )
    output = completed.stdout + completed.stderr
    report = work / "collection.json"
    assert report.is_file(), output
    return json.loads(report.read_text(encoding="utf-8")), output


def test_ledger_names_live_entries():
    """A stale ledger line is licence for an entry that no longer exists."""
    entries = set(_collect_ignore_entries())
    stale = sorted(set(COLLECTS_BUT_RED) - entries)
    assert not stale, f"COLLECTS_BUT_RED names paths not in collect_ignore: {stale}"


def test_ignore_paths_are_relative_to_the_declaring_conftest(tmp_path, monkeypatch):
    tests = tmp_path / "tests"
    tests.mkdir()
    (tests / "conftest.py").write_text(
        "from pathlib import Path\n"
        "collect_ignore = ['nested/test_a.py', Path(__file__).with_name('test_b.py')]\n",
        encoding="utf-8",
    )
    monkeypatch.chdir(tmp_path)
    assert _collect_ignore_entries(tmp_path) == ["tests/nested/test_a.py", "tests/test_b.py"]


def test_markitdown_exclusion_when_extra_is_importable(tmp_path):
    # Collection needs the import only. No document conversion runs in the probe.
    (tmp_path / "markitdown.py").write_text("MarkItDown = object\n", encoding="utf-8")
    result, output = _collect([MARKITDOWN_CONVERTER], tmp_path)
    assert result["items"].get(MARKITDOWN_CONVERTER, 0) > 0, output
    if MARKITDOWN_CONVERTER in _collect_ignore_entries():
        assert MARKITDOWN_CONVERTER in COLLECTS_BUT_RED


def test_every_collect_ignore_entry_is_still_needed(tmp_path):
    entries = _collect_ignore_entries()
    result, output = _collect(entries, tmp_path)
    modules, items = result["modules"], result["items"]

    # Vacuity guard: the probe saw every entry, so a missing report cannot pass.
    unseen = sorted(set(entries) - set(modules))
    assert not unseen, f"no collection report for {unseen}\n{output}"

    inert = sorted(e for e in entries if modules[e] == "skipped")
    assert not inert, (
        f"collect_ignore entries {inert} skip themselves at collection; the "
        "entry is inert and only hides the skip reason (#1923). Delete it."
        f"\n{output}"
    )

    hidden = sorted(
        e for e in entries
        if modules[e] == "passed" and e not in COLLECTS_BUT_RED
    )
    assert not hidden, (
        f"collect_ignore entries {hidden} collect "
        f"{[items.get(e, 0) for e in hidden]} test(s) cleanly, so the entry may "
        "be hiding green tests (#1923). Run them; remove the entry, or record "
        "the measured blocker in COLLECTS_BUT_RED."
        f"\n{output}"
    )
    # A ledger entry is allowed to fail collection as well: test_end_to_end.py
    # needs aiohttp, which the [test] extra declares but a bare environment may
    # lack.  Whether the entry collects therefore depends on installed extras.

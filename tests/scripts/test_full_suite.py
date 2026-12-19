"""scripts/ci/full_suite.py: shares cover every file once, and nothing is left out silently."""

from __future__ import annotations

import argparse
import importlib.util
import json
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]


def load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / f"scripts/ci/{name}.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


full_suite = load("full_suite")
shard_plugin = load("shard_plugin")


def test_split_gives_every_file_to_one_process_and_balances(tmp_path):
    names = [f"test_{i}.py" for i in range(20)]
    for name in names:
        (tmp_path / name).write_text("", encoding="utf-8")
    shares = full_suite.split(names, {"test_3.py": 9.0, "test_7.py": 8.0}, 3, tmp_path)
    assert sorted(name for share in shares for name in share) == sorted(names)
    homes = [next(i for i, share in enumerate(shares) if name in share) for name in ("test_3.py", "test_7.py")]
    assert homes[0] != homes[1]  # the two long files do not share a process


@pytest.mark.parametrize("nodeid, expected", [
    ("tests/a/test_x.py::test_one", True),
    ("tests/a/test_x.py::test_one[case::1]", True),
    ("tests/a/test_x.py::test_one_more", False),
    ("tests/a/test_y.py::TestC::test_two", True),
    ("tests/a/test_z.py::test_any", True),
    ("tests/a/test_zz.py::test_any", False),
])
def test_entries_name_a_function_a_class_or_a_file(nodeid, expected):
    entries = frozenset({"tests/a/test_x.py::test_one", "tests/a/test_y.py::TestC", "tests/a/test_z.py"})
    assert shard_plugin.is_listed(nodeid, entries) is expected


def test_every_entry_names_an_existing_file():
    entries = full_suite.read_list(full_suite.NIGHTLY_ONLY)
    missing = sorted({entry.split("::", 1)[0] for entry in entries
                      if not (ROOT / entry.split("::", 1)[0]).is_file()})
    assert entries and missing == []


def test_no_gate_or_workflow_reads_the_list():
    """Only full_suite.py may leave these tests out; the nightly run must keep them."""
    readers = [path for folder in (".github", ".claude") for path in (ROOT / folder).rglob("*")
               if path.suffix in {".yml", ".yaml"} and "nightly_only_tests" in path.read_text(encoding="utf-8")]
    assert readers == []


def junit(path: Path, cases: dict[str, float]) -> Path:
    body = "".join(f'<testcase file="tests/{name.split(":")[0]}" classname="tests.{name.split(":")[0][:-3]}" '
                   f'name="{name.split(":")[1]}" time="{seconds}"/>' for name, seconds in cases.items())
    path.write_text(f"<testsuites><testsuite>{body}</testsuite></testsuites>", encoding="utf-8")
    return path


def test_refresh_lists_slow_functions_then_files_with_a_costly_fixture(tmp_path, monkeypatch):
    monkeypatch.setattr(full_suite, "NIGHTLY_ONLY", tmp_path / "list.txt")
    monkeypatch.setattr(full_suite, "SECONDS", tmp_path / "seconds.json")
    first = junit(tmp_path / "first.xml", {"test_a.py:test_first": 5.0, "test_a.py:test_second": 0.01,
                                           "test_b.py:test_p[1]": 0.4, "test_b.py:test_p[2]": 0.02,
                                           "test_c.py:test_quick": 0.01})
    full_suite.command_refresh(argparse.Namespace(junit=[first], limit=0.1, add=False))
    assert full_suite.read_list(full_suite.NIGHTLY_ONLY) == ["tests/test_a.py::test_first", "tests/test_b.py::test_p"]
    # Without test_first, its shared set-up runs in test_second.
    second = junit(tmp_path / "second.xml", {"test_a.py:test_second": 5.0, "test_c.py:test_quick": 0.4})
    full_suite.command_refresh(argparse.Namespace(junit=[second], limit=0.5, add=True))
    assert full_suite.read_list(full_suite.NIGHTLY_ONLY) == ["tests/test_a.py", "tests/test_b.py::test_p"]
    assert json.loads(full_suite.SECONDS.read_text(encoding="utf-8")) == {"tests/test_c.py": 0.4}


def test_a_test_defined_outside_its_file_is_named_by_its_class():
    """A hypothesis state machine's runTest is defined in hypothesis/stateful.py."""
    from xml.etree import ElementTree as ET
    case = ET.fromstring('<testcase file=".venv/lib/python3.12/site-packages/hypothesis/stateful.py" '
                         'classname="tests.test_engine.TestEngineStatefulCase" name="runTest" time="4.2"/>')
    assert full_suite.node(case) == ("tests/test_engine.py", "tests/test_engine.py::TestEngineStatefulCase::runTest")

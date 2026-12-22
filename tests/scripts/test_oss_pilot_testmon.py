"""The testmon pilot's selection scope and failure accounting (OSS dev-tooling scout).

pytest-testmon is optional and not a dependency of this repository; without it
the module skips.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import pytest

pytest.importorskip("testmon")

ROOT = Path(__file__).resolve().parents[2]
PILOT = ROOT / "scripts/oss_pilots/testmon_vs_fast_gate.py"


@pytest.fixture(scope="module")
def pilot():
    spec = importlib.util.spec_from_file_location("testmon_vs_fast_gate", PILOT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_detects_testmon_in_this_interpreter(pilot):
    assert pilot.has_testmon(sys.executable)


def test_scope_adds_directories_the_gate_selects_from(pilot, tmp_path):
    for name in ("a/test_1.py", "a/test_2.py", "a/sub/test_3.py", "b/test_4.py",
                 "contracts/test_c1.py", "contracts/test_c2.py", "contracts/test_c3.py",
                 "contracts/test_c4.py"):
        path = tmp_path / "tests" / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("", encoding="utf-8")
    selection = {
        "selected": ["tests/a/test_1.py", "tests/a/test_2.py", "tests/b/test_4.py",
                     "tests/contracts/test_c1.py", "tests/contracts/test_c2.py",
                     "tests/contracts/test_c3.py"],
        "whole": ["tests/contracts/test_c1.py"],
    }
    scope = pilot.scope_files(selection, dir_min=2, root=tmp_path)
    # a/ reaches the threshold and is taken whole; b/ does not; contracts/ never is.
    assert "tests/a/sub/test_3.py" in scope
    assert "tests/contracts/test_c4.py" not in scope
    assert set(selection["selected"]) <= set(scope)
    assert len(scope) == 7


def test_counts_only_tests_that_passed_at_the_base(pilot, tmp_path):
    xml = tmp_path / "r.xml"
    xml.write_text(
        '<testsuites><testsuite>'
        '<testcase classname="m" name="ok"/>'
        '<testcase classname="m" name="bad"><failure/></testcase>'
        '<testcase classname="m" name="err"><error/></testcase>'
        '<testcase classname="m" name="skip"><skipped/></testcase>'
        '</testsuite></testsuites>',
        encoding="utf-8",
    )
    variant = pilot.junit_outcomes(xml)
    assert variant == {"m::ok": "passed", "m::bad": "failed", "m::err": "failed", "m::skip": "skipped"}
    base = {"m::ok": "passed", "m::bad": "passed", "m::err": "failed"}
    assert pilot.new_failures(base, variant) == {"m::bad"}
    assert pilot.junit_outcomes(tmp_path / "missing.xml") == {}

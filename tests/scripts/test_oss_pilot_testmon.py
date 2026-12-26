"""Selection, failure accounting and optional wiring for the testmon pilot."""

from __future__ import annotations

import importlib.util
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
PILOT = ROOT / "scripts/oss_pilots/testmon_vs_fast_gate.py"


@pytest.fixture(scope="module")
def pilot():
    spec = importlib.util.spec_from_file_location("testmon_vs_fast_gate", PILOT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_detects_testmon_in_this_interpreter(pilot):
    pytest.importorskip("testmon")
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


def test_cross_check_counts_targets_and_distinct_failures():
    report = (ROOT / "docs/ci/testmon-cross-check.md").read_text(encoding="utf-8")
    runs = json.loads((ROOT / "docs/ci/testmon-cross-check-results.json").read_text())
    assert "| Scope targets |" in report
    # At 05899b073 the default scope adds 925 test paths from ff7b410a
    # beyond the gate selection. The recorded run used --dir-min 1000.
    atlas = next(row for row in runs if row["pr"] == 5682)
    assert atlas["scope_files"] == atlas["gate_files"] == 206
    assert f'{atlas["gate_files"] + 925:,} targets' in report
    totals = []
    for key in ("fast_gate", "testmon"):
        tests = sum(row[key]["tests"] for row in runs)
        seconds = sum(row[key]["seconds"] for row in runs)
        caught = sum(len(row[key]["caught"]) for row in runs)
        totals.append(f"{tests:,} / {seconds:.1f} / {caught}")
    misses = [0, 0]
    for row in runs:
        gate = set(row["fast_gate"]["caught"])
        testmon = set(row["testmon"]["caught"])
        assert gate | testmon == set(row["regressions"])
        misses[0] += len(gate - testmon)
        misses[1] += len(testmon - gate)
        missing = row["gate_files"] - row["fast_gate"]["files"]
        assert row["scope_files"] - missing == row["reference"]["files"] == row["testmon"]["files"]
    breaks = sum(len(row["regressions"]) for row in runs)
    assert " | ".join(f"**{v}**" for v in (breaks, *totals, *misses)) in report


@pytest.mark.skipif(os.name != "posix" or not shutil.which("make"), reason="requires POSIX make")
def test_testmon_retries_incomplete_install_and_sets_path(tmp_path):
    # Simulate an interrupted install with a working interpreter but no plugin.
    venv = tmp_path / "test env"
    bin_dir = venv / "bin"
    bin_dir.mkdir(parents=True)
    (venv / "pyvenv.cfg").touch()
    python = bin_dir / "python"
    python.write_text('#!/bin/sh\ntest -f installed && test "$(command -v python)" = "$0"\n')
    python.chmod(0o755)
    uv = tmp_path / "uv"
    uv.write_text('#!/bin/sh\ntest "$1 $2" = "pip install" && touch installed\n')
    uv.chmod(0o755)
    subprocess.run(
        ["make", "-f", str(ROOT / "Makefile"), "testmon-check", f"TESTMON_VENV={venv}"],
        cwd=tmp_path, env={**os.environ, "PATH": f"{tmp_path}:{os.environ['PATH']}"},
        check=True,
    )

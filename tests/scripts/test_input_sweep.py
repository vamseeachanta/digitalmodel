"""Small synthetic inputs only. The repository sweep stays outside CI."""

import multiprocessing as mp
import sys
from collections import Counter

import pytest

from scripts.audits import input_sweep as sweep

pytestmark = pytest.mark.skipif(
    "fork" not in mp.get_all_start_methods(), reason="fork required"
)


def test_isolated_sweep(tmp_path, monkeypatch):
    package = tmp_path / "toy"
    package.mkdir()
    (package / "__init__.py").write_text("")
    (package / "checks.py").write_text("""
import math
import time
from dataclasses import dataclass
from pathlib import Path

def check(x: float, *, factor=2):
    return {"passes": not x * factor > 10, "value": x * factor}

@dataclass(frozen=True)
class Sample:
    value: float

def scale(sample: Sample):
    return 2 * sample.value

def clamp(x: float):
    return max(0, x)

def delayed(x=2):
    if x < 0:
        time.sleep(60)
    return 1

def reject(x=3):
    if not math.isfinite(x) or x < 0:
        raise ValueError
    return x

def _helper(x):
    return x

def output(x=2):
    Path("unexpected").write_text("side effect")

def solve_model(x=1):
    return x

class Container:
    def method(self, x=2):
        return x
""")
    tests = tmp_path / "tests"
    tests.mkdir()
    (tests / "test_example.py").write_text("""
from toy.checks import check as evaluate, Sample, scale

def test_failing_load():
    evaluate(8)
    item = Sample(4.0)
    scale(item)

def test_rejected():
    with pytest.raises(ValueError):
        evaluate(99)

raise RuntimeError("must not execute tests")
""")
    monkeypatch.syspath_prepend(str(tmp_path))
    monkeypatch.chdir(tmp_path)
    modules = dict(sweep.discover(package))
    assert modules == {"toy.checks": ["check", "scale", "clamp", "delayed", "reject"]}
    cases = sweep.examples(tests, modules)
    assert cases["toy.checks", "check"] == [([8], {})]
    rows, counts = sweep.audit(
        (
            "toy.checks",
            {name: cases["toy.checks", name] for name in modules["toy.checks"]},
            0.2,
        )
    )
    assert "toy.checks" not in sys.modules
    assert counts["mutation timeout"] == 1
    assert counts["mutations"] == 12
    assert all(row[-1] == "open" for row in rows)
    assert Counter(row[-2] for row in rows) == {
        "pass from fail": 4,
        "zero": 2,
        "changed number": 1,
        "unchanged": 1,
    }
    assert (
        "toy.checks",
        "check",
        "factor",
        "NaN",
        "passes=True",
        "passes=False",
        "pass from fail",
        "open",
    ) in rows
    assert (
        "toy.checks",
        "scale",
        "sample.value",
        "negative",
        "-8.0",
        "8.0",
        "changed number",
        "open",
    ) in rows
    assert not (tmp_path / "unexpected").exists()


def test_partial_output_and_guards(tmp_path):
    """A non-finite answer plus a constant is not a numeric finding."""
    valid = {("value",): 2.0, ("factor",): 3.0}
    assert sweep.finding(valid, {**valid, ("value",): float("nan")}) is None
    assert sweep.finding({("status",): "fail"}, {("status",): "pass"}) == (
        "status=pass",
        "status=fail",
        "pass from fail",
    )

    def indirect_write():
        sys.addaudithook(sweep.guard)
        (tmp_path / "blocked").write_text("side effect")

    assert sweep.isolated(1, indirect_write) == "PermissionError"
    assert not (tmp_path / "blocked").exists()

"""Scored fatigue and corrosion-protection benchmark (benchmarks/fatigue-cp).

Each case in ``benchmarks/fatigue-cp/cases.yaml`` runs through the public API
via ``benchmarks/fatigue-cp/run.py``. A case marked ``known_gap`` is a
confirmed discrepancy tracked in the named GitHub issue; it is a strict xfail,
so fixing the module turns it into a failure that asks for the mark to be
removed.
"""

from __future__ import annotations

import importlib.util
import math
import sys
from pathlib import Path

import pytest

BENCH_DIR = Path(__file__).resolve().parents[2] / "benchmarks" / "fatigue-cp"


def _load_runner():
    spec = importlib.util.spec_from_file_location("bench_fatigue_cp_run", BENCH_DIR / "run.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module  # dataclasses resolve their module through sys.modules
    spec.loader.exec_module(module)
    return module


RUNNER = _load_runner()
CASES = RUNNER.load_cases()


def _params():
    for case in CASES:
        marks = []
        if case.get("known_gap"):
            marks.append(pytest.mark.xfail(strict=True, reason=f"known gap {case['known_gap']}"))
        yield pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", _params())
def test_case(case):
    outcome = RUNNER.run_case(case)
    assert outcome.status == "PASS", (
        f"{outcome.status}: got {outcome.got!r}, expected {outcome.expected!r}, "
        f"error {outcome.error}, {outcome.message}"
    )


def test_every_case_is_sourced_and_toleranced():
    kinds = {"standard", "textbook", "hand"}
    for case in CASES:
        source = case.get("source") or {}
        assert source.get("kind") in kinds, case["id"]
        assert source.get("ref") or source.get("calc"), case["id"]
        if source["kind"] == "hand":
            assert source.get("calc"), f"{case['id']}: a hand calculation must be shown"
        expected = RUNNER.build(case["expected"])
        numeric = isinstance(expected, (int, float)) and not isinstance(expected, bool)
        if numeric or (isinstance(expected, list) and any(
                isinstance(v, float) for v in expected)):
            tol = case.get("tolerance", {})
            assert ("rel" in tol) or ("abs" in tol), f"{case['id']}: numeric case needs a tolerance"
            assert all(math.isfinite(float(v)) for v in tol.values()), case["id"]


def test_runner_prints_score(capsys):
    assert RUNNER.main(["-k", "fat-scf-butt-weld-equal-plates"]) == 0
    out = capsys.readouterr().out
    assert "SCORE fatigue-cp: 1/1 PASS" in out

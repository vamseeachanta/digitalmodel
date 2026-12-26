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


def test_m506_source_distinguishes_comparator_from_official_tables():
    case = next(c for c in CASES if c["id"] == "corr-norsok-m506-20c-1bar-ph4-6")
    source = case["source"]
    assert source["kind"] == "hand"
    assert "NeqSim" in source["ref"]
    assert "6fb6544a1c22f6aaee252643efb4638d5654653a" in source["ref"]
    assert "not established" in source["verification"]
    assert "high-temperature" in source["verification"]
    assert "shared pH endpoints" in source["verification"]


def test_m506_open_question_records_the_independent_check():
    case = next(c for c in CASES if c["id"] == "corr-norsok-m506-20c-1bar-ph4-6")
    pack = BENCH_DIR.parents[1] / "src/digitalmodel/cathodic_protection/docs/agent-pack.md"
    rows = pack.read_text(encoding="utf-8").splitlines()
    (gap,) = [row for row in rows if row.startswith("| open-6 |")]
    assert f"{case['expected']['value']} mm/y" in gap
    assert "NeqSim" in gap
    assert "official Rev. 2 tables" in gap
    assert "not established" in gap

"""Structural benchmark: every case in benchmarks/structural/cases.yaml.

Each case runs through the public API (benchmarks/structural/run.py) and is
compared with a published, standard or hand-checked value. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import importlib.util
import io
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "structural" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_structural_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS = {
    "plate-combined-compression-shear": "#5788 shear Johnson-Ostenfeld uses fy, not fy/sqrt(3)",
    "girder-web-shear-stress-thick": "#5788 shear Johnson-Ostenfeld uses fy, not fy/sqrt(3)",
    "girder-web-frame-shear-check": "#5788 shear Johnson-Ostenfeld uses fy, not fy/sqrt(3)",
}

SOURCE_TYPES = {"textbook", "standard_worked_example", "hand_calculation"}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
def test_case_matches_reference(case):
    result = run.run_case(case)
    failures = [
        f"{row['output']}: expected {row['expected']!r}, got {row['actual']!r}"
        for row in result["rows"] if not row["passes"]
    ]
    assert result["passes"], "; ".join(failures)


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case_is_documented(case):
    source = case["source"]
    assert source["type"] in SOURCE_TYPES
    assert source["ref"].strip()
    assert case.get("hand_calculation", "").strip(), "show the arithmetic"
    assert case["function"].count(":") == 1
    assert case["expected"]
    run._check_units(case)  # every input and output carries a unit


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(CASES)} cases pass" in out.getvalue()
    assert passed == len(CASES) - len(KNOWN_GAPS)

"""Drilling and well benchmark: every case in benchmarks/drilling_well/cases.yaml.

Each case runs through the public API (benchmarks/drilling_well/run.py) and is
compared with a standard, published, textbook or hand-checked value. A case
that disagrees is a finding with an open issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS. A case marked
``assumed`` (expected value not confirmed from two sources) runs but is not
scored.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "drilling_well" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_drilling_well_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "design-collapse-internal-pressure-formula9-aade-ex1":
        "#6015: check_collapse compares Po - Pi with the unreduced rating; Formula 9 "
        "(1994 Bulletin) gives DF 0.953, the module 1.0014",
    "design-collapse-internal-pressure-tr5c3-2015":
        "#6015: the 2015 Addendum adds Pi to the axial stress in Ypa; DF 0.9886, the module 1.0014",
    "hydraulics-nan-depth-refused":
        "#6016: WellboreHydraulics accepts NaN inputs and returns a NaN ECD",
    "access-demand-nan-life-refused":
        "#6020: expected_demand_per_well returns 0 events for a NaN field life",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"burst-": 6, "body-yield-": 3, "collapse-": 10, "factors-": 4, "limits-": 4,
          "combined-": 8, "design-": 10, "kick-": 7, "seats-": 2, "hydrostatic-": 5,
          "emw-": 1, "ecd-": 3, "capacity-": 3, "pump-": 2, "hydraulics-": 4,
          "column-": 3, "riser-": 7, "access-": 2}

ASSUMED = {c["id"] for c in CASES if c.get("assumed")}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    elif case["id"] in ASSUMED:
        marks.append(pytest.mark.xfail(reason="assumed value, not scored", strict=False))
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


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_existing_scored_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids
    assert not set(KNOWN_GAPS) & ASSUMED


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = len(CASES) - len(ASSUMED)
    assert f"{passed}/{scored} cases pass" in out.getvalue()
    assert passed == scored - len(KNOWN_GAPS)


def test_numpy_scalar_inputs_are_built():
    import numpy as np

    assert isinstance(run._build({"np_int": 7}), np.int64)
    assert isinstance(run._build({"np_float": 7.0}), np.float64)


def test_raises_reports_a_returned_value():
    """A refusal case that does not raise shows what was returned instead."""
    case = {"call": "builtins:float", "args": [2.5], "expected": {"raises": "ValueError"}}
    assert run._raised(case) == "returned 2.5"


def test_raises_accepts_a_subclass():
    case = {"id": "x", "function": "builtins:int", "call": "builtins:int", "args": ["x"],
            "expected": {"raises": "Exception"}, "units": {"raises": "-"}}
    assert run.run_case(case)["passes"]

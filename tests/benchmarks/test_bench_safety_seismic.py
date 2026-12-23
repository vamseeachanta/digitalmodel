"""Technical safety and seismic benchmark: every case in benchmarks/safety_seismic/cases.yaml.

Each case runs through the public API (benchmarks/safety_seismic/run.py) and is
compared with a standard, textbook or hand-checked value. A case that disagrees
is a finding with an open benchmark-gap issue; it is marked xfail (strict) here
until the module is fixed, so a fix shows up as XPASS. Cases marked ``assumed``
(value not confirmable from two sources) run but are kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "safety_seismic" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_safety_seismic_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "record-nan-sample-refused":
        "#6037: read_ascii_accelerogram accepts a NaN sample; PGA becomes NaN",
    "kinematics-nan-record-refused":
        "#6037: compute_kinematics integrates the NaN record into NaN velocity and displacement",
    "baseline-pre-event-mean-nan-refused":
        "#6038: pre_event_mean returns a NaN offset and an all-NaN record",
    "baseline-detrend-nan-refused":
        "#6038: polynomial_detrend returns NaN coefficients and residuals",
    "baseline-detrend-fractional-order-refused":
        "#6039: polynomial_detrend truncates order 1.5 to 1 without notice",
    "baseline-pre-event-mean-bool-samples-refused":
        "#6039: pre_event_mean takes samples=True as one sample",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"impact-": 15, "moveoff-": 8, "fire-": 10, "sdof-": 8, "spectrum-": 8,
          "im-": 5, "layer-": 10, "record-": 3, "baseline-": 8, "kinematics-": 2}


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
    if case.get("assumed"):
        assert "assumed" in source["ref"].lower(), "say why the value is assumed"
    run._check_units(case)  # every input and output carries a unit


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_existing_scored_cases():
    by_id = {c["id"]: c for c in CASES}
    assert set(KNOWN_GAPS) <= set(by_id)
    assert not any(by_id[i].get("assumed") for i in KNOWN_GAPS)


def test_runner_prints_score_without_assumed_cases():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assumed = sum(bool(c.get("assumed")) for c in CASES)
    scored = len(CASES) - assumed
    assert f"{passed}/{scored} cases pass" in out.getvalue()
    assert f"{assumed} assumed cases" in out.getvalue()
    assert passed == scored - len(KNOWN_GAPS)


# Runner behaviour the case format relies on.
def test_raises_output_fails_when_the_call_returns():
    case = {"id": "x", "function": "m:f", "call": "math:sqrt", "args": [4.0],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    assert not run.run_case(case)["passes"]


def test_raises_output_rejects_another_exception_class():
    case = {"id": "x", "function": "m:f", "call": "math:sqrt", "args": ["a"],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"] == "TypeError"


def test_infinite_expected_matches_only_the_same_infinity():
    assert run._within(math.inf, math.inf, {"rel": 1e-9})[0]
    assert not run._within(-math.inf, math.inf, {"rel": 1e-9})[0]
    assert not run._within(1e308, math.inf, {"rel": 1e-9})[0]
    assert not run._within(math.nan, math.inf, {"rel": 1e-9})[0]


def test_adapter_inputs_are_built():
    """{new: numpy:int64} reaches the module as a NumPy integer, not a dict."""
    import numpy as np

    built = run._build({"new": "numpy:int64", "args": [5]})
    assert isinstance(built, np.int64) and built == 5

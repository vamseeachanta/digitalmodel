"""Ship power and fuel benchmark: every case in benchmarks/ship_power/cases.yaml.

Each case runs through the public API (benchmarks/ship_power/run.py) and is
compared with a published, standard or hand-checked value. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS. A case
marked ``assumed`` (value confirmed by one source only) is run but not scored.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "ship_power" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_ship_power_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = [c for c in CASES if not c.get("assumed")]

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "froude-speed-scaling-refuses-nan":
        "#6062: froude_speed_scaling has no input check and returns NaN",
    "fuel-endurance-refuses-nan":
        "#6063: endurance_hours sign check passes NaN",
    "fuel-electrical-refuses-nan-shaft":
        "#6063: electrical_power_kw sign check passes NaN",
    "fuel-mass-flow-refuses-nan-lhv":
        "#6063: fuel_mass_flow_kg_per_h sign check passes NaN",
    "trade-refuses-nan-speed":
        "#6063: shaft_power_at_speed sign check passes NaN",
    "relay-refuses-nan-current":
        "#6064: inverse_time_curve pickup comparison passes NaN",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"ittc57-": 8, "reynolds-": 2, "froude-": 4, "power-": 8, "holtrop-": 20,
          "transfer-": 3, "fuel-": 15, "tonnage-": 6, "trade-": 2, "wind-assist-": 2,
          "circ896-": 3, "relay-": 6, "droop-": 4, "loadflow-": 1}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in SCORED])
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


@pytest.mark.parametrize("case", [c for c in CASES if c.get("assumed")],
                         ids=lambda c: c["id"])
def test_assumed_case_runs(case):
    """An assumed case is out of the score but must still run."""
    assert run.run(([case]))[0].get("error") is None


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_case_count_in_range():
    assert 40 <= len(SCORED) <= 100


def test_known_gaps_name_existing_scored_cases():
    assert set(KNOWN_GAPS) <= {c["id"] for c in SCORED}


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out, cases=CASES)
    assert f"{passed}/{len(SCORED)} cases pass" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_refusal_case_fails_when_the_call_returns():
    """A refusal case that gets a value back is a failure, not a pass."""
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [4.0], "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"] == "returned 2"


def test_refusal_case_fails_on_another_exception():
    case = {"id": "probe", "function": "operator:truediv", "call": "operator:truediv",
            "args": [1.0, 0.0], "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("ZeroDivisionError")


def test_numpy_scalar_builders():
    import numpy as np

    assert isinstance(run._build({"int64": 7}), np.int64)
    assert isinstance(run._build({"float64": 0.5}), np.float64)

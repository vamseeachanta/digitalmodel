"""Wind benchmark: every case in benchmarks/wind/cases.yaml.

Each case runs through the public API (benchmarks/wind/run.py) and is compared
with a published value or an independent closed-form calculation. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS. A case
marked ``assumed`` (value not confirmed from two sources) is run but kept out
of the score; it is a non-strict xfail if it disagrees.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "wind" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_wind_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "averaging-froya-convert-nan-refused":
        "#6017: FroyaTypeModel.reference_speed loops without end for a NaN speed",
    "vortex-check-nan-diameter-refused":
        "#6018: vortex_check returns lock_in = False for a NaN diameter",
    "vortex-check-nan-frequency-refused":
        "#6018: vortex_check returns lock_in = False for a NaN natural frequency",
    "turbine-density-correction-cut-in":
        "#6019: PowerCurve.at_density keeps the reference power at the first table point",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"atmos-": 8, "profile-": 8, "averaging-": 8, "loads-": 5, "vortex-": 7,
          "turbine-": 10, "resource-": 3, "cost-": 6, "wake-": 4, "propulsion-": 7,
          "tube-": 2, "cable-": 1}

# Unusual inputs the benchmark must keep exercising.
UNUSUAL = {"nan": 8, "numpy-int": 6, "zero": 4}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    elif case.get("assumed"):
        marks.append(pytest.mark.xfail(reason="assumed value, not scored", strict=False))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
def test_case_matches_reference(case):
    result = run.run_case(case)
    if "error" in result:
        pytest.fail(result["error"])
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
    assert bool(case.get("expected")) != ("raises" in case), "give expected or raises"
    if source["type"] in ("standard", "published_table") and not case.get("assumed"):
        assert source.get("checked", "").strip() or "hand_calculation" in case
    if case.get("assumed"):
        assert source.get("checked", "").strip(), "say what could not be confirmed"
    run._check_units(case)  # every input and output carries a unit


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    for word, minimum in UNUSUAL.items():
        count = sum(word in c["id"] for c in CASES)
        assert count >= minimum, f"{word}: {count} cases, want {minimum}"


def test_mcp_wind_lcoe_is_covered():
    """The Deckhand MCP tool wind_lcoe ports lcoe_fcr (docs/domains/sensitivity-map.yaml)."""
    assert any(c["function"] == "digitalmodel.wind_energy.costing:lcoe_fcr"
               and "mcp" in c["id"] for c in CASES)


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids
    assert not any(CASES[i].get("assumed") for i, c in enumerate(CASES) if c["id"] in KNOWN_GAPS)


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


def test_raises_case_fails_when_the_call_returns():
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "kwargs": {}, "args": [4.0], "raises": "ValueError", "units": {}}
    assert not run.run_case(case)["passes"]
    case["args"] = [-1.0]
    assert run.run_case(case)["passes"]


def test_timeout_case_reports_a_call_that_does_not_return():
    case = {"id": "probe", "function": "time:sleep", "call": "time:sleep",
            "args": [30.0], "kwargs": {}, "expected": {"x": 0.0}, "units": {"x": "-"},
            "timeout_s": 1}
    result = run.run_case(case)
    assert not result["passes"] and result["error"].startswith("TimeoutError")


def test_numpy_scalar_builder():
    import numpy as np

    value = run._build({"np": "int64", "value": 8})
    assert isinstance(value, np.int64) and value == 8

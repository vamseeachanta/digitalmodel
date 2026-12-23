"""Moored-vessel loads benchmark: every case in benchmarks/moored_vessel_loads/cases.yaml.

Each case runs through the public API (benchmarks/moored_vessel_loads/run.py) and is
compared with a standard, a published formula or a hand-checked value. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import importlib.util
import io
import sys
import warnings
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
BENCH = ROOT / "benchmarks" / "moored_vessel_loads"


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


run = _load("bench_moored_vessel_loads_run", BENCH / "run.py")
reference = _load("bench_moored_vessel_loads_reference", BENCH / "reference_wang.py")

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "parship-passer-699ft": "#5972: Simpson step L2 // 50 = 13 ft, not 13.98 ft (-6.7 %)",
    "parship-passer-725ft": "#5972: Simpson step L2 // 50 = 14 ft, not 14.5 ft (-3.3 %)",
    "ocimf-current-head-1ms-default-areas": "#5973: longitudinal current force on B T, not L_BP T",
    "ocimf-current-45deg-1p5ms-default-areas": "#5973: longitudinal current force on B T, not L_BP T",
    "ocimf-wind-315deg-port-bow": "#5974: port heading keeps the starboard sign of C_Y",
    "ocimf-wind-270deg-port-beam": "#5974: port heading keeps the starboard sign of C_Y",
    "ocimf-wind-minus45-port-bow": "#5974: port heading keeps the starboard sign of C_Y",
    "wind-nan-direction-refused": "#5975: NaN direction returns NaN forces",
    "wind-nan-yaw-refused": "#5975: NaN yaw returns NaN forces",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"wang-": 40, "parship-": 10, "wind-": 18, "fender-": 5, "ocimf-": 15}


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


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_scored_cases():
    by_id = {c["id"]: c for c in CASES}
    assert set(KNOWN_GAPS) <= set(by_id)
    assert not any(by_id[i].get("assumed") for i in KNOWN_GAPS)


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


# Single-output Wang cases whose expected value is the quadrature result itself.
_SELF = [c for c in CASES if "wang_reference" in c and "far-field" not in c["id"]
         and "raises" not in c["expected"]]


@pytest.mark.parametrize("case", _SELF, ids=[c["id"] for c in _SELF])
def test_reference_quadrature_reproduces_expected(case):
    """reference_wang.py, independent of the module, gives every expected Wang value."""
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        x, y, n = reference.wang_reference(**case["wang_reference"])
    if "adapter" in case and case["adapter"] == "passing_ship_sweep_step":
        values = {"sway_lb": y}
    else:
        values = {"surge": x, "sway": y, "yaw": n, "surge_lb": x, "sway_lb": y,
                  "yaw_lb_ft": n, "peak_sway_force": y, "max_sway_attraction": y,
                  "peak_surge_force": x, "peak_yaw_moment": n}
    for name, expected in case["expected"].items():
        if name not in values:
            continue
        tol = run._tolerance_for(case, name)
        tol = {"rel": min(tol.get("rel", 1.0), 1.0e-6), **({"abs": tol["abs"]} if "abs" in tol else {})}
        ok, _ = run._within(values[name], expected, tol)
        assert ok, f"{name}: reference {values[name]!r}, expected {expected!r}"


def test_raises_case_fails_when_the_call_returns():
    case = {"id": "probe", "call": "math:sqrt", "args": [4.0], "kwargs": {},
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    assert not run.run_case(case)["passes"]
    case["args"] = [-1.0]
    assert run.run_case(case)["passes"]


def test_assumed_cases_stay_out_of_the_score():
    cases = [{"id": "a", "call": "math:sqrt", "args": [4.0], "expected": {"v": 3.0},
              "units": {"v": "-"}, "assumed": True},
             {"id": "b", "call": "math:sqrt", "args": [4.0], "expected": {"v": 2.0},
              "units": {"v": "-"}}]
    out = io.StringIO()
    assert run.report(run.run(cases), out=out) == 1
    assert "1/1 cases pass" in out.getvalue()
    assert "0/1 assumed cases pass (not scored)" in out.getvalue()

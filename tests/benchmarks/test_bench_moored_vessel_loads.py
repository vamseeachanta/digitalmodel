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

import numpy as np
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
    "parship-passer-699ft": "#5972: floored Simpson spacing (13 ft, not 13.98) and stations; surge -6.658 %",
    "parship-passer-725ft": "#5972: floored Simpson spacing (14 ft, not 14.5) and stations; surge -3.322 %",
    "ocimf-current-stern-1ms-default-areas": "#5973: longitudinal current force on B T, not L_BP T",
    "ocimf-current-45deg-1p5ms-default-areas": "#5973: longitudinal current force on B T, not L_BP T",
    "ocimf-wind-315deg-port-quarter": "#5974: port heading keeps the starboard sign of C_Y",
    "ocimf-wind-270deg-port-beam": "#5974: port heading keeps the starboard sign of C_Y",
    "ocimf-wind-minus45-port-quarter": "#5974: port heading keeps the starboard sign of C_Y",
    "wind-nan-direction-refused": "#5975: NaN direction returns NaN forces",
    "wind-nan-yaw-refused": "#5975: NaN yaw returns NaN forces",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation", "api_expectation"}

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


# ---------------------------------------------------------------------------
# Tolerances must reject wrong answers (review round 2, point 1)
# ---------------------------------------------------------------------------
_BY_ID = {c["id"]: c for c in CASES}


def _accepts(case_id, key, value):
    case = _BY_ID[case_id]
    return run._within(value, case["expected"][key], run._tolerance_for(case, key))[0]


@pytest.mark.parametrize("case_id, key, wrong", [
    ("parship-passer-650ft", "sway", 100.0),             # 77.5 % low
    ("parship-passer-650ft", "sway", 400.0),             # 10 % low
    ("parship-passer-1000ft-abeam", "surge", 100.0),     # zero by symmetry
    ("parship-passer-1000ft-abeam", "yaw", 100000.0),
    ("parship-deep-2000ft-abeam", "surge", 100.0),
    ("parship-deep-2000ft-abeam", "yaw", 100000.0),
    ("parship-deep-2000ft-abeam", "surge", 0.01),
    ("wang-surge-deep-abeam-zero", "surge", 0.5),
    ("wang-yaw-deep-abeam-zero", "yaw", 50.0),
    ("parship-sweep-step-near-abeam", "x_over_l", -0.0034),  # 60 % off
])
def test_tolerance_rejects_a_wrong_answer(case_id, key, wrong):
    assert not _accepts(case_id, key, wrong)


@pytest.mark.parametrize("case_id, key, right", [
    ("parship-passer-650ft", "sway", 445.1875774360721),   # PARSHIP's 50-panel value
    ("parship-passer-1000ft-abeam", "surge", -4.0e-13),    # round-off
    ("parship-passer-1000ft-abeam", "yaw", 2.6e-10),
    ("parship-sweep-step-near-abeam", "x_over_l", -0.007216),  # legacy 1.6888 ft/s per kn
])
def test_tolerance_accepts_the_known_numerical_difference(case_id, key, right):
    assert _accepts(case_id, key, right)


# The one documented loose limit: position x/L near zero, where the legacy knot
# conversion moves it by 0.0011684 (14 % of 0.0083844).
_LOOSE_OK = {("parship-sweep-step-near-abeam", "x_over_l")}


def _numeric_expectations():
    for case in CASES:
        if "raises" in case["expected"]:
            continue
        for key, value in case["expected"].items():
            if isinstance(value, (int, float)) and not isinstance(value, bool):
                yield case, key, float(value)


def test_no_limit_accepts_a_five_percent_error():
    loose = [(c["id"], k) for c, k, v in _numeric_expectations()
             if v != 0.0 and (c["id"], k) not in _LOOSE_OK
             and (_accepts(c["id"], k, v * 1.05) or _accepts(c["id"], k, v * 0.95))]
    assert not loose, loose


def test_zero_expectations_have_round_off_limits():
    loose = [(c["id"], k) for c, k, v in _numeric_expectations()
             if v == 0.0 and _accepts(c["id"], k, 1.0e-2)]
    assert not loose, loose


@pytest.mark.parametrize("actual", [float("nan"), float("inf"), -float("inf"), None, "1.0", True])
def test_within_refuses_non_numbers(actual):
    assert not run._within(actual, 1.0, {"rel": 1.0, "abs": 1.0})[0]


@pytest.mark.parametrize("actual", [np.int32(2), np.int64(2), np.float32(2.0), 2])
def test_within_takes_numpy_scalars(actual):
    assert run._within(actual, 2.0, {"rel": 1e-9})[0]
    assert not run._within(actual, 3.0, {"rel": 1e-9})[0]


# ---------------------------------------------------------------------------
# OCIMF headings: 0 deg from the stern, 180 bow on, 270 port (point 2)
# ---------------------------------------------------------------------------
def _wind_heading(case):
    d = case["inputs"]["wind_direction"]
    return float(d["value"] if isinstance(d, dict) else d) % 360.0


@pytest.mark.parametrize("case", [c for c in CASES if c["id"].startswith("ocimf-")],
                         ids=[c["id"] for c in CASES if c["id"].startswith("ocimf-")])
def test_ocimf_labels_follow_the_ocimf_heading_convention(case):
    cid = case["id"]
    assert "-head-" not in cid and "-bow" not in cid, "0 deg is from the stern in OCIMF Fig. 1"
    if "ocimf-wind-stern" in cid:
        assert _wind_heading(case) == 0.0
    if "ocimf-current-stern" in cid:
        assert float(case["inputs"]["current_direction"]) % 360.0 == 0.0
    if "port-quarter" in cid:
        assert 270.0 < _wind_heading(case) < 360.0
    if "port-beam" in cid:
        assert _wind_heading(case) == 270.0


def test_ocimf_current_cases_state_lbp_equals_loa():
    for cid in ("ocimf-current-stern-1ms-default-areas", "ocimf-current-45deg-1p5ms-default-areas",
                "ocimf-current-stern-explicit-lbp-t-area"):
        case = _BY_ID[cid]
        assert case["inputs"]["loa"] == 320.0
        assert "L_BP = LOA = 320 m" in case["hand_calculation"]


# ---------------------------------------------------------------------------
# Sources (point 3)
# ---------------------------------------------------------------------------
def test_refusals_are_api_expectations():
    for case in CASES:
        is_refusal = "raises" in case["expected"]
        assert (case["source"]["type"] == "api_expectation") == is_refusal, case["id"]


def test_overlap_refusal_does_not_claim_the_formula_has_no_value():
    """Round 3 note: at 40 m the hulls overlap but the Wang integral is finite.

    The refusal comes from the beam check, not from a missing formula value, so
    the ref must say so; the reference quadrature confirms a finite sway.
    """
    case = next(c for c in CASES if c["id"] == "wang-overlapping-hulls-refused")
    ref = case["source"]["ref"]
    assert "has no value" not in ref
    assert "beam check" in ref and "finite" in ref
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        _, sway, _ = reference.wang_reference(0.0, 40.0, 300.0, 750.0, 300.0, 750.0, 3.0, 1025.0)
    assert np.isfinite(sway) and sway == pytest.approx(985_324.674, rel=1e-6)
    for other in CASES:
        if "raises" in other["expected"] and other["id"] != case["id"]:
            assert "has no value" in other["source"]["ref"], other["id"]


def test_wind_sources_cite_the_right_commentary_subsections():
    for case in CASES:
        ref = case["source"]["ref"]
        if "0.00338" in ref and "Commentary" in ref:
            assert "1.3.3 (P = f Vk^2 Ch Cs" in ref, case["id"]
            assert "1.3.2 Table 1" in ref, case["id"]
        assert "gives forces only" not in case.get("hand_calculation", ""), case["id"]
        assert "not exceeding" not in case.get("hand_calculation", "").lower(), case["id"]

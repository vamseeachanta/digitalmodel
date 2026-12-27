"""Drilling-window benchmark: every case in benchmarks/drilling_window/cases.yaml.

Each case runs through the public API (benchmarks/drilling_window/run.py) and
is compared with a published, textbook, standard or hand-checked value. A case
that disagrees is a finding with an open issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS. A case marked
``assumed`` (expected value not confirmed from two sources) runs but is not
scored.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "drilling_window" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_drilling_window_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"eaton-": 7, "bowers-": 5, "combine-": 3, "distribution-": 1, "calibrate-": 2,
          "window-": 4, "stability-": 14, "swab-": 10, "dgd-": 14}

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


def test_case_count_in_range():
    assert 40 <= len(CASES) <= 100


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


def test_known_gaps_match_open_issues():
    """#6402 closed the last four discrepancies (#6345 and #6346)."""
    assert not KNOWN_GAPS
    assert ASSUMED == {"stability-mogi-coulomb-vertical", "swab-surge-open-pipe"}
    assert len(CASES) - len(ASSUMED) == 68


def test_unusual_inputs_are_covered():
    """Zero, NaN and NumPy integer inputs each appear in the cases."""
    text = (ROOT / "benchmarks" / "drilling_window" / "cases.yaml").read_text(encoding="utf-8")
    assert text.count(".nan") >= 8
    assert text.count("np_int") >= 20
    ids = {c["id"] for c in CASES}
    assert {"eaton-zero-observed-refused", "swab-zero-speed-no-pressure",
            "stability-tresca-zero-friction"} <= ids


def test_numpy_scalar_inputs_are_built():
    assert isinstance(run._build({"np_int": 7}), np.int64)
    assert isinstance(run._build({"np_float": 7.0}), np.float64)


def test_raises_reports_a_returned_value():
    """A refusal case that does not raise shows what was returned instead."""
    case = {"call": "builtins:float", "args": [2.5], "expected": {"raises": "ValueError"}}
    assert run._raised(case) == "returned 2.5"


def test_numeric_strings_are_refused():
    """PyYAML reads 1.0e5 as a string; the runner refuses it rather than passing a str."""
    case = {"id": "x", "function": "builtins:float", "call": "builtins:float",
            "args": [], "kwargs": {}, "expected": {"v": "1.0e5"}, "units": {"v": "-"}}
    with pytest.raises(ValueError, match="is a string"):
        run.run_case(case)


@pytest.mark.parametrize("value, passes", [
    (math.nan, False),
    (math.inf, False),
    (None, False),
    (np.int64(10920), True),
    (np.float32(10920.0), True),
    (10920.01, False),
])
def test_tolerance_with_unusual_values(value, passes):
    """A NaN, inf or None result never passes; NumPy scalars compare by value."""
    from unittest.mock import patch

    case = next(c for c in CASES if c["id"] == "dgd-bhp-conventional")
    target = "digitalmodel.well.drilling.dual_gradient.DualGradientScreen.bhp_conventional"
    with patch(target, lambda self, depth_ft, mud_weight_ppg: value):
        assert run.run_case(case)["passes"] is passes


def test_air_gap_cases_isolate_the_air_gap():
    """With the air gap set to zero the same riser and BHP checks pass (#6345 is the air gap only).

    The BHP pair differs only in the air gap. The riser pair also changes the mud
    weight (16 to 15.87 ppg), so it shows the sign flip, not a one-variable twin.
    """
    ids = {c["id"]: c for c in CASES}
    for clean, gap in (("dgd-riser-margin-no-air-gap", "dgd-riser-margin-air-gap-not-seawater"),
                       ("dgd-bhp-dual-gradient", "dgd-bhp-dual-gradient-with-air-gap")):
        assert ids[clean]["instance"]["kwargs"]["air_gap_ft"] == 0.0
        assert ids[gap]["instance"]["kwargs"]["air_gap_ft"] == 75.0
        assert run.run_case(ids[clean])["passes"]


def _header_text() -> str:
    """The comment header of cases.yaml as one line, comment marks removed."""
    text = (ROOT / "benchmarks" / "drilling_window" / "cases.yaml").read_text(encoding="utf-8")
    header = [ln.lstrip("#").strip() for ln in text.splitlines() if ln.startswith("#")]
    return " ".join(header)


def test_iadc_formula_numbers_match_each_revision():
    """Riser margin is formula 28 in rev 3 (2018) and 30 in rev 4 (2025), both page 3;
    hydrostatic pressure is formula 11 in rev 3 and 13 in rev 4, both page 2."""
    header = _header_text()
    assert "Page 3 of both revisions: rev 3 (7 May 2018) formula 28" in header
    assert "Page 2 of both revisions: hydrostatic pressure" in header
    assert "rev 3 (7 May 2018) formula 28 and rev 4 (26 Mar 2025) formula 30: riser margin" in header
    assert "rev 3 formula 11, rev 4 formula 13" in header
    refs = [c["source"]["ref"] for c in CASES] + [header]
    for ref in refs:
        assert "rev 3 formula 30" not in ref and "rev 4 formula 28" not in ref
        assert "formula 30 and rev 4 (2025) formula 28" not in ref


def test_bowers_int64_hand_calculation_carries_full_precision():
    """The printed effective stress reproduces the scored Pp within the case tolerance."""
    import re

    case = next(c for c in CASES if c["id"] == "bowers-numpy-int64-inputs")
    stated = float(re.search(r"\(4000/9\)\^\(1/0\.75\) = ([0-9.]+) psi",
                             case["hand_calculation"]).group(1))
    exact = (4000 / 9) ** (1 / 0.75)
    assert math.isclose(stated, exact, rel_tol=1e-12), (stated, exact)
    pp = 18 - stated / (0.052 * 12000)
    assert math.isclose(pp, case["expected"]["pp"], rel_tol=case["tolerance"]["rel"])


@pytest.mark.parametrize("actual, expected, tol", [
    (1, True, {}), (0, False, {}), (np.bool_(True), 1, {"abs": 0}),
    (2**53 + 1, 2**53, {"abs": 0}),
    (2**53 + 1, float(2**53), {"abs": 0}),
    (float(2**53), 2**53 + 1, {"rel": 0}),
    (1, 0, {"rel": math.inf}), (2, 1, {"abs": True}),
    (1, 1, {"abs": -1, "rel": 0}), (1, 1, {"rel": math.nan, "abs": 0}),
])
def test_invalid_comparison_cannot_pass(actual, expected, tol):
    assert not run._within(actual, expected, tol)[0]


@pytest.mark.parametrize("key, expected, edge", [("abs", 0, 0.125), ("rel", 1, 1.125)])
def test_inclusive_tolerance_boundary(key, expected, edge):
    assert run._within(edge, expected, {key: 0.125})[0]
    assert not run._within(math.nextafter(edge, math.inf), expected, {key: 0.125})[0]


@pytest.mark.parametrize("spec", [
    {"np_int": True}, {"np_int": 1.9}, {"np_float": None}, {"np_float": False},
    {"array": [None]}, {"array": [True]}, {"linspace": [False, 1, 2]},
    {"linspace": [0, 1, 2.5]},
])
def test_numeric_specs_do_not_coerce_invalid_inputs(spec):
    with pytest.raises((ValueError, TypeError)):
        run._build(spec)


@pytest.mark.parametrize("changes", [
    {"expected": {}},
    {"expected": {"raises": "ValueError"}, "call": "bad-target"},
    {"expected": {"raises": "ValueError"}, "args": [{"np_int": "bad"}]},
    {"expected": {"raises": "object"}, "args": ["bad"]},
    {"assumed": "false"},
    {"units": {"v": ""}},
    {"args": [1, 2], "expected": {"raises": "TypeError"}},
    {"call": "builtins:int.real", "instance": {"new": "builtins:int", "args": [1]}},
    {"call": "builtins:list.count", "instance": {"new": "builtins:str", "args": ["x"]},
     "args": ["x"]},
    {"args": [2], "tolerance": {"rel": 1, "vv": {"rel": 0}}},
    {"tolerance": {"rel": 0, "v": False}},
    {"tolerance": {"rel": 0, "v": -1}},
    {"args": ["bad"], "expected": {"raises": "ValueError"}, "tolerance": {"abs": -1}},
])
def test_invalid_case_is_a_scored_failure(changes):
    case = {"id": "bad", "call": "builtins:float", "args": [1],
            "expected": {"v": 1}, "units": {"v": "-", "raises": "-"}}
    result, = run.run([{**case, **changes}])
    assert result["scored"] and not result["passes"]


@pytest.mark.parametrize("ids", [
    ["missing"], [CASES[0]["id"], "missing"], ["swab-surge-open-pipe"],
])
def test_strict_requires_all_requested_ids_and_a_score(ids):
    assert run.main(["--strict", *(arg for name in ids for arg in ("--id", name))]) != 0


def test_constructor_units_are_required():
    case = next(c for c in CASES if c["id"] == "dgd-bhp-conventional")
    units = {k: v for k, v in case["units"].items() if k != "pore_top_ppg"}
    with pytest.raises(ValueError, match="pore_top_ppg"):
        run._check_units({**case, "units": units})


def test_breakout_uses_problem_6_1_tensile_strength():
    case = next(c for c in CASES if c["id"].endswith("notes-problem-6-1"))
    inputs = case["args"][0]["kwargs"]
    assert inputs["tensile_strength_psi"] == 800
    assert "Problem 6.1" in case["hand_calculation"]
    assert 3 * inputs["shmin_psi"] - inputs["shmax_psi"] - inputs["pore_pressure_psi"] + 800 == 4320


def test_very_large_relative_error_on_limit():
    assert run._within(1e308, -1e308, {"rel": 2}) == (True, 2)
    assert not run._within(1e308, -1e308, {"rel": math.nextafter(2, 0)})[0]


def test_valid_property_and_refusal_cases():
    case = {"id": "property", "call": "builtins:int.real",
            "instance": {"new": "builtins:int", "args": [1]},
            "expected": {"v": 1}, "units": {"v": "-"}}
    assert run.run_case(case)["passes"]
    assert run._raised({"call": "builtins:float", "args": [None],
                        "expected": {"raises": "TypeError"}}) == "TypeError"

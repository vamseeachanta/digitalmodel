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

import numpy as np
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


PUBLISHED_COLLAPSE = [c for c in CASES
                      if c["id"].startswith("collapse-") and c["id"].endswith("-published")]


def _target(case):
    """Dotted patch target of the property a case calls (``module:Class.attr``)."""
    return case["call"].replace(":", ".")


@pytest.mark.parametrize("case", PUBLISHED_COLLAPSE, ids=lambda c: c["id"])
@pytest.mark.parametrize("step_psi", [-10.0, 10.0])
def test_published_collapse_rejects_the_neighbouring_rating(case, step_psi):
    """Ratings are tabulated in 10 psi steps: the next rating up or down must fail."""
    from unittest.mock import patch

    wrong = case["expected"]["p"] + step_psi
    with patch(_target(case), wrong):
        assert not run.run_case(case)["passes"]


def test_published_collapse_cases_are_checked():
    assert len(PUBLISHED_COLLAPSE) == 4


@pytest.mark.parametrize("value, passes", [
    (float("nan"), False),
    (np.int32(6230), True),
    (np.int32(6240), False),
    (np.int64(6235), False),  # tie: 623.5 rounds to even, 6,240
    (np.int64(6225), False),  # tie: 622.5 rounds to even, 6,220
    (6234.999, True),
    (6225.001, True),
    (np.float32(6235.5), False),
    (float("inf"), False),
    (None, False),
])
def test_published_collapse_tolerance_with_unusual_values(value, passes):
    from unittest.mock import patch

    case = next(c for c in CASES if c["id"] == "collapse-7in-26ppf-p110-published")
    with patch("digitalmodel.well.tubulars.casing.Casing.collapse_psi", value):
        assert run.run_case(case)["passes"] is passes


def test_published_collapse_case_without_units_is_refused():
    case = dict(next(c for c in CASES if c["id"] == "collapse-7in-26ppf-p110-published"))
    case.pop("units")
    with pytest.raises(ValueError, match="units missing"):
        run.run_case(case)


def test_l80_formula_and_table_are_separate_cases():
    ids = {c["id"]: c for c in CASES}
    assert ids["collapse-7in-29ppf-l80-formula"]["expected"]["p"] == 7025.598
    assert ids["collapse-7in-29ppf-l80-published"]["expected"]["p"] == 7020.0
    # #6176: the formula case checks collapse_psi (full D/t), the table case
    # collapse_rating_psi (D/t to two decimals); both are scored.
    assert ids["collapse-7in-29ppf-l80-formula"]["call"].endswith("Casing.collapse_psi")
    assert ids["collapse-7in-29ppf-l80-published"]["call"].endswith("Casing.collapse_rating_psi")
    assert "collapse-7in-29ppf-l80-published" not in KNOWN_GAPS


@pytest.mark.parametrize("case", PUBLISHED_COLLAPSE, ids=lambda c: c["id"])
@pytest.mark.parametrize("step_psi", [-5.0, 5.0])
def test_published_collapse_passes_only_if_it_rounds_to_the_rating(case, step_psi):
    """At a tie (rating +/- 5 psi) the case passes exactly when the project's
    api_round_pressure_psi (Python round, ties to even) gives the published rating."""
    from unittest.mock import patch

    from digitalmodel.well.tubulars.casing_design import api_round_pressure_psi

    rating = case["expected"]["p"]
    value = rating + step_psi
    with patch(_target(case), value):
        passes = run.run_case(case)["passes"]
    assert passes is (api_round_pressure_psi(value) == rating)


@pytest.mark.parametrize("value, passes", [(7015.0, True), (7025.0, True),
                                           (7025.598, False), (7014.999, False)])
def test_l80_published_ties_round_to_7020(value, passes):
    from unittest.mock import patch

    case = next(c for c in CASES if c["id"] == "collapse-7in-29ppf-l80-published")
    with patch(_target(case), value):
        assert run.run_case(case)["passes"] is passes


def test_rating_step_matches_api_round_pressure_psi():
    from digitalmodel.well.tubulars.casing_design import api_round_pressure_psi

    for raw in np.arange(6200.0, 6260.0, 0.5):
        for rating in (6220.0, 6230.0, 6240.0):
            ok, _ = run._within(raw, rating, {"rating_step": 10.0})
            assert ok is (api_round_pressure_psi(raw) == rating), (raw, rating)


def test_rating_step_with_numpy_integer_and_nan():
    assert run._within(np.int32(6232), 6230.0, {"rating_step": 10.0})[0] is True
    assert run._within(np.int32(6235), 6230.0, {"rating_step": 10.0})[0] is False
    assert run._within(float("nan"), 6230.0, {"rating_step": 10.0})[0] is False


def test_rated_cases_use_the_rating_step():
    """Every case compared with a rounded published rating rounds, not a +/- window."""
    rated = [c for c in CASES if c["id"].endswith("-published") or c["id"].endswith("-95pct-wall")]
    assert len(rated) == 6
    for case in rated:
        assert case["tolerance"] == {"rating_step": 10.0}, case["id"]

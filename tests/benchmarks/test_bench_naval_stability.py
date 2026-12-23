"""Naval stability screens benchmark: every case in benchmarks/naval_stability/cases.yaml.

Each case runs through the public API (benchmarks/naval_stability/run.py) and
is compared with a value from a standard, a textbook or a hand check. A case
that disagrees is a finding with an open issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` rest on one source; they run here but are not scored.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "naval_stability" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_naval_stability_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
BY_ID = {c["id"]: c for c in CASES}

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "fps-intact-barge-area-30-40-below-0p03":
        "#6301: check_intact_stability does not apply the IS Code Part A 2.2.1 "
        "30-40 deg area (0.03 m-rad); a curve with 0.0175 m-rad is reported intact",
}

SOURCE_TYPES = {"textbook", "standard", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"fps-gm-": 6, "fps-gz-": 5, "fps-area-": 3, "fps-wind-": 8, "fps-criteria-": 2,
          "fps-intact-": 8, "compliance-": 5, "section-": 10, "hullmesh-": 6,
          "offsets-": 6, "incline-": 6}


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


def test_case_count_and_topics():
    assert 40 <= len(CASES) <= 100
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_scored_cases():
    assert set(KNOWN_GAPS) <= set(BY_ID)
    assert not any(BY_ID[i].get("assumed") for i in KNOWN_GAPS), "a gap must be a scored case"


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


def test_unusual_inputs_are_covered():
    text = repr(CASES)
    assert "nan" in text.lower()
    assert "numpy:int64" in text and "numpy:int32" in text
    assert any("zero" in c["id"] for c in CASES)


def test_area_30_40_reference_is_below_the_limit():
    # IS Code Part A 2.2.1 / 46 CFR 170.173(b)(6), from the case curve with the
    # trapezoid rule, independent of the module.
    curve = BY_ID["fps-intact-barge-area-30-40-below-0p03"]["kwargs"]["gz_curve"]
    area = sum(0.5 * (g0 + g1) * math.radians(h1 - h0)
               for (h0, g0), (h1, g1) in zip(curve, curve[1:]) if h0 >= 30)
    assert area == pytest.approx(math.radians(1.0), rel=1e-12)
    assert area < 0.03
    assert BY_ID["fps-intact-barge-area-30-40-below-0p03"]["expected"]["intact"] is False


def test_raises_case_reports_no_exception_as_a_failure():
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt", "args": [4.0],
            "raises": "ValueError", "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    assert run.run_case(case)["passes"] is False


def test_assumed_cases_are_not_scored():
    out = io.StringIO()
    results = [{"id": "a", "passes": False, "rows": [], "assumed": True},
               {"id": "b", "passes": True, "rows": [], "assumed": False}]
    assert run.report(results, out=out) == 1
    assert "1/1 cases pass (1 assumed cases not scored)" in out.getvalue()


def test_index_spec_picks_an_item():
    spec = {"index": 1, "of": {"new": "builtins:tuple", "args": [[3, 4]]}}
    assert run._build(spec) == 4


def test_within_rejects_nan_and_accepts_numpy_integers():
    np = pytest.importorskip("numpy")
    assert run._within(float("nan"), 1.0, {"rel": 1e-3}) == (False, float("inf"))
    assert run._within(np.float64("nan"), 1.0, {"abs": 1e9})[0] is False
    assert run._within(None, 1.0, {"rel": 1e-3})[0] is False
    assert run._within(np.int32(5), 5.0, {"rel": 1e-9}) == (True, 0.0)
    assert run._within(np.int64(0), 0, {"abs": 0.0})[0] is True


def test_numeric_strings_are_refused():
    with pytest.raises(ValueError):
        run._no_numeric_strings({"x": "1.0e8"}, "kwargs")

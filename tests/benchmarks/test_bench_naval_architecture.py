"""Naval architecture and stability benchmark: every case in benchmarks/naval_architecture/cases.yaml.

Each case runs through the public API (benchmarks/naval_architecture/run.py) and
is compared with a value from a standard, regulation, textbook or hand check. A
case that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` rest on one source; they run here but are not scored.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "naval_architecture" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_naval_architecture_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "cfr170-weather-half-freeboard-angle":
        "#6054: 46 CFR 170.170 T is the half-freeboard immersion angle; the module takes the "
        "deck-edge angle, so GM_req is 0.1077 m instead of 0.1433 m",
    "stab-workflow-box-barge-weather":
        "#6054: the workflow passes the vessel deck-edge angle to the 170.170 weather criterion",
    "hydrostatics-buoyant-force-seawater-label":
        "#6055: any water label but 'saltwater' takes the fresh-water density",
    "hydrostatics-tcg-after-shift-port-capitalised":
        "#6056: any direction but 'port' moves G to starboard",
    "freesurface-fsm-nan-refused":
        "#6057: rectangular_fsm_t_m returns NaN for a NaN dimension",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"hydrostatics-": 15, "stability-": 5, "freesurface-": 5, "stab-": 8, "imo-": 8,
          "cfr170-": 2, "damage-": 4, "weather-": 15, "seakeeping-": 7, "sloshing-": 3,
          "hullgirder-": 15, "semisub-": 4, "wastage-": 4}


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
    assert not any(by_id[i].get("assumed") for i in KNOWN_GAPS), "a gap must be a scored case"


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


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


def test_wave_shear_reference_is_the_rule_value():
    # IACS UR S11.2.2.2 / ABS 2003 3-2-1/3.5.3 at x/L = 0.25, worked from the case inputs,
    # independent of the module: base 0.30 C L B (Cb + 0.7), F1 = 0.92 x 190 Cb / (110 (Cb + 0.7)).
    case = next(c for c in CASES if c["id"] == "hullgirder-wave-shear-F1-plateau")
    kw = case["kwargs"]
    L, B, cb = kw["length_m"], kw["beam_m"], kw["block_coefficient"]
    c_wave = 10.75 - ((300 - L) / 100) ** 1.5
    base = 0.30 * c_wave * L * B * (cb + 0.7)
    f1 = 0.92 * 190 * cb / (110 * (cb + 0.7))
    assert case["expected"]["F_pos"] == pytest.approx(base * f1, rel=1e-12)
    assert case["expected"]["F_neg"] == pytest.approx(-base * 0.92, rel=1e-12)
    # A module value 0.106 % low must fail against this reference.
    assert run._within(23773.0, case["expected"]["F_pos"], case["tolerance"])[0] is False


def test_within_rejects_nan_and_accepts_numpy_integers():
    np = pytest.importorskip("numpy")
    assert run._within(float("nan"), 1.0, {"rel": 1e-3}) == (False, float("inf"))
    assert run._within(np.float64("nan"), 1.0, {"abs": 1e9})[0] is False
    assert run._within(None, 1.0, {"rel": 1e-3})[0] is False
    assert run._within(np.int32(5), 5.0, {"rel": 1e-9}) == (True, 0.0)
    assert run._within(np.int64(0), 0, {"abs": 0.0})[0] is True

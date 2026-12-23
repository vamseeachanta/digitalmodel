"""Production chemistry and flow assurance screens benchmark: every case in
benchmarks/production_chemistry/cases.yaml.

Each case runs through the public API (benchmarks/production_chemistry/run.py)
and is compared with a published, standard or hand-checked value. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS. Cases
marked ``assumed`` (value not confirmed from two sources) run but are not
scored, and are not asserted here.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "production_chemistry" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_production_chemistry_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = [c for c in CASES if not c.get("assumed")]
ASSUMED = [c for c in CASES if c.get("assumed")]

# Case id -> issue for a known discrepancy (do not change the module here).
_BARITE = "#6046: default barite pK_cond falls too fast with temperature (SI low by 0.4 at 100 degC)"
_CARBONATE = ("#6047: default carbonate-system constants (calcite_ph, calcite_co2, ph_from_co2) "
              "have too weak a temperature dependence (calcite SI low by 0.3-0.6 at 100 degC)")
_HALITE = "#6048: halite constant is molal but applied to mol/L; saturated NaCl gives SI = -0.11"
_NAN_SI = "#6049: saturation_indices returns NaN for NaN T, P, pH or ion instead of refusing"
_SOUR = "#6050: sour_service_screen needs total pressure > 65 psia; MR0175 includes 65 psia"
_DWM_STEP = "#6051: de_waard_milliams_co2 rate drops 10 % when pCO2 passes 10 bar"
_DWM_NAN = "#6052: de_waard_milliams_co2 returns NaN for a NaN temperature"
KNOWN_GAPS: dict[str, str] = {
    "thermo-barite-pk-100c": _BARITE,
    "thermo-barite-pk-150c": _BARITE,
    "thermo-calcite-ph-route-k-100c": _CARBONATE,
    "thermo-calcite-ph-route-k-150c": _CARBONATE,
    "thermo-calcite-co2-route-k-60c": _CARBONATE,
    "thermo-calcite-co2-route-k-100c": _CARBONATE,
    "thermo-calcite-co2-route-k-150c": _CARBONATE,
    "thermo-estimated-ph-100c": _CARBONATE,
    "thermo-estimated-ph-150c": _CARBONATE,
    "sat-halite-saturated-brine-25c": _HALITE,
    "unusual-si-nan-temperature-refused": _NAN_SI,
    "unusual-si-nan-pressure-refused": _NAN_SI,
    "unusual-si-nan-ph-refused": _NAN_SI,
    "unusual-brine-nan-ion-refused": _NAN_SI,
    "sour-gas-at-65psia-total": _SOUR,
    "co2-dwm-continuous-at-10bar": _DWM_STEP,
    "co2-dwm-nan-temperature-refused": _DWM_NAN,
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum scored count).
TOPICS = {"ion-": 8, "si-": 4, "thermo-": 20, "sat-": 1, "mix-": 8, "unusual-": 8,
          "sour-": 12, "co2-": 3}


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


@pytest.mark.parametrize("case", ASSUMED, ids=[c["id"] for c in ASSUMED])
def test_assumed_case_runs(case):
    """Assumed cases are reported, not scored: they must run without a crash."""
    result = run.run_case(case)
    assert result["assumed"] is True
    assert result["rows"]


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
        count = sum(c["id"].startswith(prefix) for c in SCORED)
        assert count >= minimum, f"{prefix}: {count} scored cases, want {minimum}"


def test_known_gaps_name_existing_scored_cases():
    assert set(KNOWN_GAPS) <= {c["id"] for c in SCORED}


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(SCORED)} cases pass" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_call_check_adapter_reports_nan_and_refusal():
    ss = "digitalmodel.production_chemistry.scale_si"
    brine = {"new": f"{ss}:BrineComposition", "kwargs": {"ca": 400.0, "hco3": 300.0, "ph": 7.0}}
    ok = run._call_check({"call": f"{ss}:saturation_indices", "path": "barite.si",
                          "kwargs": {"brine": brine, "t_f": 77.0, "p_psia": 14.7}})
    assert ok == {"raises": "none", "is_nan": True}
    finite = run._call_check({"call": f"{ss}:saturation_indices", "path": "calcite.si",
                              "kwargs": {"brine": brine, "t_f": 77.0, "p_psia": 14.7}})
    assert finite == {"raises": "none", "is_nan": False}
    # the input model is built inside the check, so its refusal is reported
    bad = run._call_check({"call": f"{ss}:ionic_strength",
                           "kwargs": {"brine": {"new": f"{ss}:BrineComposition", "kwargs": {"ca": -1.0}}}})
    assert bad == {"raises": "ValueError", "is_nan": None}
    assert math.isfinite(run._de_waard_ratio({"temperature_c": 60.0, "p1_bar": 1.0, "p2_bar": 2.0})["rate_ratio"])

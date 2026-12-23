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
import re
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
_SOUR = ("#6050: sour_service_screen needs total pressure > 65 psia; "
         "MR0175-97 (1997 edition, clause 1.3.1.1) uses P >= 65 psia")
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


THERMO_DATABASES = ("wateq4f", "phreeqc", "llnl")
THERMO_SPREAD_LIMIT = 0.2  # log units; the stated rule in cases.yaml


def _usgs_thermo_cases():
    return [c for c in CASES if c["id"].startswith("thermo-")
            and "PHREEQC" in c["source"]["ref"]]


@pytest.mark.parametrize("case", _usgs_thermo_cases(), ids=lambda c: c["id"])
def test_thermo_case_uses_all_three_databases(case):
    """Source selection: every USGS thermo case lists wateq4f, phreeqc.dat and
    llnl, each value appears in its arithmetic, and a spread above 0.2 makes
    the case assumed (an omitted database cannot hide a disagreement)."""
    values = case.get("databases") or {}
    assert set(values) == set(THERMO_DATABASES), f"databases listed: {sorted(values)}"
    numbers = [float(n) for n in re.findall(r"-?\d+\.\d+", case["hand_calculation"])]
    for name, value in values.items():
        assert any(abs(abs(n) - abs(value)) < 5e-4 for n in numbers), f"{name} {value} not in the arithmetic"
    spread = max(values.values()) - min(values.values())
    assert bool(case.get("assumed")) == (spread > THERMO_SPREAD_LIMIT), f"spread {spread:.3f}"


def _thermo_shift(case_id):
    """Stated shift from the database mean to the expectation: -0.012 for the
    sulfates (trace-brine activity), -3 for pH at HCO3 1e-3 mol/L, else 0."""
    if any(m in case_id for m in ("barite", "gypsum", "anhydrite", "celestite")):
        return -0.012
    return -3.0 if "estimated-ph" in case_id else 0.0


@pytest.mark.parametrize("case", _usgs_thermo_cases(), ids=lambda c: c["id"])
def test_thermo_expectation_is_the_database_mean(case):
    """Expected = mean of all three listed database values + stated shift.
    Coincident values are not deduplicated: wateq4f and phreeqc.dat share the
    aqueous carbonate terms but each has its own CO2(g) expression. Catches a
    basis error such as bar vs atm (log10 1.01325 = 0.0057)."""
    values = [case["databases"][name] for name in THERMO_DATABASES]
    mean = sum(values) / len(values)
    (expected,) = case["expected"].values()
    assert expected == pytest.approx(mean + _thermo_shift(case["id"]), abs=1.5e-3)


def _analytic(coefficients, t_k):
    """USGS PHREEQC analytical expression, log K = A1 + A2 T + A3/T + A4 log10 T
    + A5/T^2 + A6 T^2 (T in K); missing trailing terms are zero."""
    a1, a2, a3, a4, a5, a6 = (list(coefficients) + [0.0] * 6)[:6]
    return a1 + a2 * t_k + a3 / t_k + a4 * math.log10(t_k) + a5 / t_k**2 + a6 * t_k**2


# Coefficients as printed in the USGS database files (phreeqc3 repository).
_CO2_AQ = (464.1965, 0.09344813, -26986.16, -165.75951, 2248628.9)  # CO3-2 + 2H+ = CO2 + H2O
_HCO3 = (107.8871, 0.03252849, -5151.79, -38.92561, 563713.9)  # CO3-2 + H+ = HCO3-
_CO2G_WATEQ4F = (108.3865, 0.01985076, -6919.53, -40.45154, 669365.0)  # CO2(g) = CO2
_CO2G_PHREEQC = (10.5624, -2.3547e-2, -3972.8, 0.0, 5.8746e5, 1.9194e-5)  # CO2(g) = CO2
_CO2G_LLNL = (-85.938, -3.0431e-2, 2070.2, 32.427, 32.328)  # CO2(g) + H2O = H+ + HCO3-
_HALITE_LLNL = (-101.63, -0.034761, 2279.6, 42.802, 35.602)  # supersedes llnl log_k 1.5855
_PSIA_PER_ATM = math.log10(14.69595)


@pytest.mark.parametrize("t_c", [25, 60, 100, 150])
def test_estimated_ph_databases_match_analytic_expressions(t_c):
    """The three keyed values of each estimated-pH case are pKH + pK1 + log10
    14.69595 from each database's own expressions, to 1e-5 (rounded values
    such as 10.010 for both wateq4f and phreeqc.dat at 150 degC fail)."""
    t_k = t_c + 273.15
    aqueous = _analytic(_CO2_AQ, t_k) - _analytic(_HCO3, t_k)
    reference = {
        "wateq4f": aqueous - _analytic(_CO2G_WATEQ4F, t_k) + _PSIA_PER_ATM,
        "phreeqc": aqueous - _analytic(_CO2G_PHREEQC, t_k) + _PSIA_PER_ATM,
        "llnl": _PSIA_PER_ATM - _analytic(_CO2G_LLNL, t_k),
    }
    (case,) = [c for c in CASES if c["id"] == f"thermo-estimated-ph-{t_c}c"]
    for name, value in reference.items():
        assert case["databases"][name] == pytest.approx(value, abs=1e-5), name


def test_halite_llnl_uses_analytic_expression():
    """llnl halite gives both log_k 1.5855 and an analytical expression; the
    expression takes precedence (USGS PHREEQC manual), 1.562983 at 25 degC."""
    (case,) = [c for c in CASES if c["id"] == "thermo-halite-pk-25c"]
    assert -case["databases"]["llnl"] == pytest.approx(_analytic(_HALITE_LLNL, 298.15), abs=1e-5)
    assert case["expected"]["pk"] == pytest.approx(-(1.582 + 1.570 + 1.562983112) / 3, abs=1e-4)


def test_oil_exemption_cases_are_not_scored():
    """MR0175-97 clause 1.3.1.2 also needs GOR, fluid system and operating
    history, which sour_service_screen does not receive: an oil case that
    expects 'not sour' cannot be established by its inputs, so it is assumed."""
    oil_not_sour = [c for c in CASES if c["id"].startswith("sour-")
                    and c.get("kwargs", {}).get("well_type") == "oil"
                    and c["expected"].get("sour") is False]
    assert oil_not_sour, "the two oil exemption fixtures are expected"
    for case in oil_not_sour:
        assert case.get("assumed") is True, case["id"]
        assert "5,000 scf/bbl" in case["hand_calculation"], case["id"]


def test_benchmark_counts():
    assert (len(CASES), len(SCORED), len(ASSUMED), len(KNOWN_GAPS)) == (85, 68, 17, 17)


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


def test_runner_unusual_values():
    """NaN never passes, NumPy int32 compares as a number, and a fully missing
    pandas column is a reported failing case, not a crash."""
    import numpy as np

    assert run._within(float("nan"), 1.0, {"abs": 0.2}) == (False, math.inf)
    assert run._extract(np.int32(7), "") == 7 and type(run._extract(np.int32(7), "")) is int
    assert run._within(np.int32(7), 7, {"rel": 1e-12})[0] is True
    case = {"id": "missing-column", "function": "pandas:DataFrame", "call": "pandas:DataFrame",
            "kwargs": {"data": {"a": [1.0, 2.0]}}, "outputs": {"x": "b.0"},
            "expected": {"x": 1.0}, "units": {"data": "-", "x": "-"}}
    (result,) = run.run([case])
    assert result["passes"] is False and "'b'" in result["error"]

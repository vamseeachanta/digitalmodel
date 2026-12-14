"""RP 11L design outputs from caller-supplied chart factors.

The three published cases in ../validation_cases supply their tabulated chart
readings, Skr, Wrf and Fo. No chart is looked up: the readings are the inputs,
so these are Tier A arithmetic checks. Gipson F2/Skr, 2T/S^2kr and Ta are
derived from its printed outputs (the Exhibit 3 OCR is unreadable), so its
MPRL and PT checks are consistency checks, not independent ones. Takacs Ta is
derived from its stated 4 % per 0.1 of Wrf/Skr about the 0.3 reference.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.rp11l_outputs import (
    CHART_FACTOR_BASIS,
    ChartFactors,
    design_outputs,
    torque_adjustment_from_percent,
)

CASE_DIR = Path(__file__).parents[1] / "validation_cases"


def load(name):
    return yaml.safe_load((CASE_DIR / f"{name}.yaml").read_text(encoding="utf-8"))


def api_case():
    case = load("api_rp11l_1988_form_example")
    i, o = case["expected"]["intermediate"], case["expected"]["outputs"]
    factors = ChartFactors(i["F1_over_Skr"], i["F2_over_Skr"], i["two_T_over_S2kr"],
                           i["F3_over_Skr"], ta=i["Ta"])
    loads = dict(skr=i["Skr_lb"], wrf=i["Wrf_lb"], fo=i["Fo_lb"])
    return case, factors, loads, o, {"PRHP_hp": 1}


def takacs_case():
    case = load("takacs_2003_ch3_well")
    e = case["expected"]["example_3_5_rp11l"]
    # Takacs states Ta as a percentage per 0.1 of Wrf/Skr, not a multiplier.
    # Derived: Ta = 1 + 0.04 x (0.29 - 0.3) / 0.1 = 0.996.
    ta = torque_adjustment_from_percent(e["Ta_percent_per_0p1"], e["Wrf_over_Skr"])
    factors = ChartFactors(e["F1_over_Skr"], e["F2_over_Skr"], e["two_T_over_S2kr"],
                           e["F3_over_Skr"], ta=ta)
    loads = dict(skr=case["tolerance_basis"]["Skr_lb"], wrf=e["Wrf_lb"],
                 fo=case["expected"]["example_3_1_approximate"]["Fo_lb"])
    return case, factors, loads, e, {"PRHP_hp": 1}


def gipson_case():
    case = load("gipson_swaim_1980_design_chain")
    i, o = case["expected"]["intermediate"], case["expected"]["outputs"]
    factors = ChartFactors(i["F1_over_Skr"], i["F2_over_Skr"], i["two_T_over_S2kr"],
                           i["F3_over_Skr"], ta=i["Ta"])
    loads = dict(skr=i["Skr_lb"], wrf=i["Wrf_lb"], fo=i["Fo_lb"])
    return case, factors, loads, o, {"PRHP_hp": 2}


CASES = {"api": api_case, "takacs": takacs_case, "gipson": gipson_case}
FIELDS = {
    "PPRL_lb": "peak_polished_rod_load_lb",
    "MPRL_lb": "minimum_polished_rod_load_lb",
    "PT_in_lb": "peak_torque_in_lb",
    "PRHP_hp": "polished_rod_horsepower_hp",
    "CBE_lb": "counterbalance_effect_lb",
}
# Observed misses only; a fix must turn these into XPASS.
KNOWN_MISSES = {
    ("gipson", "PRHP_hp"): (
        "exact 1/(12 x 33,000) = 2.5253e-6 gives 33.676 hp against the printed "
        "33.74 hp (-0.19 %); the RP 11L form constant 2.53e-6 (Gipson and Swaim "
        "1980, Exhibit 3, PDF p. 59) gives 33.739 hp; the exact conversion is kept"
    ),
}


def run(name):
    case, factors, loads, published, decimals = CASES[name]()
    inputs = case["inputs"]
    result = design_outputs(factors, loads["skr"], loads["wrf"], loads["fo"],
                            inputs["stroke_in"], inputs["spm"])
    return case, result, published, decimals


def output_params():
    for name in CASES:
        for key in FIELDS:
            marks = ()
            if (name, key) in KNOWN_MISSES:
                marks = pytest.mark.xfail(strict=True, raises=AssertionError,
                                          reason=KNOWN_MISSES[(name, key)])
            yield pytest.param(name, key, id=f"{name}-{key}", marks=marks)


@pytest.mark.parametrize("name,key", output_params())
def test_published_output_from_tabulated_chart_factors(name, key):
    case, result, published, decimals = run(name)
    actual = getattr(result, FIELDS[key])
    places = decimals.get(key)
    allowance = 0.0 if places is None else 10.0 ** -places
    assert actual == pytest.approx(published[key], rel=case["tolerances"]["tier_a_rel"],
                                   abs=allowance)


def test_result_states_chart_factors_are_caller_supplied():
    _, result, _, _ = run("api")
    assert result.chart_factor_basis == CHART_FACTOR_BASIS == "caller-supplied"
    assert result.undetermined == []


def test_torque_without_ta_is_undetermined_not_assumed():
    result = design_outputs(ChartFactors(0.5, 0.2, 0.4, 0.3), 10000.0, 6000.0, 2000.0,
                            100.0, 10.0)
    assert result.peak_torque_in_lb is None
    assert any("Ta" in note for note in result.undetermined)


def test_hand_calculation():
    result = design_outputs(ChartFactors(0.5, 0.2, 0.4, 0.3, ta=1.0),
                            10000.0, 6000.0, 2000.0, 100.0, 10.0)
    assert result.peak_polished_rod_load_lb == pytest.approx(11000.0)
    assert result.minimum_polished_rod_load_lb == pytest.approx(4000.0)
    assert result.peak_torque_in_lb == pytest.approx(0.4 * 10000.0 * 50.0)
    assert result.polished_rod_horsepower_hp == pytest.approx(3.0e6 / 396000.0)
    assert result.counterbalance_effect_lb == pytest.approx(1.06 * 7000.0)


def test_torque_adjustment_from_percent():
    assert torque_adjustment_from_percent(4, 0.3) == 1.0
    assert torque_adjustment_from_percent(4, 0.29) == pytest.approx(0.996)
    assert torque_adjustment_from_percent(4, 0.5) == pytest.approx(1.08)


def test_torque_adjustment_accepts_negative_percent():
    # Secondary source: Basya (2021), Tabel 2.3, printed p. 13 (PDF p. 23);
    # see the API case's citations. The percentage is back-solved from the
    # printed Ta, rounded for this arithmetic check; it is not a chart reading.
    assert torque_adjustment_from_percent(-0.1, 0.604) == pytest.approx(0.997, abs=5e-4)


def test_torque_adjustment_rejects_non_finite_percent():
    with pytest.raises(ValueError):
        torque_adjustment_from_percent(math.nan, 0.604)


@pytest.mark.parametrize("wrf_over_skr", [
    pytest.param(0.5, id="zero-ta"),
    pytest.param(2.3, id="negative-ta"),
])
def test_torque_adjustment_rejects_non_positive_ta(wrf_over_skr):
    with pytest.raises(ValueError, match="ta must be positive"):
        torque_adjustment_from_percent(-50.0, wrf_over_skr)


def test_form_constant_reproduces_printed_gipson_prhp():
    # Exhibit 3 form constant 2.53e-6 against the printed 33.74 hp.
    case = load("gipson_swaim_1980_design_chain")
    i = case["expected"]["intermediate"]
    prhp = i["F3_over_Skr"] * i["Skr_lb"] * case["inputs"]["stroke_in"] * case["inputs"]["spm"]
    assert prhp * 2.53e-6 == pytest.approx(case["expected"]["outputs"]["PRHP_hp"], abs=0.01)


@pytest.mark.parametrize("field,value", [
    ("skr", 0.0), ("skr", math.nan), ("wrf", -1.0), ("fo", math.inf),
    ("stroke", 0.0), ("spm", -1.0),
])
def test_invalid_inputs_raise(field, value):
    args = dict(skr=10000.0, wrf=6000.0, fo=2000.0, stroke=100.0, spm=10.0)
    args[field] = value
    with pytest.raises(ValueError):
        design_outputs(ChartFactors(0.5, 0.2, 0.4, 0.3, ta=1.0), args["skr"],
                       args["wrf"], args["fo"], args["stroke"], args["spm"])


@pytest.mark.parametrize("factors", [
    ChartFactors(math.nan, 0.2, 0.4, 0.3, ta=1.0),
    ChartFactors(0.5, -0.1, 0.4, 0.3, ta=1.0),
    ChartFactors(0.5, 0.2, 0.4, 0.3, ta=0.0),
])
def test_invalid_chart_factors_raise(factors):
    with pytest.raises(ValueError):
        design_outputs(factors, 10000.0, 6000.0, 2000.0, 100.0, 10.0)

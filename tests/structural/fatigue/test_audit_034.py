"""Audit 034. Synthetic power law N = 10^12 / S^3, stress range in MPa."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.damage_accumulation import (
    LinearDamageAccumulation, ModifiedMinersRule, NonlinearDamageAccumulation,
)
from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport
from digitalmodel.structural.fatigue.fatigue_reliability import (
    failure_probability, monte_carlo_fatigue, reliability_index, sensitivity_analysis,
)
from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve

CURVE = PowerLawSNCurve("synthetic", 1e12, 3)
BLOCK = np.array([[100., 0., 800_000.]])


def _invalid_curve(field, value):
    # Exercise validation in the consumer even when the constructor rejects the input.
    curve = PowerLawSNCurve("bad", 1e12, 3)
    setattr(curve, field, value)
    return curve


@pytest.mark.parametrize("cycles", [None, []])
def test_malformed_cycle_table(cycles):
    with pytest.raises(ValueError, match="cycle"):
        LinearDamageAccumulation().calculate_damage(cycles, CURVE)


def test_goodman_requires_positive_strength():
    curve = PowerLawSNCurve("bad", 1e12, 3)
    curve.material.ultimate_strength = 0
    with pytest.raises(ValueError, match="ultimate_strength"):
        LinearDamageAccumulation(mean_stress_correction="goodman").calculate_damage(
            np.array([[100, -500, 1000]]), curve)


def test_goodman_distinguishes_rows_with_repeated_index():
    rows = pd.DataFrame({"range": [100., 100.], "mean": [200., 0.],
                         "count": [120_000, 120_000]}, index=[0, 0])
    # UTS 400 MPa. Ranges 100/(1-200/400) and 100 give N = 125000 and 1000000.
    model = LinearDamageAccumulation(mean_stress_correction="goodman")
    assert model.calculate_damage(rows, CURVE)["total_damage"] == pytest.approx(1.08)


@pytest.mark.parametrize("mean", [-500, -400, True, None, "40"])
def test_gerber_needs_numeric_mean_and_positive_denominator(mean):
    rows = pd.DataFrame({"range": [100], "mean": [mean], "count": [500000]})
    with pytest.raises(ValueError, match="mean|Mean"):
        LinearDamageAccumulation(mean_stress_correction="gerber").calculate_damage(rows, CURVE)


@pytest.mark.parametrize("model, split, expected", [
    # Modified Miner accelerates AFTER D > .3, double linear AT D >= .1.
    (ModifiedMinersRule(), 300001, (300001 + 1.5 * 499999) / 1e6),
    (NonlinearDamageAccumulation("double_linear"), 100000, .1 + 2 * .7),
])
def test_rate_change_within_block(model, split, expected):
    for counts in ([800000], [split, 800000 - split]):
        rows = np.array([[100, 0, n] for n in counts])
        result = model.calculate_damage(rows, CURVE)
        assert result["total_damage"] == pytest.approx(expected)
        assert result["safety_factor"] == pytest.approx(1 / expected)


def test_marco_starkey_normalizes_by_applied_stress_only():
    rows = np.vstack([BLOCK, [200, 0, 0]])
    model = NonlinearDamageAccumulation()
    # alpha = .4 + .5 * 100/100, regardless of the empty bin.
    assert model.calculate_damage(rows, CURVE)["total_damage"] == pytest.approx(.8 ** .9)
    assert model.calculate_damage(np.array([]), CURVE)["total_damage"] == 0


@pytest.mark.parametrize("make", [
    lambda: LinearDamageAccumulation(failure_criterion=0),
    lambda: LinearDamageAccumulation(failure_criterion=-1),
    lambda: ModifiedMinersRule(acceleration_factor=-1),
    lambda: ModifiedMinersRule(damage_acceleration_threshold=math.nan),
    lambda: NonlinearDamageAccumulation("double_linear", {"propagation_rate": -1}),
    lambda: NonlinearDamageAccumulation("double_linear", {"initiation_fraction": -1}),
    lambda: NonlinearDamageAccumulation(model_parameters={"alpha_base": math.nan}),
])
def test_invalid_damage_parameters(make):
    with pytest.raises(ValueError):
        make().calculate_damage(np.array([[100, 0, 400000], [100, 0, 500000]]), CURVE)


def test_histogram_only_verdict_and_life():
    # 1.2 million / (10^12 / 100^3) = 1.2. Life = 20 / 1.2 years.
    report = DesignCodeReport("DNV", {"A": 1e12, "m": 3,
                                      "histogram": [{"range": 100, "count": 1200000}]})
    assert report.payload["damage"] == pytest.approx(1.2)
    assert report.payload["life_years"] == pytest.approx(20 / 1.2)
    assert "<strong>FAIL</strong>" in report.generate()


@pytest.mark.parametrize("payload", [{}, {"histogram": []}, {"damage": None},
                                     {"histogram": [{"range": 100}]},
                                     {"histogram": [{"range": 100, "count": 1}]}])
def test_no_evidence_is_not_a_pass(payload):
    html = DesignCodeReport("DNV", payload).generate()
    assert "NOT EVALUATED" in html and "Continue normal operation" not in html


@pytest.mark.parametrize("bad", [
    {"damage": -1}, {"damage": False}, {"damage": "0"}, {"dff": 0},
    {"design_life_years": -1}, {"life_years": -10}, {"scf": 0}, {"A": -1},
    {"sn_curve": _invalid_curve("cutoff_cycles", 0)},
    {"m": 0}, {"fatigue_limit": math.nan},
    {"histogram": [{"range": 100, "count": -4}]},
    {"histogram": [{"range": True, "count": 10}]},
])
def test_bad_report_numbers_are_refused(bad):
    payload = {"damage": .1, "histogram": [{"range": 100, "count": 1000}], **bad}
    with pytest.raises((ValueError, TypeError)):
        DesignCodeReport("DNV", payload).generate()


def test_finite_upper_tail_index():
    # Gaussian survival function = erfc(beta/sqrt(2))/2.
    beta = reliability_index(1e-20)
    assert math.erfc(beta / math.sqrt(2)) / 2 == pytest.approx(1e-20, rel=1e-12, abs=0)


@pytest.mark.parametrize("pf", [math.nan, False, "0", None])
def test_bad_probability(pf):
    with pytest.raises((ValueError, TypeError), match="pf"):
        reliability_index(pf)


@pytest.mark.parametrize("function", [failure_probability, monte_carlo_fatigue, sensitivity_analysis])
@pytest.mark.parametrize("bad", [
    {"stress_range": 0}, {"design_life": math.nan}, {"cov_stress": -1},
    {"cov_sn": math.nan}, {"sn_curve": _invalid_curve("A", -1)},
    {"sn_curve": _invalid_curve("m", 0)},
])
def test_invalid_lognormal_parameters(function, bad):
    args = {"sn_curve": CURVE, "stress_range": 100, "design_life": 1e6, **bad}
    with pytest.raises(ValueError):
        function(**args)


@pytest.mark.parametrize("function", [monte_carlo_fatigue, sensitivity_analysis])
@pytest.mark.parametrize("size", [0, 1, True, 2.5])
def test_sample_variance_needs_at_least_two_draws(function, size):
    with pytest.raises(ValueError, match="n_samples"):
        function(CURVE, 100, 1e6, n_samples=size)


def test_deterministic_equality_is_not_shortfall():
    # 10^12 / 100^3 = 10^6 exactly. Failure is life < design life.
    for function in (failure_probability, monte_carlo_fatigue):
        assert function(CURVE, 100, 1e6, 0, 0)["pf"] == 0
        assert function(CURVE, 100, 1000001, 0, 0)["pf"] == 1


def test_small_scatter_is_not_zero():
    # sigma_g = 3 sqrt(log(1+10^-18)) ~ 3e-9. At nominal life Pf ~ 1/2.
    form = failure_probability(CURVE, 100, 1e6, 1e-9, 0)
    assert form["safety_margin_std"] == pytest.approx(3e-9, rel=1e-12, abs=0)
    mc = monte_carlo_fatigue(CURVE, 100, 1e6, 1e-9, 0, seed=42)
    assert mc["pf"] == pytest.approx(.5, abs=.02)


def test_sobol_requires_nonzero_variance():
    # Var(E[g|X])/Var(g) is 0/0 for a constant g.
    with pytest.raises(ValueError, match="variance"):
        sensitivity_analysis(CURVE, 100, 1e6, 0, 0, seed=42)


def test_curve_dictionary_keeps_second_segment():
    # DNV D in air: N(100) = A / 100^3; 50 MPa lies below the knee
    # (A / 10^7)^(1/3) = 52.63 MPa, so N(50) = A2 / 50^5 = 12,916,652.575.
    from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves
    StandardSNCurves._ensure_loaded()
    params = StandardSNCurves.DNV_CURVES["D"]
    histogram = [{"range": 100, "count": 100_000}, {"range": 50, "count": 20_000_000}]
    expected = 100_000 / (params["A"] / 100**3) + 20_000_000 / (params["A2"] / 50**5)
    assert expected == pytest.approx(1.616938, abs=1e-6)
    report = DesignCodeReport("DNV", {**params, "histogram": histogram})
    same = DesignCodeReport("DNV", {"sn_curve": StandardSNCurves.get_curve("DNV", "D"),
                                    "histogram": histogram})
    assert report.payload["damage"] == pytest.approx(expected)
    assert same.payload["damage"] == pytest.approx(expected)
    assert report.payload["life_years"] == pytest.approx(20 / expected)
    assert "<strong>FAIL</strong>" in report.generate()


@pytest.mark.parametrize("payload", [{"A": 1e14}, {"m": 4}])
def test_intercept_or_slope_alone_gives_no_verdict(payload):
    # m = 4 would give N = 10^14 / 100^4 = 10^6 and D = 1.2; the slope is unknown.
    report = DesignCodeReport("DNV", {**payload,
                                      "histogram": [{"range": 100, "count": 1_200_000}]})
    assert math.isnan(report.payload["damage"])
    html = report.generate()
    assert "NOT EVALUATED" in html and "<strong>PASS</strong>" not in html


def test_valid_second_segment_and_numpy_integer_slope():
    # Knee stress (10^12 / 10^6)^(1/3) = 100 MPa; N(80) = 10^16 / 80^5 = 3,051,757.8125.
    curve = PowerLawSNCurve("two", 1e12, np.int32(3), A2=1e16, m2=np.int32(5),
                            knee_cycles=1e6)
    report = DesignCodeReport("DNV", {"sn_curve": curve,
                                      "histogram": [{"range": 80, "count": 4_000_000}]})
    assert report.payload["damage"] == pytest.approx(1.31072)
    assert "<strong>FAIL</strong>" in report.generate()


@pytest.mark.parametrize("segment", [
    {"m2": -5}, {"m2": 0}, {"m2": math.nan}, {"m2": True}, {"m2": np.timedelta64(5, "s")},
    {"A2": -1e16}, {"A2": math.inf}, {"A2": 1e16 + 0j}, {"knee_cycles": 0},
    {"knee_cycles": np.bool_(True)}, {"knee_cycles": "1e6"},
])
def test_bad_second_segment_is_refused(segment):
    values = {"A2": 1e16, "m2": 5, "knee_cycles": 1e6, **segment}
    histogram = [{"range": 80, "count": 4_000_000}]
    with pytest.raises((ValueError, TypeError)):
        DesignCodeReport("DNV", {"sn_curve": PowerLawSNCurve("two", 1e12, 3, **values),
                                 "histogram": histogram}).generate()
    with pytest.raises((ValueError, TypeError)):
        DesignCodeReport("DNV", {"A": 1e12, "m": 3, **values,
                                 "histogram": histogram}).generate()


def test_partial_second_segment_in_dictionary_is_refused():
    with pytest.raises(ValueError, match="A2, m2 and knee_cycles"):
        DesignCodeReport("DNV", {"A": 1e12, "m": 3, "m2": 5,
                                 "histogram": [{"range": 80, "count": 10}]})

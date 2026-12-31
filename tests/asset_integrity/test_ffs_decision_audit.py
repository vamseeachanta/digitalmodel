"""Synthetic FFS decision checks against hand calculations and the screen contracts."""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.applicability import Applicability
from digitalmodel.asset_integrity.assessment.ffs_decision import (
    DecisionBands, FFSDecision, Verdict, decide, reduced_mawp, remaining_life, scaled_limit,
)
from digitalmodel.units import Q_


def _pressure(**changes):
    # (0.400 - 0.200) / 0.010 = 20 yr. RSF 0.97 clears 0.90 + 0.05.
    inputs = dict(level1_verdict="ACCEPT", level2_verdict="ACCEPT", rsf=0.97,
                  rsf_a=0.90, t_mm_in=0.400, t_min_in=0.200,
                  corrosion_rate_in_per_yr=0.010, design_pressure_psi=1000)
    return FFSDecision.decide(**(inputs | changes))


@pytest.mark.parametrize("rate", [0, 0.01])
def test_equal_mixed_unit_walls_have_zero_life(rate):
    # 0.300 in x 25.4 mm/in = 7.620 mm. No excess wall even at zero rate.
    assert remaining_life(Q_(7.620, "mm"), Q_(0.300, "in"), Q_(rate, "mm/yr")) == 0


@pytest.mark.parametrize("pressure, expected", [(1, "0.8"), (0.5, "0.4")])
def test_operating_instruction_preserves_fractional_limit(pressure, expected):
    # 0.72 / 0.90 = 0.8 of the pressure, in the supplied unit.
    d = decide(0.72, 0.90, 5, "pressure", derate=reduced_mawp(Q_(pressure, "MPa")))
    assert d.derated.magnitude == pytest.approx(float(expected))
    assert f"MAWP_r={expected} MPa" in d.governing_criterion


@pytest.mark.parametrize("bad", ["False", math.nan, 1, ""])
def test_only_boolean_screen_evidence(bad):
    # A failed screen with 1 yr < 2 yr calls for repair.
    assert decide(1, 0.9, 1, "pressure", screening_pass=False).verdict == Verdict.REPAIR
    with pytest.raises((TypeError, ValueError), match="screening_pass"):
        decide(1, 0.9, 1, "pressure", screening_pass=bad)


@pytest.mark.parametrize("app", [Applicability(flags=["scope"]), Applicability(ok="False")])
def test_direct_applicability_cannot_bypass_review(app):
    result = _pressure(applicability=app)
    assert result["verdict"] == "ESCALATE"
    assert result["rerated_mawp_psi"] is None
    assert not result["applicability"]["ok"]


@pytest.mark.parametrize("args", [(True, 0.9, 5), (1, True, 5), (1, 0.9, True),
                                  (Q_(np.bool_(True), ""), 0.9, 5),
                                  (1, 0.9, Q_(np.bool_(True), "year"))])
def test_booleans_do_not_supply_ratios_or_years(args):
    with pytest.raises(TypeError, match="margin|remaining_life_yr"):
        decide(*args, "pressure")


@pytest.mark.parametrize("bad", ["", False, {}, "invalid"])
def test_only_omitted_bands_use_defaults(bad):
    with pytest.raises(TypeError, match="bands"):
        decide(0.97, 0.90, 5, "pressure", bands=bad)


@pytest.mark.parametrize("changes", [
    {"t_mm_in": -0.2, "corrosion_rate_in_per_yr": None},
    {"t_min_in": 0}, {"t_mm_in": None}, {"t_min_in": ""},
    {"corrosion_rate_in_per_yr": np.bool_(False)}, {"corrosion_rate_in_per_yr": "0.01"},
])
def test_invalid_wall_or_rate_cannot_establish_life(changes):
    with pytest.raises((TypeError, ValueError), match=next(iter(changes))):
        _pressure(**changes)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1000, 0, "1000"])
def test_invalid_pressure_cannot_set_a_rating(bad):
    with pytest.raises((TypeError, ValueError), match="design_pressure|limit"):
        _pressure(design_pressure_psi=bad)


def test_negative_tension_limit_cannot_set_a_rating():
    with pytest.raises(ValueError, match="limit"):
        scaled_limit(Q_(-100, "kN"), "[force]")(0.72, 0.90)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_nonfinite_allowable_cannot_set_a_rating(bad):
    rate = reduced_mawp(Q_(1000, "psi"))
    assert rate(0.72, 0.90).value.magnitude == pytest.approx(800)
    assert rate(0.72, bad) is None


@pytest.mark.parametrize("args", [(True, 0.90), (0.72, True), (None, 0.90)])
def test_direct_rating_requires_numeric_ratios(args):
    with pytest.raises(TypeError, match="margin|allowable"):
        reduced_mawp(Q_(1000, "psi"))(*args)


@pytest.mark.parametrize("field, bad", [("rsf", 72), ("rsf_a", 90)])
def test_legacy_level_two_inputs_are_fractions(field, bad):
    # Level2Engine caps RSF at unity and requires 0 < RSFa <= 1.
    assert _pressure(rsf=0.72)["rerated_mawp_psi"] == pytest.approx(800)
    with pytest.raises(ValueError, match=field):
        _pressure(**{field: bad})


@pytest.mark.parametrize("bad", [None, "", "typo", True])
def test_missing_or_invalid_level_cannot_select_a_pressure(bad):
    with pytest.raises(ValueError, match="level1_verdict"):
        _pressure(level1_verdict=bad)


def test_unevaluated_level_cannot_establish_a_pressure():
    result = _pressure(level2_verdict="NOT_EVALUATED")
    assert result["remaining_life_yr"] == pytest.approx(20)
    assert result["verdict"] == "ESCALATE"
    assert result["rerated_mawp_psi"] is None


def test_tagged_false_is_not_an_explicit_zero_corrosion_rate():
    with pytest.raises(TypeError, match="corrosion rate"):
        remaining_life(Q_(0.4, "inch"), Q_(0.2, "inch"), Q_(np.bool_(False), "inch/year"))


@pytest.mark.parametrize("rsf, verdict", [(0.40, "REPLACE"), (0.72, "REPAIR"), (0.97, "REPAIR")])
def test_zero_measured_wall_cannot_hold_a_pressure(rsf, verdict):
    # Zero ligament breaches containment even if an area average gives
    # 1000 * 0.72 / 0.90 = 800 psi. Keep a stricter replacement verdict.
    d = _pressure(t_mm_in=0, rsf=rsf, level1_verdict="FAIL_LEVEL_1",
                  level2_verdict="FAIL_LEVEL_2" if rsf < 0.90 else "ACCEPT")
    assert d["remaining_life_yr"] == 0
    assert d["action"] == d["verdict"] == verdict
    assert d["rerated_mawp_psi"] is d["derated"] is d["derated_units"] is None
    assert "Re-rate to" not in d["governing_criterion"]


@pytest.mark.parametrize("rsf, allowable", [(72, 0.9), (0.72, 90), (-0.1, 0.9)])
def test_pressure_decisions_require_strength_fractions(rsf, allowable):
    rate = reduced_mawp(Q_(1000, "psi"))
    # Tagged 72% is 0.72 and permits 1000 * 0.72 / 0.90 = 800 psi.
    d = decide(Q_(72, "percent"), 0.9, 5, "pressure", derate=rate)
    assert d.to_dict()["rerated_mawp_psi"] == pytest.approx(800)
    with pytest.raises(ValueError, match="rsf|margin"):
        decide(rsf, allowable, 5, "pressure", derate=rate)
    with pytest.raises(ValueError, match="rsf"):
        _pressure(rsf=rsf, rsf_a=allowable)


def test_repair_instruction_preserves_short_life():
    # (0.203 - 0.200) / 0.050 = 0.06 yr, below the two-year repair threshold.
    d = _pressure(level1_verdict="REJECT", t_mm_in=0.203, corrosion_rate_in_per_yr=0.050)
    assert d["remaining_life_yr"] == pytest.approx(0.06)
    assert "remaining life 0.06 yr" in d["governing_criterion"]


def test_instructions_preserve_the_actual_decision_bands():
    bands = DecisionBands(derate_floor=0.495, monitor_band=0.004)
    # 0.492 < 0.495, and 0.900 <= 0.902 < 0.904.
    low = decide(0.492, 0.90, 5, "pressure", bands=bands)
    assert low.verdict is Verdict.REPLACE
    assert "RSF_floor=0.495" in low.governing_criterion
    near = decide(0.902, 0.90, 5, "pressure", bands=bands)
    assert near.verdict is Verdict.MONITOR
    assert "within 0.004" in near.governing_criterion
    fail = decide(0.8999, 0.90, 5, "pressure", bands=bands)
    assert "RSF=0.8999 in de-rating band [0.495, 0.90)" in fail.governing_criterion


@pytest.mark.parametrize("margin", [0.4999, 0.8999, 0.9499])
def test_margin_does_not_round_into_the_next_band(margin):
    # Each is 0.0001 below the corresponding 0.50, 0.90 or 0.95 boundary.
    d = decide(margin, 0.90, 5, "pressure")
    assert f"RSF={margin}" in d.governing_criterion

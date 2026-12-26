"""Constant-amplitude fatigue margin of an unwelded part (#8062).

Comparator: the criteria themselves, written out by hand here and checked against the
definition each is derived from. The load line through the origin means the factor of
safety n satisfies, at amplitude Sa and mean Sm with endurance limit Se:

  Goodman    n Sa / Se + n Sm / Su = 1
  Soderberg  n Sa / Se + n Sm / Sy = 1
  Gerber     n Sa / Se + (n Sm / Su)^2 = 1

so each returned factor is substituted back into its own criterion and must give 1.
No standard table or material property is used; every number here is an input.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.structural.fatigue.margin_screen import (
    basquin_life,
    fatigue_margin_screen,
    gerber_factor,
    goodman_factor,
    marin_endurance_limit,
    soderberg_factor,
)

# Synthetic part, chosen for clean arithmetic; not a material record.
CASE = dict(
    stress_amplitude_mpa=70.0,
    mean_stress_mpa=60.0,
    ultimate_strength_mpa=690.0,
    yield_strength_mpa=580.0,
    endurance_limit_mpa=210.0,
)
EXACT = {"rel": 1e-12, "abs": 0}
SA, SM = 70.0, 60.0
SU, SY, SE = 690.0, 580.0, 210.0


def test_each_factor_satisfies_its_own_criterion_when_substituted_back():
    r = fatigue_margin_screen(**CASE)
    assert r.goodman_factor * SA / SE + r.goodman_factor * SM / SU == pytest.approx(1.0, rel=1e-12)
    assert r.soderberg_factor * SA / SE + r.soderberg_factor * SM / SY == pytest.approx(1.0, rel=1e-12)
    assert r.gerber_factor * SA / SE + (r.gerber_factor * SM / SU) ** 2 == pytest.approx(1.0, rel=1e-12)


def test_the_hand_values_and_the_governing_criterion():
    r = fatigue_margin_screen(**CASE)
    assert r.goodman_factor == pytest.approx(1.0 / (SA / SE + SM / SU), **EXACT)
    assert r.goodman_factor == pytest.approx(2.379310, abs=5e-7)
    assert r.soderberg_factor == pytest.approx(1.0 / (SA / SE + SM / SY), **EXACT)
    assert r.soderberg_factor == pytest.approx(2.289474, abs=5e-7)
    assert r.gerber_factor == pytest.approx(2.819650, abs=5e-7)
    # Soderberg uses the yield strength, so it is the smallest of the three here.
    assert r.governing_criterion == "soderberg"
    assert r.governing_factor == r.soderberg_factor
    assert r.margin_of_safety == pytest.approx(r.soderberg_factor - 1.0, **EXACT)
    assert r.soderberg_factor < r.goodman_factor < r.gerber_factor


def test_the_langer_yield_factor_and_the_goodman_equivalent_amplitude():
    r = fatigue_margin_screen(**CASE)
    assert r.yield_factor == pytest.approx(SY / (SA + SM), **EXACT)
    assert r.yield_factor == pytest.approx(4.461538, abs=5e-7)
    assert r.equivalent_amplitude_mpa == pytest.approx(SA / (1.0 - SM / SU), **EXACT)
    assert r.equivalent_amplitude_mpa == pytest.approx(76.666667, abs=5e-7)
    # 76.67 MPa is below the 210 MPa endurance limit: infinite life at this stress state.
    assert r.infinite_life is True


def test_yield_governing_is_reported():
    # A high mean with a small amplitude: the Langer line falls below Goodman.
    r = fatigue_margin_screen(
        **{**CASE, "stress_amplitude_mpa": 5.0, "mean_stress_mpa": 500.0}
    )
    assert r.yield_factor == pytest.approx(580.0 / 505.0, **EXACT)
    assert r.yield_factor < r.goodman_factor
    assert any("first-cycle yield governs over Goodman" in w for w in r.warnings)


def test_the_langer_factor_is_never_below_the_soderberg_factor():
    # Se <= Sy, so Sa / Se + Sm / Sy >= (Sa + Sm) / Sy: the yield line cannot govern
    # over Soderberg, whatever the inputs.
    for amplitude, mean, endurance in ((5.0, 500.0, 210.0), (200.0, 10.0, 579.0), (70.0, 60.0, 580.0)):
        r = fatigue_margin_screen(
            **{**CASE, "stress_amplitude_mpa": amplitude, "mean_stress_mpa": mean,
               "endurance_limit_mpa": endurance}
        )
        assert r.yield_factor >= r.soderberg_factor - 1e-12


def test_at_zero_mean_every_criterion_is_the_endurance_ratio():
    r = fatigue_margin_screen(**{**CASE, "mean_stress_mpa": 0.0})
    assert r.goodman_factor == pytest.approx(SE / SA, **EXACT)
    assert r.gerber_factor == pytest.approx(SE / SA, **EXACT)
    assert r.soderberg_factor == pytest.approx(SE / SA, **EXACT)
    assert r.equivalent_amplitude_mpa == pytest.approx(SA, **EXACT)


def test_the_notch_factor_scales_the_amplitude_and_the_mean():
    r = fatigue_margin_screen(**CASE, kf=2.0)
    assert r.notch_amplitude_mpa == pytest.approx(2.0 * SA, **EXACT)
    assert r.notch_mean_mpa == pytest.approx(2.0 * SM, **EXACT)
    # The load line is unchanged in direction, so the Goodman factor halves.
    assert r.goodman_factor == pytest.approx(fatigue_margin_screen(**CASE).goodman_factor / 2.0, **EXACT)
    split = fatigue_margin_screen(**CASE, kf=2.0, kf_mean=1.0)
    assert split.notch_amplitude_mpa == pytest.approx(2.0 * SA, **EXACT)
    assert split.notch_mean_mpa == pytest.approx(SM, **EXACT)


def test_the_marin_factors_multiply_the_endurance_limit():
    endurance, product = marin_endurance_limit(500.0, {"surface": 0.9, "size": 0.85, "load": 1.0})
    assert product == pytest.approx(0.9 * 0.85, **EXACT)
    assert endurance == pytest.approx(500.0 * 0.9 * 0.85, **EXACT)
    r = fatigue_margin_screen(**CASE, marin_factors={"surface": 0.9, "size": 0.85})
    assert r.marin_factor == pytest.approx(0.765, **EXACT)
    assert r.corrected_endurance_limit_mpa == pytest.approx(SE * 0.765, **EXACT)
    assert r.goodman_factor == pytest.approx(1.0 / (SA / (SE * 0.765) + SM / SU), **EXACT)


def test_basquin_life_from_the_equivalent_amplitude():
    r = fatigue_margin_screen(
        **{**CASE, "stress_amplitude_mpa": 300.0},
        fatigue_strength_coefficient_mpa=1000.0,
        basquin_exponent=-0.1,
    )
    equivalent = 300.0 / (1.0 - SM / SU)
    assert r.equivalent_amplitude_mpa == pytest.approx(equivalent, **EXACT)
    assert r.basquin_cycles == pytest.approx(0.5 * (equivalent / 1000.0) ** (1.0 / -0.1), **EXACT)
    assert r.basquin_reversals == pytest.approx(2.0 * r.basquin_cycles, **EXACT)
    # The closed form directly: N = 0.5 (Sa / sigma_f')^(1/b).
    assert basquin_life(equivalent, 1000.0, -0.1) == pytest.approx(r.basquin_cycles, **EXACT)
    assert r.infinite_life is False
    assert math.isfinite(r.basquin_cycles)


def test_a_life_below_the_knee_is_marked_an_extrapolation():
    r = fatigue_margin_screen(
        **CASE, fatigue_strength_coefficient_mpa=1000.0, basquin_exponent=-0.1
    )
    assert r.infinite_life is True
    assert any("extrapolation beyond the knee" in w for w in r.warnings)


def test_without_the_basquin_pair_life_is_not_established():
    r = fatigue_margin_screen(**CASE)
    assert r.basquin_cycles is None and r.basquin_reversals is None
    assert any("life not established" in w for w in r.warnings)


def test_every_result_carries_the_screening_notice_and_its_sources():
    r = fatigue_margin_screen(**CASE)
    assert any("no code qualifies" in w for w in r.warnings)
    assert any("caller supplied" in s for s in r.references)


@pytest.mark.parametrize("key", sorted(CASE))
def test_a_boolean_an_integer_too_large_for_a_float_and_a_negative_are_refused(key):
    for bad in (True, 10**400, -1.0, float("nan")):
        with pytest.raises(ValueError, match=key):
            fatigue_margin_screen(**{**CASE, key: bad})


def test_a_zero_amplitude_is_refused_and_a_zero_mean_is_accepted():
    with pytest.raises(ValueError, match="stress_amplitude_mpa"):
        fatigue_margin_screen(**{**CASE, "stress_amplitude_mpa": 0.0})
    assert fatigue_margin_screen(**{**CASE, "mean_stress_mpa": 0.0}).notch_mean_mpa == 0.0


def test_a_compressive_mean_is_refused_rather_than_treated_as_zero():
    with pytest.raises(ValueError, match="mean_stress_mpa"):
        fatigue_margin_screen(**{**CASE, "mean_stress_mpa": -50.0})


def test_inconsistent_strengths_are_refused():
    with pytest.raises(ValueError, match="at most ultimate_strength_mpa"):
        fatigue_margin_screen(**{**CASE, "yield_strength_mpa": 700.0})
    with pytest.raises(ValueError, match="endurance limit"):
        fatigue_margin_screen(**{**CASE, "endurance_limit_mpa": 700.0})


def test_a_mean_at_the_ultimate_strength_is_refused_not_reported_as_infinite():
    # MeanStressCorrection.goodman returns inf there; the screen refuses instead.
    with pytest.raises(ValueError, match="at or above the ultimate strength"):
        fatigue_margin_screen(**{**CASE, "mean_stress_mpa": 690.0})


def test_a_mean_above_yield_is_reported_with_the_soderberg_factor():
    r = fatigue_margin_screen(**{**CASE, "mean_stress_mpa": 600.0, "stress_amplitude_mpa": 5.0})
    assert any("yields on the first cycle" in w for w in r.warnings)
    assert r.soderberg_factor < 0.0 or r.governing_criterion == "soderberg"


@pytest.mark.parametrize("bad", [0.0, -0.5, True])
def test_a_marin_factor_at_or_below_zero_is_refused(bad):
    with pytest.raises(ValueError, match="factor surface"):
        fatigue_margin_screen(**CASE, marin_factors={"surface": bad})


def test_half_a_basquin_pair_is_refused():
    with pytest.raises(ValueError, match="or neither"):
        fatigue_margin_screen(**CASE, basquin_exponent=-0.1)


@pytest.mark.parametrize("exponent", [0.0, 0.1, float("nan"), True])
def test_a_nonnegative_basquin_exponent_is_refused(exponent):
    with pytest.raises(ValueError, match="basquin_exponent"):
        fatigue_margin_screen(
            **CASE, fatigue_strength_coefficient_mpa=1000.0, basquin_exponent=exponent
        )


def test_the_helpers_agree_with_the_screen():
    r = fatigue_margin_screen(**CASE)
    assert goodman_factor(SA, SM, SE, SU) == pytest.approx(r.goodman_factor, **EXACT)
    assert soderberg_factor(SA, SM, SE, SY) == pytest.approx(r.soderberg_factor, **EXACT)
    assert gerber_factor(SA, SM, SE, SU) == pytest.approx(r.gerber_factor, **EXACT)

"""Touchdown lay factor and as-laid embedment (#7322).

Reference values were computed with groundhog 0.15.0
(``groundhog.pipelinescables.stability.penetration``; ``lay_touchdown_factor``
and ``embedment_undrained_method2``), roots by ``scipy.optimize.brentq`` with
``xtol=1e-15``. groundhog's ``seabed_stiffness`` argument is Qv/W, so its
``EI k W / (z T0^2)`` equals ``EI (Qv/z) / T0^2`` used here. This is a second
implementation of the same equations, not an independent validation: the
DNV-RP-F114 clause locator is not established in this slice.
"""

import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    PipeEmbedmentError,
    static_embedment,
    touchdown_embedment,
    touchdown_lay_factor,
)

SOFT_CLAY = dict(
    diameter_m=0.5, submerged_weight_kn_per_m=2.0, drainage="undrained",
    su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0)


def test_lay_factor_matches_groundhog_and_hand_value():
    # 0.6 + 0.4 (50000 * 20 / 150^2)^0.25 = 0.6 + 0.4 * 44.444^0.25
    k = touchdown_lay_factor(
        bending_stiffness_knm2=50000.0, secant_stiffness_kpa=20.0,
        lay_tension_kn=150.0, submerged_weight_kn_per_m=2.0)
    assert k == pytest.approx(1.6327955589886445, rel=1e-12)
    assert k == pytest.approx(0.6 + 0.4 * (50000.0 * 20.0 / 150.0**2) ** 0.25, rel=1e-15)


def test_lay_factor_refuses_tension_below_minimum():
    # Minimum T0 = (3 sqrt(EI) W)^(2/3) = 102.599 kN for EI 30000 kNm2, W 2 kN/m.
    with pytest.raises(PipeEmbedmentError, match="102.6"):
        touchdown_lay_factor(
            bending_stiffness_knm2=30000.0, secant_stiffness_kpa=20.0,
            lay_tension_kn=100.0, submerged_weight_kn_per_m=2.0)


def test_lay_factor_below_one_is_not_established():
    # Stiff seabed term small: 0.6 + 0.4 (1000 * 0.1 / 1000^2)^0.25 < 1.
    with pytest.raises(PipeEmbedmentError, match="not established"):
        touchdown_lay_factor(
            bending_stiffness_knm2=1000.0, secant_stiffness_kpa=0.1,
            lay_tension_kn=1000.0, submerged_weight_kn_per_m=2.0)


@pytest.mark.parametrize("bad", [float("nan"), -1.0, True, "x", 0.0])
def test_lay_factor_refuses_bad_tension(bad):
    with pytest.raises(PipeEmbedmentError):
        touchdown_lay_factor(
            bending_stiffness_knm2=30000.0, secant_stiffness_kpa=20.0,
            lay_tension_kn=bad, submerged_weight_kn_per_m=2.0)


def test_touchdown_embedment_soft_clay_matches_groundhog():
    result = touchdown_embedment(
        **SOFT_CLAY, bending_stiffness_knm2=30000.0, lay_tension_kn=200.0)
    static = static_embedment(**SOFT_CLAY)
    assert result.static_penetration_m == pytest.approx(0.05673272689974538, rel=1e-9)
    assert result.static_penetration_m == static.penetration_m
    # Intersection of Qv(z) and k_lay(z) W, with k = Qv(z)/z.
    assert result.penetration_m == pytest.approx(0.12239491216278317, rel=1e-9)
    assert result.lay_factor == pytest.approx(1.416477859636958, rel=1e-9)
    assert result.resistance_kn_per_m == pytest.approx(2.832955719273916, rel=1e-9)
    assert result.penetration_m > result.static_penetration_m
    assert result.clause_locator == "not established"


def test_touchdown_embedment_beyond_method_limit_is_refused():
    # A low lay tension raises k_lay so far that z exceeds D/2 for the undrained form.
    with pytest.raises(PipeEmbedmentError, match="not established"):
        touchdown_embedment(
            **{**SOFT_CLAY, "submerged_weight_kn_per_m": 4.0},
            bending_stiffness_knm2=30000.0, lay_tension_kn=170.0)

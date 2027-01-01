"""UWA-05 CPT-based pile axial capacity in sand (Lehane, Schneider and Xu 2005) (#7316)."""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_uwa05 import (
    SOURCE, uwa05_area_ratio, uwa05_axial_capacity, uwa05_shaft_friction_kpa)

TAN29 = math.tan(math.radians(29.0))


def _uniform(qc=10000.0, gamma=10.0, bottom=21.5, step=0.005):
    depth = np.linspace(0.0, bottom, round(bottom / step) + 1)
    return depth, np.full_like(depth, qc), gamma * depth


def test_point_friction_worked_by_hand():
    # qc 20 MPa, s'v 100 kPa, h 10 m, D 1.0 m, closed-ended (Are 1), delta_f 29 deg. By hand:
    # s'rc = 0.03 qc Are^0.3 max(h/D, 2)^-0.5 = 600 / 10^0.5 = 189.7367 kPa;
    # qc1N = (qc/pa) / (s'v/pa)^0.5 = 200 / 1 = 200; G = 185 qc qc1N^-0.7 = 90 673.57 kPa;
    # ds'rd = 4 G dy / D = 4 x 90 673.57 x 0.00002 / 1.0 = 7.25389 kPa;
    # tau_f = 196.9905 tan 29 = 109.1939 kPa, and 0.75 of it in tension.
    tau = uwa05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 1.0, delta_f_deg=29.0)
    assert tau[0] == pytest.approx(196.9905 * TAN29, rel=1e-5)
    tension = uwa05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 1.0,
                                       delta_f_deg=29.0, tension=True)
    assert tension[0] == pytest.approx(0.75 * tau[0], rel=1e-12)


def test_friction_is_cut_off_at_two_diameters_above_the_tip():
    # max(h/D, 2): every point within 2 D of the tip takes the h = 2 D value (Lehane et al.
    # 2020 p. 471: UWA-05 adopts a 2 D cut-off).
    tau = uwa05_shaft_friction_kpa([8000.0] * 3, [50.0] * 3, [0.0, 1.0, 2.0], 1.0, 1.0,
                                   delta_f_deg=29.0)
    assert tau[0] == tau[1] == tau[2]


def test_dilation_term_vanishes_at_zero_stress_and_zero_qc():
    tau = uwa05_shaft_friction_kpa([8000.0, 0.0], [0.0, 30.0], [4.0, 4.0], 1.0, 1.0,
                                   delta_f_deg=29.0)
    assert tau[0] == pytest.approx(0.03 * 8000.0 * 2.0 ** -1.0 * TAN29, rel=1e-12)
    assert tau[1] == 0.0


def test_area_ratio_from_the_filling_ratio():
    # Are = 1 - IFR (Di / D)^2; closed-ended Are = 1 whatever the ratio.
    assert uwa05_area_ratio(1.0, 0.95, 1.0) == pytest.approx(1.0 - 0.95 ** 2, rel=1e-12)
    assert uwa05_area_ratio(1.0, 0.95, 0.5) == pytest.approx(1.0 - 0.5 * 0.95 ** 2, rel=1e-12)
    assert uwa05_area_ratio(1.0, 0.0, None) == 1.0
    with pytest.raises(ValueError, match="filling_ratio"):
        uwa05_area_ratio(1.0, 0.95, None)
    with pytest.raises(ValueError):
        uwa05_area_ratio(1.0, 0.95, 1.2)


def test_closed_ended_pile_in_uniform_sand_matches_the_closed_form_integral():
    # qc 10 MPa, s'v = 10 z, D 1 m, L 20 m, Are 1, delta_f 29 deg. Closed form:
    # shaft = pi D tan29 [0.03 qc (2D / 2^0.5 + 2 D^0.5 (L^0.5 - (2D)^0.5))
    #         + 4 x 185 qc^0.3 pa^0.35 dy / D x 10^0.35 L^1.35 / 1.35]
    # base  = (0.15 + 0.45) qc pi D^2 / 4.
    qc, d, length, pa, dy = 10000.0, 1.0, 20.0, 100.0, 2e-5
    first = 0.03 * qc * (2 * d / 2 ** 0.5 + 2 * d ** 0.5 * (length ** 0.5 - (2 * d) ** 0.5))
    second = 4 * 185 * qc ** 0.3 * pa ** 0.35 * dy / d * 10 ** 0.35 * length ** 1.35 / 1.35
    shaft = math.pi * d * TAN29 * (first + second)
    result = uwa05_axial_capacity(*_uniform(), outer_diameter_m=1.0, inner_diameter_m=0.0,
                                  penetration_m=20.0, delta_f_deg=29.0)
    assert result.effective_area_ratio == 1.0
    assert result.shaft_kn == pytest.approx(shaft, rel=2e-4)
    assert result.base_kn == pytest.approx(0.6 * qc * math.pi / 4.0, rel=1e-6)
    assert result.qc_avg_kpa == pytest.approx(qc, rel=1e-12)
    assert result.total_kn == result.shaft_kn + result.base_kn
    assert result.source == SOURCE
    tension = uwa05_axial_capacity(*_uniform(), outer_diameter_m=1.0, inner_diameter_m=0.0,
                                   penetration_m=20.0, delta_f_deg=29.0,
                                   load_direction="tension")
    assert tension.base_kn == 0.0
    assert tension.shaft_kn == pytest.approx(0.75 * result.shaft_kn, rel=1e-12)


def test_open_ended_pile_base_uses_the_effective_area_ratio():
    # Fully coring (filling ratio 1), Di/D = 0.95: Are = 0.0975; qb0.1 = (0.15 + 0.45 Are) qc.
    result = uwa05_axial_capacity(*_uniform(), outer_diameter_m=1.0, inner_diameter_m=0.95,
                                  penetration_m=20.0, delta_f_deg=29.0, filling_ratio=1.0)
    are = 1.0 - 0.95 ** 2
    assert result.effective_area_ratio == pytest.approx(are, rel=1e-12)
    assert result.base_kn == pytest.approx((0.15 + 0.45 * are) * 10000.0 * math.pi / 4.0,
                                           rel=1e-6)


def test_refusals():
    depth, qc, sv = _uniform()
    with pytest.raises(ValueError, match="filling_ratio"):
        uwa05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.95,
                             penetration_m=20.0, delta_f_deg=29.0)
    with pytest.raises(ValueError, match="L \\+ 1.5 D"):
        uwa05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                             penetration_m=21.0, delta_f_deg=29.0)
    with pytest.raises(ValueError, match="load_direction"):
        uwa05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                             penetration_m=20.0, delta_f_deg=29.0, load_direction="up")
    with pytest.raises(ValueError, match="delta_f_deg"):
        uwa05_shaft_friction_kpa([1.0], [1.0], [1.0], 1.0, 1.0, delta_f_deg=90.0)


def test_two_point_profile_integrates_the_shaft_between_the_cpt_nodes():
    # Same check as Fugro-05 (review r5060380318): depth [0, 21.5] gives the closed form of
    # the uniform profile, since qc and s'v interpolate linearly between the two nodes.
    qc, d, length, pa, dy = 10000.0, 1.0, 20.0, 100.0, 2e-5
    first = 0.03 * qc * (2 * d / 2 ** 0.5 + 2 * d ** 0.5 * (length ** 0.5 - (2 * d) ** 0.5))
    second = 4 * 185 * qc ** 0.3 * pa ** 0.35 * dy / d * 10 ** 0.35 * length ** 1.35 / 1.35
    shaft = math.pi * d * TAN29 * (first + second)
    depth = np.array([0.0, 21.5])
    result = uwa05_axial_capacity(depth, np.full(2, qc), 10.0 * depth, outer_diameter_m=1.0,
                                  inner_diameter_m=0.0, penetration_m=20.0, delta_f_deg=29.0)
    assert result.shaft_kn == pytest.approx(shaft, rel=1e-3)


def test_limits_state_that_the_shaft_grid_only_reduces_sampling_dependence():
    # After-merge read of #8507: the refined grid is not sampling-independent, so the
    # returned limits must not let a reader assume it is.
    from digitalmodel.geotechnical.pile_axial_uwa05 import LIMITS
    assert any("reduces, not removes" in item and "4000-step" in item for item in LIMITS)

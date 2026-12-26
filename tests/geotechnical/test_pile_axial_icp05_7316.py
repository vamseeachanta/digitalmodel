# ABOUTME: Value tests for the ICP-05 CPT method (#7316): shaft friction, plug test and base.
# ABOUTME: Expected values are hand evaluations of Gandina (2018) Tables 2.1 and 2.2.
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_icp05 import (
    D_CPT_M, SOURCE, icp05_axial_capacity, icp05_base_resistance_kpa, icp05_is_plugged,
    icp05_shaft_friction_kpa)


def _tan(deg):
    return math.tan(math.radians(deg))


def test_shaft_friction_compression_closed_form():
    # qc 10 MPa, s'v 100 kPa (pref), h/R* = 16, D = 1 m closed-ended (R* = 0.5 m)
    tau = icp05_shaft_friction_kpa([10000.0], [100.0], [8.0], 1.0, 0.0, delta_f_deg=29.0)
    sigma_rc = 0.029 * 10000.0 * 16.0 ** -0.38
    g0 = 185.0 * 10000.0 * (100.0 / 100.0) ** 0.7 * (10000.0 / 100.0) ** -0.7  # qc1N = 100
    dilation = 4.0 * g0 * 0.02e-3 / 1.0
    assert sigma_rc == pytest.approx(101.119, abs=1e-3)
    assert tau[0] == pytest.approx((sigma_rc + dilation) * _tan(29.0), rel=1e-12)


def test_shaft_friction_floor_at_h_over_r_star_eight():
    near_tip = icp05_shaft_friction_kpa([10000.0, 10000.0], [100.0, 100.0], [0.0, 4.0],
                                        1.0, 0.0, delta_f_deg=29.0)
    assert near_tip[0] == pytest.approx(near_tip[1], rel=1e-12)


def test_shaft_friction_tension_factors_a_and_b():
    args = ([10000.0], [100.0], [8.0], 2.0, 1.9)
    comp = icp05_shaft_friction_kpa(*args, delta_f_deg=29.0)
    tens = icp05_shaft_friction_kpa(*args, delta_f_deg=29.0, tension=True)
    r_star = math.sqrt(1.0 - 0.95 ** 2)
    sigma_rc = 0.029 * 10000.0 * (8.0 / r_star) ** -0.38
    dilation = 4.0 * 185.0 * 10000.0 * 100.0 ** -0.7 * 0.02e-3 / 2.0
    assert comp[0] == pytest.approx((sigma_rc + dilation) * _tan(29.0), rel=1e-12)
    # open-ended in tension: a = 0.9 on the whole bracket, b = 0.8 on the s'rc term
    assert tens[0] == pytest.approx(0.9 * (0.8 * sigma_rc + dilation) * _tan(29.0), rel=1e-12)


def test_base_closed_ended_scale_rule_and_floor():
    assert D_CPT_M == 0.036
    assert icp05_base_resistance_kpa(10000.0, 0.3, 0.0) == pytest.approx(
        10000.0 * (1.0 - 0.5 * math.log10(0.3 / 0.036)), rel=1e-12)
    assert icp05_base_resistance_kpa(10000.0, 1.0, 0.0) == pytest.approx(3000.0, rel=1e-12)


def test_plug_criterion_and_open_ended_base():
    # D 2.0, Di 1.9, Dr 0.6: Di >= 2 (Dr - 0.3) = 0.6 -> unplugged, qb/qc = Ar = 0.0975
    assert not icp05_is_plugged(1.9, 0.6, 20000.0)
    assert icp05_base_resistance_kpa(20000.0, 2.0, 1.9, relative_density=0.6) == pytest.approx(
        20000.0 * 0.0975, rel=1e-12)
    # D 0.5, Di 0.45, Dr 0.8: 1.0 > 0.45 and 0.083 * 200 * 0.036 = 0.5976 > 0.45 -> plugged
    assert icp05_is_plugged(0.45, 0.8, 20000.0)
    assert icp05_base_resistance_kpa(20000.0, 0.5, 0.45, relative_density=0.8) == pytest.approx(
        20000.0 * (0.5 - 0.25 * math.log10(0.5 / 0.036)), rel=1e-12)


def test_open_ended_base_needs_relative_density():
    with pytest.raises(ValueError, match="relative_density"):
        icp05_base_resistance_kpa(20000.0, 2.0, 1.9)


def test_axial_capacity_uniform_profile_matches_integral():
    depth = np.array([0.0, 30.0])
    qc = np.array([10000.0, 10000.0])
    sigma_v = np.array([0.0, 300.0])
    cap = icp05_axial_capacity(depth, qc, sigma_v, outer_diameter_m=1.0, inner_diameter_m=0.0,
                               penetration_m=20.0, delta_f_deg=29.0)
    z = np.linspace(0.0, 20.0, 200001)
    tau = icp05_shaft_friction_kpa(np.full_like(z, 1.0e4), z * 10.0, 20.0 - z, 1.0, 0.0,
                                   delta_f_deg=29.0)
    shaft = math.pi * 1.0 * float(np.sum((tau[1:] + tau[:-1]) / 2.0 * np.diff(z)))
    assert cap.shaft_kn == pytest.approx(shaft, rel=1e-4)
    assert cap.base_kn == pytest.approx(3000.0 * math.pi / 4.0, rel=1e-12)
    assert cap.total_kn == pytest.approx(cap.shaft_kn + cap.base_kn, rel=1e-12)
    assert cap.plugged is None
    assert cap.source == SOURCE
    tens = icp05_axial_capacity(depth, qc, sigma_v, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                penetration_m=20.0, delta_f_deg=29.0, load_direction="tension")
    assert tens.base_kn == 0.0
    assert tens.shaft_kn < cap.shaft_kn


@pytest.mark.parametrize("kwargs", [dict(delta_f_deg=0.0), dict(delta_f_deg=29.0, tension=1)])
def test_shaft_friction_rejects_bad_inputs(kwargs):
    with pytest.raises((ValueError, TypeError)):
        icp05_shaft_friction_kpa([1.0], [1.0], [1.0], 1.0, 0.0, **kwargs)

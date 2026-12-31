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


# Follow-up to #8601: equality at either plug threshold means unplugged (Prendergast et al.
# 2020, Eq. 10 reads Di >= ...). Both thresholds are computed in floats that round up:
# 2.0 * (0.4 - 0.3) = 0.20000000000000007 and 0.083 * 6600 / 100 * 0.036 = 0.19720800000000002.
@pytest.mark.parametrize("inner, dr, qc_avg, plugged", [
    # density threshold 2 (Dr - 0.3) = 0.2 m; cone threshold 0.5976 m is not reached
    (0.2, 0.4, 20000.0, False),
    (0.2 * (1.0 + 1e-6), 0.4, 20000.0, False),
    (0.2 * (1.0 - 1e-6), 0.4, 20000.0, True),
    # cone threshold 0.083 * 66 * 0.036 = 0.197208 m; density threshold 1.0 m is not reached
    (0.197208, 0.8, 6600.0, False),
    (0.197208 * (1.0 + 1e-6), 0.8, 6600.0, False),
    (0.197208 * (1.0 - 1e-6), 0.8, 6600.0, True),
    # Dr = 0.3 gives a zero density threshold: any open pile is unplugged
    (1e-6, 0.3, 20000.0, False),
    # NumPy scalar types are accepted like floats
    (np.float32(0.25), np.float64(0.4), np.int64(20000), False),
])
def test_plug_threshold_equality_is_unplugged(inner, dr, qc_avg, plugged):
    assert icp05_is_plugged(inner, dr, qc_avg) is plugged


def test_base_at_density_threshold_uses_annulus():
    # D 0.21, Di 0.2, Dr 0.4: unplugged, qb = 20000 (1 - (0.2/0.21)^2) = 1859.410431 kPa,
    # not the plugged 20000 (0.5 - 0.25 log10(0.21/0.036)) = 6170.416030 kPa
    qb = icp05_base_resistance_kpa(20000.0, 0.21, 0.2, relative_density=0.4)
    assert qb == pytest.approx(1859.410431, abs=1e-6)
    assert qb * math.pi * 0.21 ** 2 / 4.0 == pytest.approx(64.402649, abs=1e-6)


def test_base_at_cone_threshold_uses_annulus():
    # D 0.2, Di 0.197208, qc 6600, Dr 0.8: unplugged, qb = 6600 (1 - 0.98604^2) = 182.985781 kPa,
    # not the plugged 6600 (0.5 - 0.25 log10(0.2/0.036)) = 2071.199633 kPa
    qb = icp05_base_resistance_kpa(6600.0, 0.2, 0.197208, relative_density=0.8)
    assert qb == pytest.approx(182.985781, abs=1e-6)


_BAD = [float("nan"), float("inf"), None, True, np.bool_(False), np.ma.masked, 1j,
        np.timedelta64(1, "s"), np.datetime64("2020-01-01"), "0.4", "abc"]


@pytest.mark.parametrize("position", [0, 1, 2])
@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_plug_test_refuses_non_real_inputs(position, bad):
    args = [0.2, 0.4, 20000.0]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        icp05_is_plugged(*args)


@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_open_base_refuses_non_real_relative_density(bad):
    with pytest.raises((TypeError, ValueError)):
        icp05_base_resistance_kpa(20000.0, 0.21, 0.2, relative_density=bad)


@pytest.mark.parametrize("args", [(0.0, 0.4, 1.0), (-0.1, 0.4, 1.0), (0.2, -0.01, 1.0),
                                  (0.2, 1.01, 1.0), (0.2, 0.4, -1.0)])
def test_plug_test_refuses_out_of_domain(args):
    with pytest.raises(ValueError):
        icp05_is_plugged(*args)


@pytest.mark.parametrize("position", [0, 1, 2, 3])
@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_closed_base_refuses_non_real_inputs(position, bad):
    if bad is None and position == 3:
        pytest.skip("Dr None is the closed-ended default")
    args = [10000.0, 1.0, 0.0, 0.5]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        icp05_base_resistance_kpa(*args[:3], relative_density=args[3])

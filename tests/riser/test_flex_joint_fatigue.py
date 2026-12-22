"""Hand-worked checks for flexible-joint rotation sharing and fatigue terms."""

import math

import pytest

from digitalmodel.riser import flex_joint_fatigue as fj


def test_stress_joint_taper():
    # 40 mm top over 0.3 m, linear to 25 mm at 2.3 m: midway (1.3 m) is 32.5 mm
    assert fj.stress_joint_wall_thickness(0.1, 40.0, 25.0, 0.3, 2.3) == 40.0
    assert fj.stress_joint_wall_thickness(1.3, 40.0, 25.0, 0.3, 2.3) == pytest.approx(32.5)
    assert fj.stress_joint_wall_thickness(3.0, 40.0, 25.0, 0.3, 2.3) == 25.0
    # k at its limit (15 / 2^2 = 3.75): the wall reaches t_pipe at L with zero slope
    k = fj.stress_joint_taper_limit(40.0, 25.0, 0.3, 2.3)
    assert k == pytest.approx(3.75)
    assert fj.stress_joint_wall_thickness(2.2999999, 40.0, 25.0, 0.3, 2.3, k) == pytest.approx(25.0, abs=1e-5)


def test_rotational_stiffness_and_share():
    # EI = 1e7 N m^2, T = 1e6 N: K = sqrt(1e13) = 3.1623e6 N m/rad
    k = fj.tensioned_beam_rotational_stiffness(1e7, 1e6)
    assert k == pytest.approx(3.16227766e6)
    # equal stiffnesses share the rotation equally
    assert fj.joint_rotation_share(0.1, k, k) == pytest.approx(0.05)


def test_tensioned_pipe_step_constant_moment_without_rotation():
    # phi = 0: dM/dz = 0 in the predictor; dphi = M dz / EI = 1e4 * 0.1 / 1e7 = 1e-4
    mp, pp, mn, pn = fj.tensioned_pipe_step(1e4, 0.0, 0.1, 1e6, 1e7, 1e7)
    assert mp == 1e4
    assert pp == pytest.approx(1e-4)
    # corrector: M' = M + T sin(5e-5) dz = 1e4 + 5.0; phi' = (1e4 + 10005) / 2 * 0.1 / 1e7
    assert mn == pytest.approx(1e4 + 1e6 * math.sin(5e-5) * 0.1)
    assert pn == pytest.approx((1e4 + mn) / 2 * 0.1 / 1e7)


def test_interpolation_and_correction():
    xs, ys = [0.0, 1.0, 2.0], [100.0, 80.0, 70.0]
    assert fj.interpolate_clamped(0.5, xs, ys) == pytest.approx(90.0)
    assert fj.interpolate_clamped(-1.0, xs, ys) == 100.0
    assert fj.interpolate_clamped(5.0, xs, ys) == 70.0
    # (1 + 60/100) / (1 + 80/100) = 1.6 / 1.8
    assert fj.rotation_correction_factor(60.0, 100.0, 80.0) == pytest.approx(1.6 / 1.8)
    # constant stiffness table: one pass gives the final answer
    th, kk = fj.corrected_rotation_amplitude(1.0, 60.0, 100.0, xs, [80.0] * 3)
    assert th == pytest.approx(1.6 / 1.8)
    assert kk == 80.0


def test_stress_range_and_damage():
    # 1e5 N / 1e-2 m^2 + 0.5 * 2e4 N m / 1e-3 m^3 = 1e7 + 1e7 Pa
    assert fj.nominal_stress_range(1e5, 1e-2, 2e4, 1e-3, 0.5) == pytest.approx(2e7)
    # DNV-RP-C203 (2011) D curve in air: log a1 12.164, m1 3, log a2 15.606, m2 5, knee 52.63 MPa
    # 1e6 cycles at 100 MPa: N = 10^(12.164 - 6) = 1.4588e6, D = 0.6855
    d = fj.two_slope_damage(1e6, 100.0, 12.164, 3, 15.606, 5, 52.63)
    assert d == pytest.approx(1e6 / 10 ** 6.164, rel=1e-12)
    # below the knee, 40 MPa uses m = 5: N = 10^(15.606 - 5 log10 40)
    d2 = fj.two_slope_damage(1e6, 40.0, 12.164, 3, 15.606, 5, 52.63)
    assert d2 == pytest.approx(1e6 / 10 ** (15.606 - 5 * math.log10(40.0)))
    assert fj.two_slope_damage(1e6, 0.0, 12.164, 3, 15.606, 5, 52.63) == 0.0

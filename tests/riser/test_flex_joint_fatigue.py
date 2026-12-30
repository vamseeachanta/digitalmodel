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
    # parabolic interior at k = 3.75 mm/m^2, midway (u = 1 m): 3.75 - 15 + 40 = 28.75 mm (linear: 32.5 mm)
    assert fj.stress_joint_wall_thickness(1.3, 40.0, 25.0, 0.3, 2.3, k) == pytest.approx(28.75, rel=1e-12, abs=0)


def test_tube_second_moment():
    # 0.18 m bore, 0.01 m wall: pi/64 (0.2^4 - 0.18^4) = 2.7009843e-5 m^4
    assert fj.tube_second_moment(0.18, 0.01) == pytest.approx(2.7009842839238267e-05, rel=1e-12, abs=0)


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
    assert pp == pytest.approx(1e-4, rel=1e-15, abs=0)
    # corrector: M' = M + T sin(5e-5) dz = 1e4 + 5.0; phi' = (1e4 + 10005) / 2 * 0.1 / 1e7
    assert mn == pytest.approx(1e4 + 1e6 * math.sin(5e-5) * 0.1)
    assert pn == pytest.approx((1e4 + mn) / 2 * 0.1 / 1e7, rel=1e-15, abs=0)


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


def test_correction_with_varying_stiffness():
    # k(theta) falls from 100 to 80 to 70 over 0, 1, 2 rad; k0 = 60, K = 100, theta_0 = 1 rad
    xs, ys = [0.0, 1.0, 2.0], [100.0, 80.0, 70.0]
    th1, _ = fj.corrected_rotation_amplitude(1.0, 60.0, 100.0, xs, ys, iterations=1)
    assert th1 == pytest.approx(1.6 / 1.8, rel=1e-12, abs=0)  # 0.888889 after one pass
    th4, k4 = fj.corrected_rotation_amplitude(1.0, 60.0, 100.0, xs, ys)
    assert th4 == pytest.approx(0.876905041031653, rel=1e-12, abs=0)
    assert k4 == pytest.approx(82.46189917936694, rel=1e-12, abs=0)
    # fixed point theta = 1.6 / (1 + k(theta)/100) is 0.8768944 rad; four passes are within 1.3e-5
    th_inf, _ = fj.corrected_rotation_amplitude(1.0, 60.0, 100.0, xs, ys, iterations=60)
    assert th_inf == pytest.approx(0.8768943743823395, rel=1e-12, abs=0)
    assert abs(th4 - th_inf) / th_inf < 1.3e-5
    # the four-pass accuracy is specific to this table: with K = 10 instead of 100
    # four passes give 0.73459593 rad against the fixed point 0.73443556 (2.18e-4)
    th4_k10, _ = fj.corrected_rotation_amplitude(1.0, 60.0, 10.0, xs, ys)
    th_inf_k10, _ = fj.corrected_rotation_amplitude(1.0, 60.0, 10.0, xs, ys, iterations=200)
    assert th4_k10 == pytest.approx(0.7345959268387598, rel=1e-12, abs=0)
    assert th_inf_k10 == pytest.approx(0.7344355629253626, rel=1e-12, abs=0)
    assert abs(th4_k10 - th_inf_k10) / th_inf_k10 == pytest.approx(2.1835e-4, rel=1e-3, abs=0)
    with pytest.raises(ValueError):
        fj.corrected_rotation_amplitude(1.0, 60.0, 100.0, xs, ys, iterations=0)


def test_stress_range_and_damage():
    # 1e5 N / 1e-2 m^2 + 0.5 * 2e4 N m / 1e-3 m^3 = 1e7 + 1e7 Pa
    assert fj.nominal_stress_range(1e5, 1e-2, 2e4, 1e-3, 0.5) == pytest.approx(2e7)
    # DNV-RP-C203 (2011) D curve in air: log a1 12.164, m1 3, log a2 15.606, m2 5, knee 52.63 MPa
    # 1e6 cycles at 100 MPa: N = 10^(12.164 - 6) = 1.4588e6, D = 0.6855
    d = fj.two_slope_damage(1e6, 100.0, 12.164, 3, 15.606, 5, 52.63)
    assert d == pytest.approx(1e6 / 10 ** 6.164, rel=1e-12, abs=0)
    # below the knee, 40 MPa uses m = 5: N = 10^(15.606 - 5 log10 40)
    d2 = fj.two_slope_damage(1e6, 40.0, 12.164, 3, 15.606, 5, 52.63)
    assert d2 == pytest.approx(0.025368802, rel=1e-8, abs=0)
    assert d2 == pytest.approx(1e6 / 10 ** (15.606 - 5 * math.log10(40.0)), rel=1e-12, abs=0)
    assert fj.two_slope_damage(1e6, 0.0, 12.164, 3, 15.606, 5, 52.63) == 0.0


def test_factored_damage_crosses_the_knee():
    # 40 MPa nominal, SCF 2, thickness factor 1.25 -> 100 MPa, above the 52.63 MPa knee (m = 3);
    # damage multiplier 2: D = 2 * 1e6 / 10^(12.164 - 3 * 2) = 1.37097645
    d = fj.two_slope_damage(1e6, 40.0, 12.164, 3, 15.606, 5, 52.63, scf=2.0, thickness_factor=1.25,
                            damage_factor=2.0)
    assert d == pytest.approx(1.370976452905324, rel=1e-12, abs=0)


def test_stress_range_in_pa_is_converted_to_the_sn_unit():
    # nominal_stress_range gives Pa; the D-curve intercepts are in MPa, so divide by 1e6.
    # 2e7 Pa = 20 MPa, below the knee: D = 1e6 / 10^(15.606 - 5 log10 20) = 7.92775e-4
    s_pa = fj.nominal_stress_range(1e5, 1e-2, 2e4, 1e-3, 0.5)
    d = fj.two_slope_damage(1e6, s_pa / 1e6, 12.164, 3, 15.606, 5, 52.63)
    assert d == pytest.approx(0.0007927750584426521, rel=1e-12, abs=0)


@pytest.mark.parametrize("count", [-1e6, float("nan"), float("inf")])
@pytest.mark.parametrize("stress", [0, 100])
def test_miner_count_before_zero_stress(count, stress):
    with pytest.raises(ValueError, match="cycles"):
        fj.two_slope_damage(count, stress, 12, 3, 16, 5, 100)

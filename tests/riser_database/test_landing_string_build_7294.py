"""Build or drop of inclination in the wall-friction torque loss (#7294).

Soft-string element of Johancsik, Friesen and Dawson (1984), JPT 36(6),
SPE-11380-PA: N = sqrt((T d_alpha sin(theta))**2 + (T d_theta + W sin(theta))**2).
A string under effective tension T on a path of curvature kappa carries a
lateral load T kappa per metre toward the centre of curvature. In a build
(inclination rising with depth at b rad/m) that centre is on the high side,
so the tension term opposes the low-side weight term; in a drop it adds:

    N per metre = sqrt((a T sin(theta))**2 + (w sin(theta) - b T)**2),
    theta(z) = theta_top + b z,  T(z) = T_top - w z.

The comparator integrates that expression with ``scipy.integrate.quad`` over
the string, from the DP-6.625-04 sheet numbers written by hand (adjusted
weight, capacity, closed-end displacement, built-in length, tool-joint OD);
the code under test is not used to build it. Rates, friction factor,
inclination and loads are assumed example inputs.
"""

import math

import pytest
from scipy.integrate import quad

from digitalmodel.riser_database import landing_string_joints as lsj

G = 9.80665
RHO = 1025.0
LB, FT, IN = 0.45359237, 0.3048, 0.0254
LBF_FT = 4.4482216152605 * 0.3048  # N m per lbf-ft
INPUTS = {"payload_n": 1.0e6, "overpull_n": 0.0, "inside_fluid_density_kg_m3": RHO,
          "outside_fluid_density_kg_m3": RHO, "surface_pressure_pa": 0.0,
          "gravity_m_s2": G, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": "assumed example inputs for the test"}


def _row_id():
    return {r["spec_no"]: r["id"] for r in lsj.load_joints()}["DP-6.625-04"]


def _quad_loss(joints, mu, theta_top_deg, build_deg_per_30m, turn_deg_per_30m=0.0):
    # DP-6.625-04: 48.6 lb/ft, capacity 14.07 l/m, closed-end 23.31 l/m, 31.89 ft, TJ OD 8.5 in.
    w = G * (48.6 * LB / FT - RHO * (23.31 - 14.07) * 1e-3)  # N/m, buoyed
    length = joints * 31.89 * FT
    t_top = INPUTS["payload_n"] + w * length
    a = math.radians(turn_deg_per_30m) / 30.0
    b = math.radians(build_deg_per_30m) / 30.0
    th0 = math.radians(theta_top_deg)

    def n(z):
        t, s = t_top - w * z, math.sin(th0 + b * z)
        return math.hypot(a * t * s, w * s - b * t)

    r = 8.5 * IN / 2
    return mu * r * quad(n, 0.0, length, epsabs=0.0, epsrel=1e-12, limit=200)[0]


def _screen(contact, joints=100, torque_lbf_ft=40000.0):
    return lsj.tension_screen([(_row_id(), joints)], surface_torque_n_m=torque_lbf_ft * LBF_FT,
                              wall_contact=contact, **INPUTS)


@pytest.mark.parametrize("build", [0.25, -0.25])
def test_build_and_drop_match_the_integrated_soft_string_normal_force(build):
    # 100 joints are 972 m: 40 deg at the top, 48.1 or 31.9 deg at the bottom.
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25, "build_rate_deg_per_30m": build}
    res = _screen(contact)
    loss = _quad_loss(100, 0.25, 40.0, build)
    t_s = 40000.0 * LBF_FT
    # Gauss-Legendre along each joint: quadrature error only.
    assert t_s - res["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-9)
    assert "build" in res["wall_contact"]["method"]


def test_drop_presses_harder_than_a_straight_path_and_build_less():
    base = {"inclination_deg": 40.0, "friction_factor": 0.25}
    built = _screen({**base, "build_rate_deg_per_30m": 0.25})["torque_at_bottom_n_m"]
    dropped = _screen({**base, "build_rate_deg_per_30m": -0.25})["torque_at_bottom_n_m"]
    straight = _screen(base)["torque_at_bottom_n_m"]
    # Less torque left means more lost: the build lifts the string off the low side.
    assert dropped < straight < built


def test_build_with_turn_matches_the_integral():
    contact = {"inclination_deg": 10.0, "friction_factor": 0.3,
               "build_rate_deg_per_30m": 0.5, "turn_rate_deg_per_30m": 2.0}
    res = _screen(contact, joints=60, torque_lbf_ft=30000.0)
    loss = _quad_loss(60, 0.3, 10.0, 0.5, 2.0)
    assert 30000.0 * LBF_FT - res["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-9)


def test_zero_build_rate_reproduces_the_turn_only_result():
    base = {"inclination_deg": 3.0, "friction_factor": 0.25, "turn_rate_deg_per_30m": 3.0}
    turned = _screen(base)
    built = _screen({**base, "build_rate_deg_per_30m": 0.0})
    assert built["torque_at_bottom_n_m"] == pytest.approx(turned["torque_at_bottom_n_m"],
                                                          rel=1e-12)


@pytest.mark.parametrize("rate", [float("nan"), True, "1"])
def test_build_rate_is_refused_when_not_a_number(rate):
    with pytest.raises(ValueError):
        _screen({"inclination_deg": 3.0, "friction_factor": 0.2, "build_rate_deg_per_30m": rate},
                joints=10)


@pytest.mark.parametrize("build", [-0.1, 2.7])
def test_build_rate_is_refused_when_the_path_leaves_0_to_90_degrees(build):
    # 100 joints of 31.89 ft are 972 m: from 3 deg, -0.1 deg/30 m ends at -0.24 deg
    # (below vertical) and +2.7 deg/30 m at 90.5 deg (past horizontal).
    with pytest.raises(ValueError, match="inclination"):
        _screen({"inclination_deg": 3.0, "friction_factor": 0.2, "build_rate_deg_per_30m": build})


def test_normal_force_sign_change_inside_a_joint_is_integrated():
    # Codex review case on #8305 (thread r5059714750): one joint, 40 deg, build
    # 1 deg/30 m, mu 0.25. At this payload w sin(theta) - b T changes sign inside
    # the joint, so a single midpoint value of |w sin(theta) - b T| is near zero
    # while the integral of the magnitude is about 0.40 N m.
    payload = 680321.9275
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25, "build_rate_deg_per_30m": 1.0}
    inputs = {**INPUTS, "payload_n": payload}
    res = lsj.tension_screen([(_row_id(), 1)], surface_torque_n_m=0.2, wall_contact=contact,
                             **inputs)
    w = G * (48.6 * LB / FT - RHO * (23.31 - 14.07) * 1e-3)
    length = 31.89 * FT
    b, th0 = math.radians(1.0) / 30.0, math.radians(40.0)
    t_top = payload + w * length

    def g(z):
        return w * math.sin(th0 + b * z) - b * (t_top - w * z)

    assert g(0.0) * g(length) < 0.0  # the case does cross zero inside the joint
    lo, hi = 0.0, length
    for _ in range(200):  # bisection for the crossing, used as a quad break point
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if g(lo) * g(mid) > 0 else (lo, mid)
    r = 8.5 * IN / 2
    loss = 0.25 * r * (quad(lambda z: abs(g(z)), 0.0, lo, epsabs=0.0, epsrel=1e-12)[0]
                       + quad(lambda z: abs(g(z)), lo, length, epsabs=0.0, epsrel=1e-12)[0])
    assert loss == pytest.approx(0.4033, rel=1e-3)
    assert res["sections"][0]["torque_top_n_m"] == pytest.approx(0.2)
    assert res["torque_at_bottom_n_m"] == pytest.approx(0.0, abs=1e-12)
    assert res["wall_contact"]["torque_reaches_bottom"] is False


def test_build_loss_matches_the_integral_to_quadrature_precision():
    # 100 joints from 40 deg at 1 deg/30 m under a 1 MN payload: w sin(theta) - b T
    # is negative at the top and crosses zero near the bottom of the string.
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25, "build_rate_deg_per_30m": 1.0}
    res = _screen(contact)
    loss = _quad_loss(100, 0.25, 40.0, 1.0)
    assert 40000.0 * LBF_FT - res["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-9)


def test_inclination_carries_on_across_joint_types():
    # Codex review on #8342: one 100-joint entry and two 50-joint entries of the
    # same joint are the same string, so they must lose the same torque.
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25, "build_rate_deg_per_30m": 1.0}
    one = _screen(contact)
    two = lsj.tension_screen([(_row_id(), 50), (_row_id(), 50)],
                             surface_torque_n_m=40000.0 * LBF_FT, wall_contact=contact, **INPUTS)
    assert two["torque_at_bottom_n_m"] == pytest.approx(one["torque_at_bottom_n_m"], rel=1e-9)
    loss = _quad_loss(100, 0.25, 40.0, 1.0)
    assert 40000.0 * LBF_FT - two["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-9)


@pytest.mark.parametrize("top, rate, valid", [
    (12.784, 1.90, False), (12.783999, 1.90, True),
    (50.8, -1.25, True), (50.799999, -1.25, False),
])
def test_bottom_inclination_includes_zero_and_excludes_ninety(top, rate, valid):
    # DP-6.625-05, 125 x 32 ft = 1219.2 m. Build 77.216 deg or drop 50.8 deg.
    joint = next(r["id"] for r in lsj.load_joints() if r["spec_no"] == "DP-6.625-05")
    contact = {"inclination_deg": top, "friction_factor": 0.25, "build_rate_deg_per_30m": rate}

    def screen():
        return lsj.tension_screen([(joint, 125)], surface_torque_n_m=40000 * LBF_FT,
                                  wall_contact=contact, **INPUTS)

    if valid:
        assert screen()["torque_at_bottom_n_m"] > 0
    else:
        with pytest.raises(ValueError, match="inclination at the bottom"):
            screen()


def test_turn_at_build_cancellation_exhausts_surface_torque():
    # DP-6.625-04, integrated by composite Simpson over 65536 equal intervals.
    contact = {"inclination_deg": 2.0, "friction_factor": 0.25,
               "build_rate_deg_per_30m": 2.0, "turn_rate_deg_per_30m": 0.2}

    def screen(torque):
        return lsj.tension_screen([(_row_id(), 1)], **(INPUTS | {"payload_n": 22000.0}),
                                  surface_torque_n_m=torque, wall_contact=contact)

    stalled = screen(1.23)
    assert stalled["wall_contact"]["torque_reaches_bottom"] is False
    assert stalled["torque_at_bottom_n_m"] == 0.0
    assert 2.0 - screen(2.0)["torque_at_bottom_n_m"] == pytest.approx(1.230034072858, abs=1e-10)

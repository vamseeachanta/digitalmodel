"""Dogleg (tension) term of the wall-friction torque loss (#7294).

Soft-string element of Johancsik, Friesen and Dawson (1984), "Torque and Drag
in Directional Wells - Prediction and Measurement", JPT 36(6), SPE-11380-PA:
N = sqrt((T d_alpha sin(theta))**2 + (T d_theta + W sin(theta))**2). At a
constant inclination theta with an azimuth turn rate a (rad/m), d_theta = 0
and d_alpha = a ds, so the normal force per metre is
sin(theta) sqrt((a T)**2 + w**2). With the effective tension linear in depth
along one joint type, T = T_b + w s (s measured up from the bottom of the
type), the torque loss of the type has the closed form used below:

    mu r sin(theta) / (a w) * [F(a T_top) - F(a T_bot)],
    F(u) = u sqrt(w**2 + u**2) / 2 + w**2 asinh(u / w) / 2.

The comparator is written by hand from the DP-6.625-04 sheet numbers
(adjusted weight, capacity, closed-end displacement, built-in length,
tool-joint OD); the code under test is not used to build it. Turn rate,
friction factor, inclination and loads are assumed example inputs.
"""

import math

import pytest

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


def _closed_form_loss(joints, mu, theta_deg, turn_deg_per_30m):
    # DP-6.625-04: 48.6 lb/ft, capacity 14.07 l/m, closed-end 23.31 l/m, 31.89 ft, TJ OD 8.5 in.
    w = G * (48.6 * LB / FT - RHO * (23.31 - 14.07) * 1e-3)  # N/m, buoyed
    length = joints * 31.89 * FT
    t_bot = INPUTS["payload_n"]
    t_top = t_bot + w * length
    a = math.radians(turn_deg_per_30m) / 30.0

    def f(u):
        return u * math.sqrt(w * w + u * u) / 2 + w * w * math.asinh(u / w) / 2

    r = 8.5 * IN / 2
    return mu * r * math.sin(math.radians(theta_deg)) / (a * w) * (f(a * t_top) - f(a * t_bot))


def test_dogleg_term_matches_the_closed_form_soft_string_integral():
    rid = _row_id()
    t_s = 40000.0 * LBF_FT
    contact = {"inclination_deg": 3.0, "friction_factor": 0.25, "turn_rate_deg_per_30m": 3.0}
    res = lsj.tension_screen([(rid, 100)], surface_torque_n_m=t_s, wall_contact=contact,
                             **INPUTS)
    loss = _closed_form_loss(100, 0.25, 3.0, 3.0)
    assert res["torque_at_bottom_n_m"] == pytest.approx(t_s - loss, rel=1e-6)
    straight = lsj.tension_screen(
        [(rid, 100)], surface_torque_n_m=t_s,
        wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25}, **INPUTS)
    # The tension term only adds normal force.
    assert res["torque_at_bottom_n_m"] < straight["torque_at_bottom_n_m"]
    assert "dogleg" in res["wall_contact"]["method"]


def test_zero_turn_rate_reproduces_the_straight_string_result():
    rid = _row_id()
    t_s = 30000.0 * LBF_FT
    base = {"inclination_deg": 4.0, "friction_factor": 0.3}
    straight = lsj.tension_screen([(rid, 80)], surface_torque_n_m=t_s, wall_contact=base,
                                  **INPUTS)
    turned = lsj.tension_screen([(rid, 80)], surface_torque_n_m=t_s,
                                wall_contact={**base, "turn_rate_deg_per_30m": 0.0}, **INPUTS)
    assert turned["torque_at_bottom_n_m"] == pytest.approx(
        straight["torque_at_bottom_n_m"], rel=1e-12)


@pytest.mark.parametrize("rate", [-1.0, float("nan"), True])
def test_turn_rate_is_refused_when_negative_or_not_a_number(rate):
    with pytest.raises(ValueError):
        lsj.tension_screen([(_row_id(), 10)], surface_torque_n_m=1.0e4,
                           wall_contact={"inclination_deg": 3.0, "friction_factor": 0.2,
                                         "turn_rate_deg_per_30m": rate}, **INPUTS)

"""Torque loss to wall friction in the landing-string screen (#7294).

Soft-string form of Johancsik, Friesen and Dawson (1984), "Torque and Drag in
Directional Wells - Prediction and Measurement", JPT 36(6), SPE-11380-PA: on a
straight element of buoyed weight W at inclination theta the normal force is
N = W sin(theta) and the torque loss is mu N r. The comparators below are
written by hand from the DP-6.625-04 and DP-6.625-05 sheet numbers (adjusted
weight, capacity, closed-end displacement, built-in length, tool-joint OD);
the code under test is not used to build them. Friction factor, inclination
and loads are assumed example inputs.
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


def _ids():
    rows = {r["spec_no"]: r["id"] for r in lsj.load_joints()}
    return rows["DP-6.625-04"], rows["DP-6.625-05"]


def _loss(weight_lb_ft, capacity_l_m, closed_l_m, length_ft, joints, tj_od_in, mu, theta_deg):
    """mu W sin(theta) r by hand from the sheet numbers (fluid inside and out 1025 kg/m3)."""
    w_e = G * (weight_lb_ft * LB / FT - RHO * (closed_l_m - capacity_l_m) * 1e-3)  # N/m
    return mu * w_e * math.sin(math.radians(theta_deg)) * joints * length_ft * FT * tj_od_in * IN / 2


def test_torque_left_after_wall_friction_matches_the_hand_soft_string_value():
    a, b = _ids()
    t_s = 40000.0 * LBF_FT
    res = lsj.tension_screen([(a, 100), (b, 100)], surface_torque_n_m=t_s,
                             wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25},
                             **INPUTS)
    top, low = res["sections"]
    # DP-6.625-04: 48.6 lb/ft, capacity 14.07 l/m, closed-end 23.31 l/m, 31.89 ft, TJ OD 8.5 in.
    loss_a = _loss(48.6, 14.07, 23.31, 31.89, 100, 8.5, 0.25, 3.0)
    assert top["torque_top_n_m"] == pytest.approx(t_s, rel=1e-12)
    assert top["torque_bottom_n_m"] == pytest.approx(t_s - loss_a, rel=1e-9)
    assert low["torque_top_n_m"] == pytest.approx(t_s - loss_a, rel=1e-9)
    # The torque screens of the lower joint type use the torque left at its top.
    assert low["make_up_torque_utilisation"] == pytest.approx(
        (t_s - loss_a) / (58560.0 * LBF_FT), rel=1e-9)
    assert res["torque_at_bottom_n_m"] == pytest.approx(low["torque_bottom_n_m"], rel=1e-12)
    assert res["torque_at_bottom_n_m"] < low["torque_top_n_m"]
    assert res["wall_contact"]["torque_reaches_bottom"] is True


def test_premium_friction_uses_the_premium_tool_joint_diameter():
    a, _ = _ids()
    res = lsj.tension_screen([(a, 100)], condition="premium", surface_torque_n_m=840.0,
                             wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25},
                             **INPUTS)
    loss = _loss(48.6, 14.07, 23.31, 31.89, 100, 8.375, 0.25, 3.0)
    assert res["torque_at_bottom_n_m"] == pytest.approx(840.0 - loss, rel=1e-10)
    assert res["wall_contact"]["torque_reaches_bottom"] is True


@pytest.mark.parametrize("applied", [{}, {"surface_torque_n_m": 0.0}])
def test_no_applied_torque_does_not_reach_bottom(applied):
    a, _ = _ids()
    res = lsj.tension_screen([(a, 100)], **applied, **INPUTS,
                             wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25})
    assert res["torque_at_bottom_n_m"] == 0.0
    assert res["wall_contact"]["torque_reaches_bottom"] is False


def test_one_joint_friction_threshold_discards_only_roundoff():
    a, _ = _ids()
    # mu * w * sin(30 deg) * length * radius, evaluated with sin(30 deg) = 1/2.
    loss = 0.25 * 616.3849005982294 * 0.5 * 9.720072 * 0.10795
    for excess in (0.0, 1e-8):
        res = lsj.tension_screen([(a, 1)], surface_torque_n_m=loss + excess, **INPUTS,
                                 wall_contact={"inclination_deg": 30.0, "friction_factor": 0.25})
        assert res["wall_contact"]["torque_reaches_bottom"] is (excess > 0)
        assert res["torque_at_bottom_n_m"] == pytest.approx(excess, abs=1e-13)


def test_torque_criterion_uses_local_torque_after_friction():
    a, b = _ids()
    res = lsj.tension_screen([(a, 100), (b, 100)], surface_torque_n_m=59000 * LBF_FT,
                             wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25},
                             **INPUTS)
    assert res["sections"][1]["make_up_torque_utilisation"] == pytest.approx(
        (59000 - 624.141289) / 58560, rel=1e-10)
    assert "|local torque|" in res["torque_criterion"]
    assert "the torque at the top of each joint type" in res["torque_criterion"]
    assert "|surface torque|" not in res["torque_criterion"]


def test_mixed_stack_starts_at_zero_surface_pressure_and_depth():
    a, b = _ids()
    res = lsj.tension_screen([(a, 1), (b, 1), (a, 2)], **INPUTS)
    assert res["sections"][0]["depth_top_m"] == 0.0


def test_vertical_string_or_zero_friction_loses_no_torque():
    a, b = _ids()
    t_s = 30000.0 * LBF_FT
    for contact in ({"inclination_deg": 0.0, "friction_factor": 0.3},
                    {"inclination_deg": 5.0, "friction_factor": 0.0}):
        res = lsj.tension_screen([(a, 60), (b, 60)], surface_torque_n_m=t_s,
                                 wall_contact=contact, **INPUTS)
        assert res["torque_at_bottom_n_m"] == pytest.approx(t_s, rel=1e-12)


def test_without_wall_contact_the_torque_is_carried_unchanged_and_named_as_such():
    a, _ = _ids()
    res = lsj.tension_screen([(a, 50)], surface_torque_n_m=1.0e4, **INPUTS)
    assert res["sections"][0]["torque_bottom_n_m"] == pytest.approx(1.0e4)
    assert res["wall_contact"] is None
    assert any("wall friction" in s for s in res["not_established"])


def test_friction_larger_than_the_surface_torque_stops_at_zero_and_is_flagged():
    a, _ = _ids()
    res = lsj.tension_screen([(a, 300)], surface_torque_n_m=100.0,
                             wall_contact={"inclination_deg": 10.0, "friction_factor": 0.3},
                             **INPUTS)
    assert res["torque_at_bottom_n_m"] == 0.0
    assert res["wall_contact"]["torque_reaches_bottom"] is False


def test_counter_torque_loses_size_toward_zero():
    a, _ = _ids()
    t_s = -20000.0 * LBF_FT
    res = lsj.tension_screen([(a, 100)], surface_torque_n_m=t_s,
                             wall_contact={"inclination_deg": 3.0, "friction_factor": 0.25},
                             **INPUTS)
    loss = _loss(48.6, 14.07, 23.31, 31.89, 100, 8.5, 0.25, 3.0)
    assert res["torque_at_bottom_n_m"] == pytest.approx(t_s + loss, rel=1e-9)


@pytest.mark.parametrize("contact", [
    {"inclination_deg": 3.0},
    {"inclination_deg": -1.0, "friction_factor": 0.2},
    {"inclination_deg": 90.0, "friction_factor": 0.2},
    {"inclination_deg": 3.0, "friction_factor": -0.1},
    {"inclination_deg": 3.0, "friction_factor": 0.2, "radius_m": 0.1},
])
def test_wall_contact_inputs_are_refused_when_incomplete_or_out_of_range(contact):
    a, _ = _ids()
    with pytest.raises(ValueError):
        lsj.tension_screen([(a, 10)], wall_contact=contact, **INPUTS)

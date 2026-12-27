"""Inclined axial ledger of the landing-string tension screen (#7294).

Soft string of Johancsik, Friesen and Dawson (1984), JPT 36(6), SPE-11380-PA,
rotating off bottom (wall friction goes to torque only): the effective tension
decreases with downward measured depth s by the axial weight component only,

    dTe/ds = -w cos(theta(s)),   theta(s) = theta_top + b s,

and the hydrostatic pressures act at the true vertical depth
tvd(s) = integral of cos(theta) ds. The comparators are written from the
DP-6.625-04 and DP-6.625-05 sheet numbers by hand (adjusted weight, capacity,
closed-end displacement, built-in length, tube OD and wall) and integrated
with ``scipy.integrate.quad``; the code under test is not used to build them.
Inclination, rates, densities and loads are assumed example inputs.
"""

import math

import pytest
from scipy.integrate import quad

from digitalmodel.riser_database import landing_string_joints as lsj

G = 9.80665
RHO_I, RHO_O = 1200.0, 1025.0
LB, FT, IN = 0.45359237, 0.3048, 0.0254
PAYLOAD = 1.0e6
INPUTS = {"payload_n": PAYLOAD, "overpull_n": 0.0, "inside_fluid_density_kg_m3": RHO_I,
          "outside_fluid_density_kg_m3": RHO_O, "surface_pressure_pa": 0.0,
          "gravity_m_s2": G, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": "assumed example inputs for the test"}
# Sheet numbers: adjusted weight lb/ft, capacity l/m, closed-end displacement l/m, length ft.
SHEETS = {"DP-6.625-04": (48.6, 14.07, 23.31, 31.89), "DP-6.625-05": (49.7, 13.91, 23.35, 32.0)}
TUBE_OD, TUBE_WALL = 6.625 * IN, 0.625 * IN  # both sheets
A_O = math.pi * TUBE_OD**2 / 4
A_I = math.pi * (TUBE_OD - 2 * TUBE_WALL) ** 2 / 4


def _ids():
    return {r["spec_no"]: r["id"] for r in lsj.load_joints()}


def _w(spec):
    wt, cap, ced, _ = SHEETS[spec]
    return G * (wt * LB / FT - RHO_O * ced * 1e-3 + RHO_I * cap * 1e-3)  # N/m in fluid


def _stack(n4, n5):
    ids = _ids()
    return [(ids["DP-6.625-04"], n4), (ids["DP-6.625-05"], n5)]


def _contact(theta_deg, **extra):
    return {"inclination_deg": theta_deg, "friction_factor": 0.25,
            "inclined_axial_ledger": True, **extra}


def _hand(n4, n5, theta_deg, build_deg_per_30m=0.0):
    """Effective tension and TVD at the top of each joint type, by quad."""
    th0, b = math.radians(theta_deg), math.radians(build_deg_per_30m) / 30.0
    l4, l5 = n4 * SHEETS["DP-6.625-04"][3] * FT, n5 * SHEETS["DP-6.625-05"][3] * FT

    def cos_int(s0, s1):
        return quad(lambda s: math.cos(th0 + b * s), s0, s1, epsabs=0.0, epsrel=1e-13)[0]

    te2 = PAYLOAD + _w("DP-6.625-05") * cos_int(l4, l4 + l5)
    te1 = te2 + _w("DP-6.625-04") * cos_int(0.0, l4)
    return te1, te2, cos_int(0.0, l4), l4


def test_constant_inclination_hook_load_is_cos_theta_of_the_vertical_weight():
    vertical = lsj.tension_screen(_stack(100, 50), **INPUTS)
    inclined = lsj.tension_screen(_stack(100, 50), wall_contact=_contact(35.0), **INPUTS)
    ratio = (inclined["hook_load_n"] - PAYLOAD) / (vertical["hook_load_n"] - PAYLOAD)
    assert ratio == pytest.approx(math.cos(math.radians(35.0)), rel=1e-12)
    te1, te2, tvd2, _ = _hand(100, 50, 35.0)
    assert inclined["hook_load_n"] == pytest.approx(te1, rel=1e-12)
    s1, s2 = inclined["sections"]
    assert s2["effective_tension_top_n"] == pytest.approx(te2, rel=1e-12)
    # Wall tension at the top of the second joint type: pressures at TVD, not MD.
    tw2 = te2 - RHO_O * G * tvd2 * A_O + RHO_I * G * tvd2 * A_I
    assert s2["tube_wall_tension_top_n"] == pytest.approx(tw2, rel=1e-12)
    assert s2["true_vertical_depth_top_m"] == pytest.approx(tvd2, rel=1e-12)
    assert s2["depth_top_m"] == pytest.approx(100 * 31.89 * FT, rel=1e-12)
    assert inclined["axial_ledger"] == "inclined"
    # Measured depth increases downward, so tension decreases by 524.693 N/m.
    slope = (s2["effective_tension_top_n"] - s1["effective_tension_top_n"]) / s1["depth_bottom_m"]
    assert slope == pytest.approx(-_w("DP-6.625-04") * math.cos(math.radians(35.0)))
    assert "dTe/ds = -W cos(theta)" in inclined["wall_contact"]["method"]
    assert vertical["axial_ledger"] == "vertical"


def test_build_hook_load_matches_quad_of_cos_theta():
    contact = _contact(10.0, build_rate_deg_per_30m=0.5)
    res = lsj.tension_screen(_stack(120, 60), wall_contact=contact, **INPUTS)
    te1, te2, tvd2, _ = _hand(120, 60, 10.0, 0.5)
    assert res["hook_load_n"] == pytest.approx(te1, rel=1e-12)
    assert res["sections"][1]["effective_tension_top_n"] == pytest.approx(te2, rel=1e-12)
    assert res["sections"][1]["true_vertical_depth_top_m"] == pytest.approx(tvd2, rel=1e-12)


def test_constant_inclination_stretch_by_hand():
    res = lsj.tension_screen(_stack(100, 0 + 1), wall_contact=_contact(35.0), **INPUTS)
    c = math.cos(math.radians(35.0))
    l4, l5 = 100 * 31.89 * FT, 32.0 * FT
    te_mid = PAYLOAD + _w("DP-6.625-05") * l5 * c
    te_top = te_mid + _w("DP-6.625-04") * l4 * c

    def tw(te, s):
        return te - RHO_O * G * s * c * A_O + RHO_I * G * s * c * A_I

    ea = 2.07e11 * (A_O - A_I)
    stretch = ((tw(te_top, 0.0) + tw(te_mid, l4)) / 2 * l4
               + (tw(te_mid, l4) + tw(PAYLOAD, l4 + l5)) / 2 * l5) / ea
    assert res["axial_stretch_upper_bound_m"] == pytest.approx(stretch, rel=1e-12)


def test_zero_inclination_inclined_ledger_equals_vertical_ledger():
    vertical = lsj.tension_screen(_stack(80, 40), surface_torque_n_m=2.0e4, **INPUTS)
    flat = lsj.tension_screen(_stack(80, 40), surface_torque_n_m=2.0e4,
                              wall_contact=_contact(0.0), **INPUTS)
    assert flat["hook_load_n"] == pytest.approx(vertical["hook_load_n"], rel=1e-14)
    assert flat["axial_stretch_upper_bound_m"] == pytest.approx(
        vertical["axial_stretch_upper_bound_m"], rel=1e-12)
    for a, b in zip(flat["sections"], vertical["sections"]):
        for key in ("effective_tension_top_n", "tube_wall_tension_top_n", "von_mises_top_pa"):
            assert a[key] == pytest.approx(b[key], rel=1e-12)


def test_default_ledger_stays_vertical_with_wall_contact():
    vertical = lsj.tension_screen(_stack(100, 50), **INPUTS)
    leaning = lsj.tension_screen(_stack(100, 50), wall_contact={
        "inclination_deg": 35.0, "friction_factor": 0.25}, **INPUTS)
    assert leaning["hook_load_n"] == vertical["hook_load_n"]
    assert leaning["axial_ledger"] == "vertical"
    first, last = leaning["sections"]
    c = math.cos(math.radians(35.0))
    assert first["true_vertical_depth_bottom_m"] == pytest.approx(100 * 31.89 * FT * c)
    assert last["true_vertical_depth_top_m"] == first["true_vertical_depth_bottom_m"]
    assert last["true_vertical_depth_bottom_m"] == pytest.approx(1459.6872 * c)
    assert last["tube_wall_tension_top_n"] == vertical["sections"][-1]["tube_wall_tension_top_n"]
    assert any("axial ledger" in s and "vertical" in s for s in leaning["not_established"])


def test_inclined_ledger_lowers_the_tension_that_sets_the_torque_loss_in_a_turn():
    turn = {"turn_rate_deg_per_30m": 1.0}
    vertical = lsj.tension_screen(_stack(100, 50), surface_torque_n_m=2.0e5, wall_contact={
        "inclination_deg": 35.0, "friction_factor": 0.25, **turn}, **INPUTS)
    inclined = lsj.tension_screen(_stack(100, 50), surface_torque_n_m=2.0e5,
                                  wall_contact=_contact(35.0, **turn), **INPUTS)
    # Lower tension, smaller T a term, less torque lost: more torque left at the bottom.
    assert 0.0 < vertical["torque_at_bottom_n_m"] < inclined["torque_at_bottom_n_m"] < 2.0e5


@pytest.mark.parametrize("bad", [1, "yes", None, 0.0])
def test_flag_must_be_boolean(bad):
    with pytest.raises(ValueError, match="inclined_axial_ledger"):
        lsj.tension_screen(_stack(10, 10), wall_contact=_contact(20.0) | {
            "inclined_axial_ledger": bad}, **INPUTS)


def test_build_stretch_matches_quad_of_the_wall_tension():
    th0, b = math.radians(10.0), math.radians(0.5) / 30.0
    res = lsj.tension_screen(_stack(120, 60), wall_contact=_contact(
        10.0, build_rate_deg_per_30m=0.5), **INPUTS)
    l4, l5 = 120 * 31.89 * FT, 60 * 32.0 * FT

    def tvd(s):
        return (math.sin(th0 + b * s) - math.sin(th0)) / b

    def te(s):
        if s >= l4:
            return PAYLOAD + _w("DP-6.625-05") * (tvd(l4 + l5) - tvd(s))
        return te(l4) + _w("DP-6.625-04") * (tvd(l4) - tvd(s))

    def tw(s):
        return te(s) - RHO_O * G * tvd(s) * A_O + RHO_I * G * tvd(s) * A_I

    total = sum(quad(tw, s0, s1, epsabs=0.0, epsrel=1e-13)[0]
                for s0, s1 in ((0.0, l4), (l4, l4 + l5)))
    expected = total / (2.07e11 * (A_O - A_I))
    assert res["axial_stretch_upper_bound_m"] == pytest.approx(expected, rel=1e-10)


@pytest.mark.parametrize("build", [-1.4603321912258329e-16, 0.0, 1.4603321912258329e-16])
def test_roundoff_in_build_preserves_tension_and_turn_loss(build):
    # Round trip through acos(cos(55 deg)) can leave this residual build.
    inputs = INPUTS | {"payload_n": 5.9e6}
    contact = _contact(55.0, build_rate_deg_per_30m=build)
    straight = lsj.tension_screen(_stack(100, 50), **inputs, surface_torque_n_m=30000,
                                  wall_contact=contact)
    assert straight["sections"][-1]["true_vertical_depth_bottom_m"] == pytest.approx(837.242182)
    assert straight["hook_load_n"] == pytest.approx(6440131.149)
    assert straight["governing"]["utilisation"] == pytest.approx(1.018228)
    # Integrating the sheet weights with a 0.5 deg/30 m turn costs 60969 N m.
    contact["turn_rate_deg_per_30m"] = 0.5
    running = lsj.tension_screen(_stack(100, 50), **inputs, surface_torque_n_m=1e5,
                                 wall_contact=contact)
    assert 1e5 - running["torque_at_bottom_n_m"] == pytest.approx(60969.01337, abs=0.001)
    turn = lsj.tension_screen(_stack(100, 50), **inputs, surface_torque_n_m=60000,
                              wall_contact=contact)
    assert turn["torque_at_bottom_n_m"] == 0.0
    assert turn["wall_contact"]["torque_reaches_bottom"] is False

"""Inclined axial ledger and drag in the landing-string tension screen (#7294).

Soft-string element of Johancsik, Friesen and Dawson (1984), JPT 36(6),
SPE-11380-PA: the tension change over an element is W cos(theta) plus or
minus mu N, with the friction term added when the string is picked up, taken
away when it is slacked off, and absent when it rotates off bottom (the
friction then acts as torque). The normal force per metre is the expression
already used for the torque loss:

    N = sqrt((a T sin(theta))**2 + (w sin(theta) - b T)**2),
    theta(z) = theta_top + b z.

Comparators are written from the DP-6.625-04 sheet numbers by hand (adjusted
weight, capacity, closed-end displacement, built-in length, tool-joint OD):
closed forms on a straight path, and ``scipy.integrate.solve_ivp`` on a build.
The code under test is not used to build them. Rates, friction factor,
inclination and loads are assumed example inputs.
"""

import math

import pytest
from scipy.integrate import solve_ivp

from digitalmodel.riser_database import landing_string_joints as lsj

G = 9.80665
RHO = 1025.0
LB, FT, IN = 0.45359237, 0.3048, 0.0254
LBF_FT = 4.4482216152605 * 0.3048  # N m per lbf-ft
PAYLOAD = 1.0e6
INPUTS = {"payload_n": PAYLOAD, "overpull_n": 0.0, "inside_fluid_density_kg_m3": RHO,
          "outside_fluid_density_kg_m3": RHO, "surface_pressure_pa": 0.0,
          "gravity_m_s2": G, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": "assumed example inputs for the test"}
# DP-6.625-04: 48.6 lb/ft, capacity 14.07 l/m, closed-end 23.31 l/m, 31.89 ft, TJ OD 8.5 in.
W = G * (48.6 * LB / FT - RHO * (23.31 - 14.07) * 1e-3)  # N/m, buoyed
JOINT_M = 31.89 * FT
R_TJ = 8.5 * IN / 2


def _row_id():
    return {r["spec_no"]: r["id"] for r in lsj.load_joints()}["DP-6.625-04"]


def _screen(contact, joints=100, torque_lbf_ft=0.0):
    return lsj.tension_screen([(_row_id(), joints)], surface_torque_n_m=torque_lbf_ft * LBF_FT,
                              wall_contact=contact, **INPUTS)


@pytest.mark.parametrize("axial, factor", [
    ("rotating", lambda th, mu: math.cos(th)),
    ("pick_up", lambda th, mu: math.cos(th) + mu * math.sin(th)),
    ("slack_off", lambda th, mu: math.cos(th) - mu * math.sin(th)),
])
def test_straight_inclined_path_gives_the_closed_form_tension(axial, factor):
    theta, mu, joints = math.radians(30.0), 0.25, 100
    length = joints * JOINT_M
    res = _screen({"inclination_deg": 30.0, "friction_factor": mu, "axial": axial})
    te_top = PAYLOAD + W * length * factor(theta, mu)
    sec = res["sections"][0]
    assert sec["effective_tension_top_n"] == pytest.approx(te_top, rel=1e-10)
    # Equal fluids inside and outside, no surface pressure: the wall tension
    # at the top (depth 0) is the effective tension, and so is the hook load.
    assert sec["tube_wall_tension_top_n"] == pytest.approx(te_top, rel=1e-10)
    assert res["hook_load_n"] == pytest.approx(te_top, rel=1e-10)
    assert res["true_vertical_depth_m"] == pytest.approx(length * math.cos(theta), rel=1e-12)
    assert res["wall_contact"]["axial"] == axial


def test_vertical_default_is_unchanged_by_the_new_key():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25}
    vertical = _screen(base)
    explicit = _screen({**base, "axial": "vertical"})
    length = 100 * JOINT_M
    assert vertical["hook_load_n"] == pytest.approx(PAYLOAD + W * length, rel=1e-10)
    assert explicit["hook_load_n"] == vertical["hook_load_n"]
    assert vertical["true_vertical_depth_m"] == pytest.approx(length, rel=1e-12)


def test_rotating_torque_loss_on_a_straight_path_is_unchanged():
    contact = {"inclination_deg": 30.0, "friction_factor": 0.25}
    rotating = _screen({**contact, "axial": "rotating"}, torque_lbf_ft=40000.0)
    vertical = _screen(contact, torque_lbf_ft=40000.0)
    # N = |w| sin(theta) does not depend on T on a straight path.
    assert rotating["torque_at_bottom_n_m"] == pytest.approx(
        vertical["torque_at_bottom_n_m"], rel=1e-10)


def _ivp(joints, mu, theta_top_deg, build_deg_per_30m, drag_sign, turn_deg_per_30m=0.0):
    length = joints * JOINT_M
    a = math.radians(turn_deg_per_30m) / 30.0
    b = math.radians(build_deg_per_30m) / 30.0
    th0 = math.radians(theta_top_deg)

    def n(z, t):
        s = math.sin(th0 + b * z)
        return math.hypot(a * t * s, W * s - b * t)

    def rhs(z, y):  # integrate from the bottom (z = length) up to z = 0
        t = y[0]
        return [-(W * math.cos(th0 + b * z) + drag_sign * mu * n(z, t)), -n(z, t)]

    sol = solve_ivp(rhs, (length, 0.0), [PAYLOAD, 0.0], method="DOP853",
                    rtol=1e-12, atol=1e-6)
    return sol.y[0, -1], mu * R_TJ * sol.y[1, -1]


@pytest.mark.parametrize("axial, sign", [("pick_up", 1.0), ("slack_off", -1.0)])
@pytest.mark.parametrize("build", [0.25, -0.25])
def test_build_or_drop_drag_matches_an_ode_integration(axial, sign, build):
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25,
               "build_rate_deg_per_30m": build, "turn_rate_deg_per_30m": 1.0, "axial": axial}
    res = _screen(contact)
    te_top, _ = _ivp(100, 0.25, 40.0, build, sign, 1.0)
    assert res["sections"][0]["effective_tension_top_n"] == pytest.approx(te_top, rel=1e-8)


def test_rotating_build_torque_loss_uses_the_inclined_tension():
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25,
               "build_rate_deg_per_30m": 0.25, "axial": "rotating"}
    t_s = 40000.0 * LBF_FT
    res = _screen(contact, torque_lbf_ft=40000.0)
    te_top, loss = _ivp(100, 0.25, 40.0, 0.25, 0.0)
    assert res["sections"][0]["effective_tension_top_n"] == pytest.approx(te_top, rel=1e-8)
    assert t_s - res["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-6)


def test_pick_up_and_slack_off_bracket_rotating():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25, "build_rate_deg_per_30m": 0.25}
    hooks = {m: _screen({**base, "axial": m})["hook_load_n"]
             for m in ("pick_up", "rotating", "slack_off")}
    assert hooks["slack_off"] < hooks["rotating"] < hooks["pick_up"]


def test_hydrostatic_terms_use_true_vertical_depth():
    # Light bore fluid: Tw = Te - rho_o g TVD A_o + rho_i g TVD A_i at each top.
    inputs = {**INPUTS, "inside_fluid_density_kg_m3": 800.0}
    rid = _row_id()
    contact = {"inclination_deg": 30.0, "friction_factor": 0.0, "axial": "rotating"}
    res = lsj.tension_screen([(rid, 50), (rid, 50)], wall_contact=contact, **inputs)
    od, wall = 6.625 * IN, 0.625 * IN  # DP-6.625-04 New column tube
    a_o, a_i = math.pi * od**2 / 4, math.pi * (od - 2 * wall) ** 2 / 4
    lower = res["sections"][1]
    tvd = lower["depth_top_m"] * math.cos(math.radians(30.0))
    assert lower["true_vertical_depth_top_m"] == pytest.approx(tvd, rel=1e-12)
    assert lower["tube_wall_tension_top_n"] == pytest.approx(
        lower["effective_tension_top_n"] - RHO * G * tvd * a_o + 800.0 * G * tvd * a_i,
        rel=1e-12)


def test_bad_axial_inputs_are_refused():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25}
    with pytest.raises(ValueError, match="axial"):
        _screen({**base, "axial": "tripping"})
    with pytest.raises(ValueError, match="rotat"):
        _screen({**base, "axial": "pick_up"}, torque_lbf_ft=40000.0)


def test_slack_off_governs_below_the_section_top():
    # 80 deg, mu 0.3: mu sin(theta) > cos(theta), so slacking off the tension
    # falls going up and the bottom of the section carries more than the top.
    res = _screen({"inclination_deg": 80.0, "friction_factor": 0.3, "axial": "slack_off"})
    sec = res["sections"][0]
    # Bottom: Te = payload; Tw = Te - rho g TVD (A_o - A_i), tube steel area
    # from the DP-6.625-04 New column (6.625 in OD, 0.625 in wall).
    od, wall = 6.625 * IN, 0.625 * IN
    a_s = math.pi * (od**2 - (od - 2 * wall) ** 2) / 4
    tvd = 100 * JOINT_M * math.cos(math.radians(80.0))
    tw_bottom = PAYLOAD - RHO * G * tvd * a_s
    assert sec["tube_wall_tension_top_n"] < tw_bottom
    assert sec["tube_wall_tension_max_n"] == pytest.approx(tw_bottom, rel=1e-12)
    assert sec["governing_depth_m"] == pytest.approx(sec["depth_bottom_m"], rel=1e-12)
    tube_yield = sec["tube_tensile_yield_n"]
    assert sec["tube_utilisation"] == pytest.approx(tw_bottom / (0.9 * tube_yield), rel=1e-12)


def test_slip_load_does_not_depend_on_overpull_with_drag():
    rid = _row_id()
    contact = {"inclination_deg": 40.0, "friction_factor": 0.25, "turn_rate_deg_per_30m": 1.0,
               "axial": "slack_off"}
    slips = {"slip_length_m": 0.4064, "taper_angle_deg": 9.4623, "friction_coefficient": 0.08}
    loads = []
    for overpull in (0.0, 2.0e5):
        inputs = {**INPUTS, "overpull_n": overpull}
        res = lsj.tension_screen([(rid, 100)], wall_contact=contact, slips=slips, **inputs)
        loads.append(res["slips"]["slip_load_n"])
    te_top, _ = _ivp(100, 0.25, 40.0, 0.0, -1.0, 1.0)
    assert loads[0] == pytest.approx(te_top, rel=1e-8)
    assert loads[1] == pytest.approx(loads[0], rel=1e-10)


@pytest.mark.parametrize("build", [0.0, 0.25])
def test_inclined_axial_ledger_flag_is_the_rotating_mode(build):
    # wall_contact["inclined_axial_ledger"] = True (no drag) and axial="rotating"
    # are the same soft-string ledger: identical results, and both agree with
    # the ODE integration above.
    base = {"inclination_deg": 40.0, "friction_factor": 0.25, "build_rate_deg_per_30m": build}
    flag = _screen({**base, "inclined_axial_ledger": True}, torque_lbf_ft=40000.0)
    mode = _screen({**base, "axial": "rotating"}, torque_lbf_ft=40000.0)
    both = _screen({**base, "axial": "rotating", "inclined_axial_ledger": True},
                   torque_lbf_ft=40000.0)
    for res in (flag, both):
        assert res["hook_load_n"] == mode["hook_load_n"]
        assert res["torque_at_bottom_n_m"] == mode["torque_at_bottom_n_m"]
        assert res["axial_ledger"] == "inclined"
        assert res["wall_contact"]["axial"] == "rotating"
    te_top, loss = _ivp(100, 0.25, 40.0, build, 0.0)
    assert flag["hook_load_n"] == pytest.approx(te_top, rel=1e-8)
    assert 40000.0 * LBF_FT - flag["torque_at_bottom_n_m"] == pytest.approx(loss, rel=1e-6)
    off = _screen({**base, "inclined_axial_ledger": False})
    assert off["axial_ledger"] == "vertical"
    assert off["hook_load_n"] == _screen(base)["hook_load_n"]


@pytest.mark.parametrize("flag, axial", [(True, "vertical"), (False, "rotating"),
                                         (False, "pick_up")])
def test_contradicting_ledger_keys_are_refused(flag, axial):
    contact = {"inclination_deg": 30.0, "friction_factor": 0.25, "axial": axial,
               "inclined_axial_ledger": flag}
    with pytest.raises(ValueError, match="contradicts"):
        _screen(contact)


def test_flag_with_drag_mode_agrees():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25, "axial": "pick_up"}
    assert (_screen({**base, "inclined_axial_ledger": True})["hook_load_n"]
            == _screen(base)["hook_load_n"])

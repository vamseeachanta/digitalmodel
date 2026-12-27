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

import datetime
import math

import numpy as np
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


@pytest.mark.parametrize("trip, factor", [
    ("pick_up", lambda th, mu: math.cos(th) + mu * math.sin(th)),
    ("slack_off", lambda th, mu: math.cos(th) - mu * math.sin(th)),
])
def test_straight_inclined_path_gives_the_closed_form_tension(trip, factor):
    theta, mu, joints = math.radians(30.0), 0.25, 100
    length = joints * JOINT_M
    res = _screen({"inclination_deg": 30.0, "friction_factor": mu,
                   "inclined_axial_ledger": True, "trip": trip})
    te_top = PAYLOAD + W * length * factor(theta, mu)
    sec = res["sections"][0]
    assert sec["effective_tension_top_n"] == pytest.approx(te_top, rel=1e-10)
    # Equal fluids inside and outside, no surface pressure: the wall tension
    # at the top (depth 0) is the effective tension, and so is the hook load.
    assert sec["tube_wall_tension_top_n"] == pytest.approx(te_top, rel=1e-10)
    assert res["hook_load_n"] == pytest.approx(te_top, rel=1e-10)
    assert res["trip"] == trip
    assert trip in res["wall_contact"]["method"]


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
               "build_rate_deg_per_30m": build, "turn_rate_deg_per_30m": 1.0,
               "inclined_axial_ledger": True, "trip": axial}
    res = _screen(contact)
    te_top, _ = _ivp(100, 0.25, 40.0, build, sign, 1.0)
    assert res["sections"][0]["effective_tension_top_n"] == pytest.approx(te_top, rel=1e-8)


def test_pick_up_and_slack_off_bracket_rotating():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25, "build_rate_deg_per_30m": 0.25,
            "inclined_axial_ledger": True}
    hooks = {m: _screen({**base, "trip": m})["hook_load_n"] for m in ("pick_up", "slack_off")}
    hooks["rotating"] = _screen(base)["hook_load_n"]
    assert hooks["slack_off"] < hooks["rotating"] < hooks["pick_up"]


def test_bad_trip_inputs_are_refused():
    base = {"inclination_deg": 30.0, "friction_factor": 0.25, "inclined_axial_ledger": True}
    with pytest.raises(ValueError, match="trip must be one of"):
        _screen({**base, "trip": "tripping"})
    with pytest.raises(ValueError, match="rotating"):
        _screen({**base, "trip": "pick_up"}, torque_lbf_ft=40000.0)
    with pytest.raises(ValueError, match="inclined_axial_ledger"):
        _screen({"inclination_deg": 30.0, "friction_factor": 0.25, "trip": "pick_up"})


def test_slack_off_governs_below_the_section_top():
    # 80 deg, mu 0.3: mu sin(theta) > cos(theta), so slacking off the tension
    # falls going up and the bottom of the section carries more than the top.
    res = _screen({"inclination_deg": 80.0, "friction_factor": 0.3,
                   "inclined_axial_ledger": True, "trip": "slack_off"})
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
               "inclined_axial_ledger": True, "trip": "slack_off"}
    slips = {"slip_length_m": 0.4064, "taper_angle_deg": 9.4623, "friction_coefficient": 0.08}
    loads = []
    for overpull in (0.0, 2.0e5):
        inputs = {**INPUTS, "overpull_n": overpull}
        res = lsj.tension_screen([(rid, 100)], wall_contact=contact, slips=slips, **inputs)
        loads.append(res["slips"]["slip_load_n"])
    te_top, _ = _ivp(100, 0.25, 40.0, 0.0, -1.0, 1.0)
    assert loads[0] == pytest.approx(te_top, rel=1e-8)
    assert loads[1] == pytest.approx(loads[0], rel=1e-10)


# Assumed simultaneous speeds at the New DP-6.625-04 tool joint. The free
# Odfjell Technology sheet dated 2018-11-05, p. 1, Connection and Operational
# data gives OD 8.5 in and the W and length inputs above. A 3:4:5 speed
# triangle splits the one friction force into 0.6 axial and 0.8 circumferential.
MOTION = {"inclination_deg": 30.0, "friction_factor": 0.25, "inclined_axial_ledger": True,
          "trip": "pick_up", "trip_speed_m_s": 0.3, "rotation_rpm": 60 * 0.4 / (2 * math.pi * R_TJ)}


@pytest.mark.parametrize("trip, hook", [("pick_up", 1563797.07842), ("slack_off", 1473927.49421)])
@pytest.mark.parametrize("direction", [1, -1])
def test_rotation_while_tripping_conserves_the_friction_force(trip, hook, direction):
    # 616.384901 N/m x 972.0072 m x sin(30 deg) x 0.25 = 74891.320 N.
    # Hook = 1518862.286 +/- 44934.792 N. Loss = 59913.056 N x 0.10795 m.
    result = _screen(MOTION | {"trip": trip}, torque_lbf_ft=direction * 40000 / LBF_FT)
    assert result["hook_load_n"] == pytest.approx(hook, abs=1e-5)
    assert result["torque_at_bottom_n_m"] == pytest.approx(direction * 33532.38559, abs=1e-5)
    assert result["wall_contact"]["torque_reaches_bottom"] is True
    method = result["wall_contact"]["method"]
    assert "assumed" in method and "OpenStax" in method and trip in method
    sec = result["sections"][0]
    assert sec["make_up_torque_utilisation"] == pytest.approx(40000 / (65500 * LBF_FT))


def test_split_against_published_kinetic_friction_example():
    # OpenStax University Physics Vol. 1, §6.2, 100 kg crate after the
    # coefficient table (m58304, rev 12ebc76). Scale the straight path to
    # the published 980 N normal load. Published friction is 290 N (2 s.f.).
    theta = math.asin(980 / (W * JOINT_M))
    contact = MOTION | {"inclination_deg": math.degrees(theta), "friction_factor": 0.30}
    result = _screen(contact, joints=1, torque_lbf_ft=100)
    drag = result["hook_load_n"] - PAYLOAD - W * JOINT_M * math.cos(theta)
    tangential = (100 * LBF_FT - result["torque_at_bottom_n_m"]) / R_TJ
    assert drag == pytest.approx(176.4)
    assert tangential == pytest.approx(235.2)
    assert round(math.hypot(drag, tangential), -1) == 290


@pytest.mark.parametrize("key", ["trip_speed_m_s", "rotation_rpm"])
@pytest.mark.parametrize("bad", [None, True, False, "1", float("nan"), float("inf"), 0, -1, 10**400])
def test_combined_motion_refuses_invalid_speed(key, bad):
    with pytest.raises(ValueError, match=key):
        _screen(MOTION | {key: bad}, torque_lbf_ft=40000)


@pytest.mark.parametrize("key", ["trip_speed_m_s", "rotation_rpm", "trip", "inclined_axial_ledger"])
def test_combined_motion_needs_both_speeds_and_inclined_trip(key):
    with pytest.raises(ValueError, match=key):
        _screen({k: v for k, v in MOTION.items() if k != key}, torque_lbf_ft=40000)


def test_insufficient_torque_cannot_report_reduced_drag_or_rotation():
    loss = W * (100 * JOINT_M) * 0.5 * 0.25 * 0.8 * R_TJ
    for torque in (0.0, loss - 1, loss, -loss):
        with pytest.raises(ValueError, match="surface_torque_n_m"):
            _screen(MOTION, torque_lbf_ft=torque / LBF_FT)
    assert _screen(MOTION, torque_lbf_ft=(loss + 1) / LBF_FT)["torque_at_bottom_n_m"] == pytest.approx(1)


@pytest.mark.parametrize("sign, trip", [(1, "pick_up"), (-1, "slack_off")])
def test_curved_combined_motion_uses_one_tension_for_both_components(sign, trip):
    contact = MOTION | {"trip": trip, "build_rate_deg_per_30m": 0.5, "turn_rate_deg_per_30m": 1.0}
    result = _screen(contact, torque_lbf_ft=40000)
    # Independent DOP853 solution with effective axial mu = 0.15. Convert
    # the integrated normal load to torque with circumferential mu = 0.20.
    hook, loss = _ivp(100, 0.15, 30, 0.5, sign, 1.0)
    assert result["hook_load_n"] == pytest.approx(hook, rel=1e-9)
    assert result["torque_at_bottom_n_m"] == pytest.approx(40000 * LBF_FT - loss * 4 / 3, rel=1e-9)


@pytest.mark.parametrize("condition, diameters", [("new", (8.5, 8.25)), ("premium", (8.375, 8.125))])
def test_motion_split_follows_each_tool_joint_radius(condition, diameters):
    # DP-6.625-04 (2018-11-05) and -05 (2015-01-12), p. 1, Connection and
    # Operational data.
    rows = {r["spec_no"]: r["id"] for r in lsj.load_joints()}
    stack = [(rows["DP-6.625-04"], 10), (rows["DP-6.625-05"], 20)]
    result = lsj.tension_screen(stack, condition=condition, surface_torque_n_m=40000,
                                wall_contact=MOTION, **INPUTS)
    assert result["sections"][0]["depth_top_m"] == 0.0
    hook, torque = PAYLOAD, 40000
    w5 = G * (49.7 * LB / FT - RHO * (23.35 - 13.91) * 1e-3)
    for section, od, weight in zip(result["sections"], diameters, (10 * JOINT_M * W, 20 * 32 * FT * w5)):
        angle = math.atan((0.4 * od / 8.5) / 0.3)
        hook += weight * (math.sqrt(3) / 2 + 0.125 * math.cos(angle))
        assert section["torque_top_n_m"] == pytest.approx(torque)
        torque -= weight * 0.125 * math.sin(angle) * od * IN / 2
        assert section["torque_bottom_n_m"] == pytest.approx(torque)
    assert result["hook_load_n"] == pytest.approx(hook, rel=1e-10)
    limit = 58560 if condition == "new" else 58300
    assert result["governing_torque"]["utilisation"] == pytest.approx(
        result["sections"][1]["torque_top_n_m"] / (limit * LBF_FT))


def test_slack_off_bottom_stress_can_exceed_limit_even_when_top_is_below_it():
    contact = MOTION | {"inclination_deg": 87, "friction_factor": 0.35, "trip": "slack_off"}
    result = lsj.tension_screen([(_row_id(), 100)], wall_contact=contact, surface_torque_n_m=30000,
                                **(INPUTS | {"payload_n": 6.4e6}))
    section = result["sections"][0]
    # Equal hydrostatic pressures cancel in the principal differences.
    # Hand check sqrt(Te^2 + 3 (Q b A/J)^2) / (0.9 x 1590400 lbf).
    # Te = 6305711.08 / 6400000 N, Q = 30000 / 11915.50 N m (top / bottom).
    top = section["von_mises_top_pa"] / (0.9 * section["tube_yield_stress_pa"])
    assert top == pytest.approx(0.997258575, abs=1e-8)
    assert section["combined_utilisation"] == pytest.approx(1.006255331, abs=1e-8)
    assert result["governing"]["utilisation"] > 1


def test_combined_motion_refuses_compression_on_slack_off():
    contact = MOTION | {"inclination_deg": 87, "trip": "slack_off"}
    with pytest.raises(ValueError, match="tension"):
        lsj.tension_screen([(_row_id(), 100)], wall_contact=contact, surface_torque_n_m=40000,
                           **(INPUTS | {"payload_n": 1000}))


def test_pure_trip_has_no_torque_to_transmit():
    result = _screen({"inclination_deg": 30, "friction_factor": 0.25,
                      "inclined_axial_ledger": True, "trip": "pick_up"})
    assert result["wall_contact"]["torque_reaches_bottom"] is False


def test_combined_motion_keeps_the_slip_ledger_free_of_overpull():
    contact = MOTION | {"turn_rate_deg_per_30m": 1.0}
    slips = {"slip_length_m": 0.4064, "taper_angle_deg": 9.4623, "friction_coefficient": 0.08}
    result = lsj.tension_screen([(_row_id(), 100)], wall_contact=contact, slips=slips,
                                surface_torque_n_m=40000, **(INPUTS | {"overpull_n": 2e5}))
    hook, _ = _ivp(100, 0.15, 30, 0, 1, 1.0)
    assert result["slips"]["slip_load_n"] == pytest.approx(hook, rel=1e-9)


def test_tiny_build_preserves_pressure_depth_during_combined_motion():
    result = _screen(MOTION | {"build_rate_deg_per_30m": 1e-18}, torque_lbf_ft=40000)
    assert result["sections"][0]["true_vertical_depth_bottom_m"] == pytest.approx(
        100 * JOINT_M * math.sqrt(3) / 2)


def test_combined_utilisation_sets_depth_when_wall_tension_peaks_at_top():
    result = _screen({"inclination_deg": 75, "friction_factor": 0.28,
                      "inclined_axial_ledger": True, "trip": "slack_off"})
    sec = result["sections"][0]
    assert sec["tube_wall_tension_max_n"] == sec["tube_wall_tension_top_n"]
    # Equal heads cancel in von Mises, leaving payload divided by tube area.
    area = math.pi / 4 * (6.625**2 - 5.375**2) * IN**2
    assert sec["von_mises_max_pa"] == pytest.approx(PAYLOAD / area)
    assert result["governing"]["utilisation"] == pytest.approx(0.157060, abs=1e-6)
    assert sec["governing_depth_m"] == pytest.approx(100 * JOINT_M)


@pytest.mark.parametrize("build", [0.0, 0.25])
def test_pure_trip_reports_only_the_upward_drag_integration(build):
    res = _screen({"inclination_deg": 40, "friction_factor": 0.25,
                   "build_rate_deg_per_30m": build, "turn_rate_deg_per_30m": 1,
                   "inclined_axial_ledger": True, "trip": "pick_up"})
    method = res["wall_contact"]["method"]
    assert "upward" in method and "W cos(theta) + mu N" in method
    assert "4th-order Runge-Kutta" in method
    assert all(term not in method for term in ("torque loss", "Gauss-Legendre", "midpoint"))


# After-merge read of #8668: on a build the term b T reduces the normal load,
# so taking the overpull off can raise the torque demand. Independent DOP853
# (axial mu 0.15, circumferential mu 0.20, r 0.10795 m, 0.25 deg/30 m build):
# bottom 1.2e6 N needs 2793.962 N m; bottom 1.0e6 N needs 3397.982 N m.
SLIPS = {"slip_length_m": 0.4064, "taper_angle_deg": 9.4623, "friction_coefficient": 0.08}
BUILD_MOTION = MOTION | {"build_rate_deg_per_30m": 0.25}


def _slip_screen(torque, slips=SLIPS):
    return lsj.tension_screen([(_row_id(), 100)], wall_contact=BUILD_MOTION,
                              surface_torque_n_m=torque, slips=slips,
                              **(INPUTS | {"overpull_n": 200000}))


def test_slip_ledger_without_overpull_needs_its_own_torque_reserve():
    # The ledger with overpull alone has 206.038 N m left at 3000 N m.
    assert 3000 - _slip_screen(3000, None)["torque_at_bottom_n_m"] == pytest.approx(
        2793.962109, abs=1e-5)
    for torque in (3000, -3000, 3397.98):
        with pytest.raises(ValueError, match="slip ledger without overpull"):
            _slip_screen(torque)
    ok = _slip_screen(3398.0)
    assert ok["torque_at_bottom_n_m"] == pytest.approx(3398.0 - 2793.962109, abs=1e-5)
    assert ok["slips"]["slip_load_n"] == pytest.approx(1519603.756725, rel=1e-9)


BAD_SCALARS = [True, False, np.bool_(True), np.ma.masked, float("nan"), float("inf"), None,
               np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
               np.datetime64("2026-01-01"), datetime.datetime(2026, 1, 1), 1j,
               np.complex128(1), "1", "1,0", ""]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("where, key", [
    ("inputs", "payload_n"), ("inputs", "overpull_n"), ("inputs", "gravity_m_s2"),
    ("inputs", "allowable_ratio"), ("inputs", "surface_torque_n_m"),
    ("slips", "slip_length_m"), ("slips", "friction_coefficient"),
    ("contact", "inclination_deg"), ("contact", "build_rate_deg_per_30m"),
    ("contact", "turn_rate_deg_per_30m"), ("contact", "trip_speed_m_s"),
    ("contact", "rotation_rpm")])
def test_every_numeric_input_refuses_non_real_values(where, key, bad):
    inputs = INPUTS | {"overpull_n": 200000.0, "surface_torque_n_m": 40000.0}
    slips, contact = dict(SLIPS), dict(BUILD_MOTION)
    {"inputs": inputs, "slips": slips, "contact": contact}[where][key] = bad
    with pytest.raises(ValueError, match=key):
        lsj.tension_screen([(_row_id(), 100)], wall_contact=contact, slips=slips, **inputs)


def test_numpy_integers_are_accepted_as_reals_and_counts():
    plain = _slip_screen(40000)
    numpy = lsj.tension_screen(
        [(_row_id(), np.int64(100))], wall_contact=BUILD_MOTION, slips=SLIPS,
        surface_torque_n_m=np.int32(40000),
        **(INPUTS | {"overpull_n": np.int64(200000), "payload_n": np.int64(1000000)}))
    assert numpy["hook_load_n"] == plain["hook_load_n"]
    assert numpy["slips"] == plain["slips"]


@pytest.mark.parametrize("count", [0, -1, True, np.bool_(True), np.timedelta64(100),
                                   100.0, np.float64(100), np.ma.masked, None, "100", 10**400])
def test_joint_count_refuses_non_integers(count):
    with pytest.raises(ValueError, match="joint count"):
        lsj.tension_screen([(_row_id(), count)], **INPUTS)


@pytest.mark.parametrize("entry", [("no-such-row", 10), (None, 10), ("", 10), ("x",), "ab"])
def test_stack_refuses_malformed_entries(entry):
    with pytest.raises(ValueError, match="stack"):
        lsj.tension_screen([entry], **INPUTS)

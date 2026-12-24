"""Checks of the operations envelope against closed forms and an independent solver."""

import math

import numpy as np
import pytest
from scipy.integrate import solve_bvp

from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment
from digitalmodel.drilling_riser.operations_envelope import (
    G,
    Conductor,
    CurrentProfileShape,
    JointType,
    OperatingCriteria,
    RiserModel,
    RiserString,
    minimum_tension,
    shedding_frequency_hz,
)
from digitalmodel.drilling_riser.riser_response import solve_static_response

UNIFORM = CurrentProfileShape("uniform", (0.0, 10000.0), (1.0, 1.0))
PIPE = JointType("pipe", 0.5334, 0.022225, 480.0, 0.75, 1.0)
CONDUCTOR = Conductor(0.9144, 0.0381, 386.0e6, 3.0e6)
LIMITS = OperatingCriteria("test", 2.0, 4.0, 0.67, 0.67, 7.5, 1.0, 2.0)


def one_joint_string(joint=PIPE, length=1500.0, lower=0.0, upper=0.0):
    # sea level 0.01 m below the top, so that the whole riser is wet
    return RiserString(((joint, length),), length + 17.99, 18.0, 0.0, lower, upper)


def model(joint=PIPE, length=1500.0, top=8.0e6, mud=1440.0, lower=0.0, upper=0.0, **kw):
    string = one_joint_string(joint, length, lower, upper)
    return RiserModel(string, UNIFORM, top_tension_n=top, mud_density_kg_m3=mud, **kw)


def gradient(m):
    return (m.effective_tension_n[-1] - m.effective_tension_n[0]) / m.z[-1]


def test_effective_tension_falls_by_apparent_weight():
    m = model()
    bore = math.pi / 4 * (0.5334 - 2 * 0.022225) ** 2
    q = 480.0 * G * (1 - 1025.0 / 7850.0) + bore * (1440.0 - 1025.0) * G
    assert m.effective_tension_n[0] == pytest.approx(8.0e6 - q * 1500.0, rel=1e-3)


@pytest.mark.parametrize("offset,speed", [(30.0, 0.0), (0.0, 1.0), (30.0, 1.0), (-30.0, 1.0)])
def test_lower_angle_matches_string_with_varying_tension(offset, speed):
    """T(z) = Tb + q z gives T y' = C - w z (formula of issue #4860).

    The string form needs a bottom tension that changes little over the bending
    length sqrt(EI / Tb); the beam solution below covers the general case.
    """
    m = model(top=11.0e6)
    q, tb, tt, length = gradient(m), m.effective_tension_n[0], m.effective_tension_n[-1], 1500.0
    w = 0.5 * 1025.0 * 1.0 * 0.75 * speed**2
    log = math.log(tt / tb)
    from_offset = offset * q / log
    from_current = w * (length / q - tb * log / q**2) * q / log
    c = from_offset + from_current
    # offset and current can cancel, so the tolerance scales with both parts
    scale = abs(from_offset) + abs(from_current)
    state = m.response(offset, speed)
    assert math.radians(state.lower_angle_deg) == pytest.approx(c / tb, abs=0.03 * scale / tb)
    assert state.shear_on_stack_n == pytest.approx(c, abs=0.02 * scale)


def test_matches_independent_boundary_value_solution_with_joint_springs():
    lower, upper = math.degrees(100.0e3), math.degrees(30.0e3)
    m = model(length=600.0, top=3.2e6, lower=lower, upper=upper)
    tb, q, ei, length = m.effective_tension_n[0], gradient(m), PIPE.ei_nm2, 600.0
    w, offset = 0.5 * 1025.0 * 0.75 * 0.8**2, 12.0

    def rhs(z, u):  # y, y', M = EI y'', V = M' - T y'  with V' = w
        return np.vstack([u[1], u[2] / ei, u[3] + (tb + q * z) * u[1], np.full_like(z, w)])

    def ends(a, b):
        return np.array([a[0], a[2] - lower * a[1], b[0] - offset, b[2] + upper * b[1]])

    z = np.linspace(0, length, 2001)
    sol = solve_bvp(rhs, ends, z, np.zeros((4, z.size)), tol=1e-8, max_nodes=200000)
    assert sol.success
    state = m.response(offset, 0.8)
    assert state.lower_angle_deg == pytest.approx(math.degrees(sol.sol(0)[1]), rel=2e-3)
    assert state.upper_angle_deg == pytest.approx(math.degrees(sol.sol(length)[1]), rel=5e-3)
    assert state.shear_on_stack_n == pytest.approx(-sol.sol(0)[3], rel=2e-3)
    assert np.allclose(m.deflection(offset, 0.8), sol.sol(m.z)[0], atol=0.02)
    moment = m._combine("moment", offset, 0.8)
    assert np.abs(moment).max() == pytest.approx(np.abs(sol.sol(m.z)[2]).max(), rel=0.02)


def test_neutral_string_matches_the_constant_tension_solver():
    foam = JointType("neutral", 0.5334, 0.022225, 480.0, 1.2446, 1.0, foam_lift_fraction=1.0)
    m = model(foam, mud=1025.0, top=2.0e6)
    w = 0.5 * 1025.0 * 1.2446 * 0.5**2
    old = solve_static_response(
        length_m=1500.0, top_offset_m=30.0, tension_n=2.0e6,
        ei_nm2=foam.ei_nm2, current_load_n_per_m=w, constant_tension=True
    )
    state = m.response(30.0, 0.5)
    assert state.lower_angle_deg == pytest.approx(old.angle_lower_deg, rel=2e-3)
    assert state.upper_angle_deg == pytest.approx(old.angle_upper_deg, rel=2e-2)


def test_drag_uses_the_foam_diameter():
    bare = JointType("a", 0.5334, 0.022225, 480.0, 0.5334, 1.0)
    foam = JointType("b", 0.5334, 0.022225, 480.0, 1.2446, 1.0)
    ratio = model(foam).response(0.0, 1.0).lower_angle_deg / model(bare).response(0.0, 1.0).lower_angle_deg
    assert ratio == pytest.approx(1.2446 / 0.5334, rel=1e-9)


def test_current_direction_and_profile():
    m = model()
    assert m.response(0.0, -1.0).lower_angle_deg == pytest.approx(-m.response(0.0, 1.0).lower_angle_deg)
    assert UNIFORM.ratio(-1.0) == 0.0
    shape = CurrentProfileShape("s", (0.0, 100.0), (1.0, 0.5))
    assert shape.ratio(50.0) == pytest.approx(0.75)
    with pytest.raises(ValueError):
        CurrentProfileShape("bad", (0.0, 0.0), (1.0, 1.0))


def test_stroke_from_pure_offset_is_the_arc_extension():
    foam = JointType("neutral", 0.5334, 0.022225, 480.0, 1.2446, 1.0, foam_lift_fraction=1.0)
    m = model(foam, mud=1025.0, top=2.0e6)
    assert m.response(60.0, 0.0).stroke_out_m == pytest.approx(60.0**2 / (2 * 1500.0), rel=1e-3)


def test_conductor_moment_includes_the_flex_joint_moment():
    lower = math.degrees(100.0e3)
    m = model(lower=lower, conductor=CONDUCTOR)
    state = m.response(40.0, 0.0)
    arm = 18.0 + lower * math.radians(state.lower_angle_deg) / state.shear_on_stack_n
    expected = solve_conductor_moment(
        shear_n=state.shear_on_stack_n, stand_off_m=arm,
        soil_modulus_n_per_m2=3.0e6, ei_nm2=CONDUCTOR.ei_nm2,
    ).max_moment_nm
    assert state.conductor_moment_nm == pytest.approx(expected)
    assert expected > 18.0 * state.shear_on_stack_n


def hetenyi_peak(shear, head_moment, conductor=CONDUCTOR):
    """|M(x)| peak, M = M0 e^-bx (cos bx + sin bx) + (H/b) e^-bx sin bx (Hetenyi, 1946)."""
    beta = (conductor.soil_modulus_n_m2 / (4.0 * conductor.ei_nm2)) ** 0.25
    x = np.linspace(0.0, 8.0 / beta, 20001)
    e, c, s = np.exp(-beta * x), np.cos(beta * x), np.sin(beta * x)
    return float(np.max(np.abs(head_moment * e * (c + s) + shear / beta * e * s)))


@pytest.mark.parametrize("scale", [1.0, -1.0, -0.05, 0.0])
def test_conductor_takes_signed_shear_and_flex_joint_moment(scale):
    """An opposing or zero shear keeps the flex-joint moment (review of #4916).

    The stack shear is rescaled so that it runs with (1), against (-1, -0.05) or
    without (0) the flex-joint moment. The earlier equivalent arm
    max(0, h + M_fj / H) dropped the flex-joint moment in the last three cases.
    """
    stiffness = math.degrees(100.0e3)
    m = model(lower=stiffness, conductor=CONDUCTOR)
    for unit in (m._unit_offset, m._unit_current):
        unit["shear"] = unit["shear"] * scale
    state = m.response(40.0, 0.5)
    shear = state.shear_on_stack_n
    joint = stiffness * math.radians(state.lower_angle_deg)
    assert joint != 0.0 and (scale >= 0) == (shear * joint >= 0)
    expected = hetenyi_peak(shear, shear * 18.0 + joint)
    assert state.conductor_moment_nm == pytest.approx(expected, rel=1e-3)
    if scale == 0.0:
        assert state.conductor_moment_nm == pytest.approx(abs(joint), rel=1e-9)


def test_conductor_is_not_evaluated_without_data():
    m = model()
    assert math.isnan(m.utilisation(m.response(10.0, 0.0), LIMITS)["conductor_bending"])


def test_stress_without_bending_matches_hand_calculation():
    m = model(conductor=CONDUCTOR)
    state = m.response(0.0, 0.0)
    ro, ri = 0.5334 / 2, 0.5334 / 2 - 0.022225
    ai, ao = math.pi * ri**2, math.pi * ro**2
    te, rm = m.effective_tension_n, (ro + ri) / 2
    worst = 0.0
    for z, t in ((m.z[0], te[0]), (m.z[-1], te[-1])):
        depth = m.string.waterline_z_m - z
        pi, po = 1440.0 * G * depth, 1025.0 * G * max(depth, 0.0)
        a = (t + pi * ai - po * ao) / (ao - ai)
        r = -(pi + po) / 2
        h = (pi - po) * rm / 0.022225 + r
        worst = max(worst, math.sqrt(0.5 * ((a - h) ** 2 + (h - r) ** 2 + (r - a) ** 2)))
    assert state.max_stress_pa == pytest.approx(worst, rel=1e-6)
    assert state.stress_ratio == pytest.approx(worst / 552.0e6, rel=1e-6)


def test_minimum_tension_hand_calculation():
    foam = JointType("f", 0.5334, 0.022225, 480.0, 1.2446, 1.0, 0.9, 0.0286)
    string = RiserString(((foam, 1000.0),), 1017.0, 18.0, 25.0)  # 1 m dry
    got = minimum_tension(string, 1440.0, tensioners=6, failed=1, reduction_factor=0.95)
    sub = 480.0 * G * (1 - 1025.0 / 7850.0)
    steel, lift = sub * 999.0 + 480.0 * G, 0.9 * sub * 999.0
    mud = (foam.bore_area_m2 + 0.0286) * G * (1440.0 * 1024.0 - 1025.0 * 999.0)
    ring = 1.05 * steel - 0.96 * lift + mud
    assert got.slip_ring_minimum_n == pytest.approx(ring)
    assert got.vertical_minimum_n == pytest.approx(ring * 6 / 5)
    assert got.setting_minimum_n == pytest.approx(ring * 6 / 5 / 0.95)
    with pytest.raises(ValueError):
        minimum_tension(string, 1440.0, tensioners=6, failed=6, reduction_factor=0.95)


def test_window_edges_sit_on_a_limit():
    m = model(top=11.0e6, conductor=CONDUCTOR)
    sweep = np.linspace(-150.0, 150.0, 301)
    window = m.offset_window(0.5, LIMITS, sweep)
    assert window.exists and window.low_m < 0 < window.high_m
    for edge, name in ((window.low_m, window.low_limit), (window.high_m, window.high_limit)):
        use = m.utilisation(m.response(edge, 0.5), LIMITS)
        assert use[name] == pytest.approx(1.0, abs=0.01)
        assert max(v for v in use.values()) == pytest.approx(1.0, abs=0.01)
    # current pushes the window towards the up-current side at the lower joint
    still = m.offset_window(0.0, LIMITS, sweep)
    assert still.high_m == pytest.approx(-still.low_m, rel=1e-6)
    assert window.high_m < still.high_m


def test_window_reports_the_sweep_end_and_the_empty_case():
    m = model()
    assert m.offset_window(0.0, LIMITS, np.linspace(-5, 5, 11)).high_limit == "sweep"
    empty = m.offset_window(4.0, LIMITS, np.linspace(-50, 50, 101))
    assert empty is None or not empty.exists


def test_large_angles_are_flagged_and_never_accepted():
    m = model()
    assert not m.response(400.0, 0.0).small_angle_valid
    loose = OperatingCriteria("loose", 90.0, 90.0, 10.0, 10.0, 1000.0)
    window = m.offset_window(0.0, loose, np.linspace(-600.0, 600.0, 241))
    assert window.high_limit == "small_angle_range"
    assert m.response(window.high_m, 0.0).small_angle_valid


def test_compression_is_rejected():
    with pytest.raises(ValueError, match="effective tension"):
        model(top=1.0e6)


def test_first_period_of_a_neutral_string():
    foam = JointType("neutral", 0.5334, 0.022225, 480.0, 1.2446, 1.0, foam_lift_fraction=1.0)
    m = model(foam, mud=1025.0, top=2.0e6)
    lift = 480.0 * (1 - 1025.0 / 7850.0)
    mass = (480.0 + lift * 500.0 / 525.0 + 1025.0 * foam.bore_area_m2
            + 1025.0 * math.pi / 4 * 1.2446**2)
    assert m.natural_period_s(1) == pytest.approx(2 * 1500.0 * math.sqrt(mass / 2.0e6), rel=1e-3)
    assert m.natural_period_s(4) == pytest.approx(m.natural_period_s(1) / 4)


def test_shedding_frequency():
    assert shedding_frequency_hz(1.5, 1.2446) == pytest.approx(0.241, abs=0.001)
    with pytest.raises(ValueError):
        shedding_frequency_hz(1.0, 0.0)

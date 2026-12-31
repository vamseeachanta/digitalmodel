# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hand calculation, limits and refusals for the closed-form J-tube pull-in screen."""

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest
from scipy.integrate import solve_ivp

from digitalmodel.marine_ops.installation.jtube_pull_in import (
    Arc,
    Declared,
    LineSection,
    Product,
    Straight,
    check_bending,
    jtube_pull_in,
)

ROOT = Path(__file__).resolve().parents[3]
EXAMPLE = ROOT / "examples/domains/installation/jtube_pull_in_d04.py"
PRODUCT = Product(0.30, 0.25, 500.0)
DEG30, DEG90 = math.pi / 6, math.pi / 2
# Hand-check path: 10 m at 30 deg, R = 5 m bend from 30 to 90 deg, 20 m vertical.
HAND_PATH = [Straight(10.0, DEG30), Arc(5.0, DEG30, DEG90), Straight(20.0, DEG90)]


def given(value):
    return Declared(value, "test input")


def run(path, weight, mu, back, clearance=0.1, product=PRODUCT):
    length = sum(segment.length_m for segment in path)
    return jtube_pull_in(
        path,
        [LineSection("product", length, weight, product)],
        friction=given(mu),
        back_tension_kn=given(back),
        radial_clearance_m=given(clearance),
    )


def test_hand_calculation():
    """w = 1 kN/m, mu = 0.25, T_back = 20 kN; arithmetic in j-tube-pull-in.md."""
    result = run(HAND_PATH, 1.0, 0.25, 20.0)
    straight, arc, vertical = result["segments"]
    # Straight: T1 = 20 + 1*10*sin30 + 0.25*1*cos30*10 = 20 + 5 + 2.16506.
    assert straight["end_tension_kn"] == pytest.approx(27.16506, rel=1e-6)
    # Arc: a = 0.25, b = 5, c = -1.25; A = -4.41176, B = -2.35294;
    # T_p(30) = -4.99717, exp(0.25 pi/3) = 1.29927;
    # T2 = -2.35294 + (27.16506 + 4.99717) * 1.29927 = 39.43435.
    assert arc["end_tension_kn"] == pytest.approx(39.43435, rel=1e-6)
    assert arc["rise_m"] == pytest.approx(5 * math.cos(DEG30))
    assert arc["intrados_contact"] and not arc["extrados_contact"]
    # Contact at the arc exit: q = T2 / R - w cos 90 = 7.88687 kN/m.
    assert arc["max_contact_kn_m"] == pytest.approx(7.88687, rel=1e-5)
    assert vertical["end_tension_kn"] == pytest.approx(59.43435, rel=1e-6)
    parts = result["components_kn"]
    assert parts == pytest.approx({
        "back_tension": 20.0,
        "submerged_weight": 5.0 + 4.33013 + 20.0,
        "straight_friction": 2.16506,
        "bend_friction": 39.43435 - 27.16506 - 4.33013,
    }, rel=1e-5)
    assert sum(parts.values()) == pytest.approx(result["top_tension_kn"])
    # Product on the intrados: R = 5 - 0.1 m; M = 500 / 4.9 = 102.041 kN m;
    # I = pi (0.3^4 - 0.25^4) / 64 = 2.05860e-4 m4; sigma = M 0.15 / I = 74.352 MPa.
    assert arc["product_radius_m"] == pytest.approx(4.9)
    assert arc["bending_moment_knm"] == pytest.approx(102.0408, rel=1e-6)
    assert result["peak_bending_stress_mpa"] == pytest.approx(74.352, rel=1e-5)


def test_zero_friction_limit_is_back_tension_plus_weight_times_rise():
    path = [Straight(4.0, 0.2), Arc(3.0, 0.2, 1.2), Arc(8.0, 1.2, 0.7), Straight(6.0, 0.7)]
    result = run(path, 1.7, 0.0, 12.0)
    rise = 4 * math.sin(0.2) + 3 * (math.cos(0.2) - math.cos(1.2)) \
        - 8 * (math.cos(1.2) - math.cos(0.7)) + 6 * math.sin(0.7)
    assert result["rise_m"] == pytest.approx(rise)
    assert result["top_tension_kn"] == pytest.approx(12.0 + 1.7 * rise, rel=1e-12)
    assert result["components_kn"]["bend_friction"] == pytest.approx(0.0, abs=1e-10)


def test_weightless_capstan_limit_over_bends_of_either_hand():
    path = [Arc(4.0, 0.0, DEG90), Arc(6.0, DEG90, math.pi / 4), Arc(6.0, math.pi / 4, DEG90)]
    result = run(path, 0.0, 0.2, 100.0)
    turn = DEG90 + math.pi / 4 + math.pi / 4
    assert result["top_tension_kn"] == pytest.approx(100.0 * math.exp(0.2 * turn), rel=1e-12)
    # A single 90 deg wrap: 100 exp(0.2 pi / 2) = 136.911 kN.
    single = run(path[:1], 0.0, 0.2, 100.0)
    assert single["top_tension_kn"] == pytest.approx(136.911, rel=1e-5)
    assert single["segments"][0]["max_contact_kn_m"] == pytest.approx(136.911 / 4, rel=1e-5)


@pytest.mark.parametrize(
    ("path", "weight", "mu", "back"),
    [
        ([Arc(3.846, 0.7908, DEG90)], 0.811, 0.2, 0.5),  # line switches wall in the bend
        ([Arc(6.0, DEG90, math.pi / 4), Arc(6.0, math.pi / 4, DEG90)], 0.811, 0.3, 0.0),
        ([Arc(4.0, 0.0, DEG90)], -1.0, 0.3, 10.0),  # buoyant line
    ],
)
def test_closed_form_matches_numerical_integration_in_arc_length(path, weight, mu, back):
    expected = back
    for arc in path:
        eps = 1 if arc.end_inclination_rad > arc.start_inclination_rad else -1

        def slope(s, y, arc=arc, eps=eps):
            phi = arc.start_inclination_rad + eps * s / arc.radius_m
            q = abs(eps * y[0] / arc.radius_m - weight * math.cos(phi))
            return [weight * math.sin(phi) + mu * q]

        expected = solve_ivp(slope, (0, arc.length_m), [expected], rtol=1e-11,
                             atol=1e-11, max_step=0.01).y[0, -1]
    assert run(path, weight, mu, back)["top_tension_kn"] == pytest.approx(expected, rel=1e-8)


def test_wall_switch_is_reported_and_extrados_radius_is_not_used_when_intrados_occurs():
    result = run([Arc(3.846, 0.7908, DEG90)], 0.811, 0.2, 0.5, clearance=0.225)
    arc = result["segments"][0]
    assert arc["extrados_contact"] and arc["intrados_contact"]
    (switch,) = arc["contact_switch_inclinations_rad"]
    assert 0.7908 < switch < DEG90
    assert arc["product_radius_m"] == pytest.approx(3.846 - 0.225)


def test_check_bending_needs_allowable_with_basis():
    result = run(HAND_PATH, 1.0, 0.25, 20.0)
    check = check_bending(result, Declared(100.0, "caller allowable"))
    assert check["status"] == "within_allowable"
    assert check["utilisation"] == pytest.approx(0.74352, rel=1e-5)
    assert check_bending(result, Declared(70.0, "lower"))["status"] == "exceeds_allowable"
    with pytest.raises(ValueError, match="basis"):
        check_bending(result, Declared(100.0, " "))
    with pytest.raises(ValueError):
        check_bending(result, 100.0)
    with pytest.raises(ValueError, match="positive"):
        check_bending(result, Declared(0.0, "zero"))


def _call(path=HAND_PATH, line=None, **overrides):
    kwargs = {
        "friction": given(0.2),
        "back_tension_kn": given(5.0),
        "radial_clearance_m": given(0.1),
        **overrides,
    }
    line = line or [LineSection("product", 40.0, 1.0, PRODUCT)]
    return jtube_pull_in(path, line, **kwargs)


@pytest.mark.parametrize(
    "overrides",
    [
        {"friction": 0.2},
        {"friction": Declared(0.2, "")},
        {"friction": Declared(math.nan, "x")},
        {"friction": Declared(np.float32("nan"), "x")},
        {"friction": Declared(None, "missing value")},
        {"friction": Declared(np.bool_(True), "x")},
        {"friction": Declared(-0.1, "x")},
        {"back_tension_kn": Declared(math.inf, "x")},
        {"back_tension_kn": Declared(-1.0, "x")},
        {"radial_clearance_m": Declared(-0.01, "x")},
        {"radial_clearance_m": Declared(5.0, "clearance not below bend radius")},
        {"path": []},
        {"path": [Straight(10.0, 0.0), Straight(10.0, 0.5)]},
        {"path": [Arc(5.0, 0.3, 0.3)]},
        {"path": [Arc(0.0, 0.0, 1.0)]},
        {"path": [Straight(-1.0, 0.0)]},
        {"path": [Straight(1.0, 4.0)]},
        {"line": [LineSection("short", 10.0, 1.0, PRODUCT)]},
        {"line": [LineSection("nan", 40.0, math.nan, PRODUCT)]},
        {"line": [LineSection("ring", 40.0, 1.0, Product(0.3, 0.3, 500.0))]},
        {"line": [LineSection("soft", 40.0, 1.0, Product(0.3, 0.2, 0.0))]},
        {"line": [LineSection("buoyant", 40.0, -5.0, PRODUCT)]},  # needs compression
        # Unusual inputs after #5943: NaN or a missing value in any path or product field.
        {"path": [Arc(np.float64("nan"), 0.0, 1.0)]},
        {"path": [Arc(None, 0.0, 1.0)]},
        {"path": [Arc(5.0, None, 1.0)]},
        {"path": [Straight(None, 0.0)]},
        {"line": [LineSection("missing", None, 1.0, PRODUCT)]},
        {"line": [LineSection("p", 40.0, 1.0, Product(np.nan, 0.25, 500.0))]},
        {"line": [LineSection("p", 40.0, 1.0, Product(0.30, None, 500.0))]},
        {"line": [LineSection("p", 40.0, 1.0, (0.30, 0.25, 500.0))]},
    ],
)
def test_refuses_missing_non_finite_and_impossible_inputs(overrides):
    with pytest.raises(ValueError):
        _call(**overrides)


def test_numpy_scalar_inputs_match_plain_floats():
    """NumPy int32 / float32 values (as read from arrays) are accepted.

    Horizontal 10 m straight, w = 1 kN/m, mu = 0.5, T_back = 5 kN:
    T_top = 5 + 0.5 * 1 * 10 = 10 kN by hand.
    """
    result = jtube_pull_in(
        [Straight(np.int32(10), np.int32(0))],
        [LineSection("product", np.int32(10), np.int32(1), PRODUCT)],
        friction=Declared(np.float32(0.5), "test input"),
        back_tension_kn=Declared(np.int32(5), "test input"),
        radial_clearance_m=Declared(np.float32(0.125), "test input"),
    )
    assert result["top_tension_kn"] == pytest.approx(10.0)
    assert result["components_kn"]["straight_friction"] == pytest.approx(5.0)


# A NumPy duration subclasses np.signedinteger, so numbers.Real admits it.
# Before the follow-up to #5943 a 10 ns duration was read as 10 kN, and other
# units or NaT raised TypeError instead of ValueError.
_DURATIONS = [
    np.timedelta64(5, "ns"),
    np.timedelta64(5),
    np.timedelta64(5, "h"),
    np.timedelta64("NaT"),
    # Two datetime64[ns] stamps 10 ns apart: the reviewer's repro type.
    np.datetime64("2026-12-24T10:00:00.000000010", "ns")
    - np.datetime64("2026-12-24T10:00", "ns"),
    np.datetime64("2026-12-24T10:00", "ns"),
    np.datetime64("NaT"),
]


@pytest.mark.parametrize("value", _DURATIONS, ids=repr)
@pytest.mark.parametrize("field", ["back_tension_kn", "straight_length", "line_length"])
def test_refuses_numpy_time_values_with_value_error(value, field):
    if field == "back_tension_kn":
        kwargs = {"back_tension_kn": Declared(value, "x")}
    elif field == "straight_length":
        kwargs = {"path": [Straight(value, 0.0)]}
    else:
        kwargs = {"line": [LineSection("p", value, 1.0, PRODUCT)]}
    with pytest.raises(ValueError, match="must be a real number"):
        _call(**kwargs)


@pytest.mark.parametrize("value", [10**400, -(10**400)], ids=["+10**400", "-10**400"])
def test_int_too_large_for_float_is_value_error(value):
    with pytest.raises(ValueError, match="must be finite"):
        _call(back_tension_kn=Declared(value, "x"))


@pytest.mark.parametrize(
    "kind", [np.int8, np.uint8, np.int64, np.uint64, np.float16, np.float64, np.longdouble]
)
def test_numpy_integer_and_float_kinds_still_accepted(kind):
    """Horizontal 10 m straight, w = 1 kN/m, mu = 0.5, T_back = 5 kN:
    T_top = 5 + 0.5 * 1 * |cos 0| * 10 = 10 kN by hand, for every kind."""
    result = jtube_pull_in(
        [Straight(kind(10), 0.0)],
        [LineSection("product", kind(10), kind(1), PRODUCT)],
        friction=Declared(0.5, "test input"),
        back_tension_kn=Declared(kind(5), "test input"),
        radial_clearance_m=Declared(0.125, "test input"),
    )
    assert result["top_tension_kn"] == pytest.approx(10.0)
    assert type(result["top_tension_kn"]) is float


def test_line_sections_split_path_and_only_product_arcs_are_checked():
    line = [
        LineSection("product", 12.0, 1.0, PRODUCT),
        LineSection("wire", 28.0, 0.1),
    ]
    result = _call(line=line)
    names = [row["line_section"] for row in result["segments"]]
    assert names == ["product", "product", "wire", "wire"]
    product_arc, wire_arc = result["segments"][1], result["segments"][2]
    assert product_arc["length_m"] + wire_arc["length_m"] == pytest.approx(5 * math.pi / 3)
    assert "bending_stress_mpa" in product_arc and "bending_stress_mpa" not in wire_arc
    wire_only = _call(line=[LineSection("wire", 40.0, 0.1)])
    assert wire_only["peak_bending_stress_mpa"] is None
    assert check_bending(wire_only, Declared(1.0, "x"))["status"] == "not_evaluated"


@pytest.fixture(scope="module")
def d04():
    spec = importlib.util.spec_from_file_location("jtube_pull_in_d04", EXAMPLE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    model = module.load_model()
    return module, model, module.d04_case(model)


def test_d04_geometry_closes_on_the_model_end_positions(d04):
    _, model, case = d04
    jtube = next(line for line in model["Lines"] if line["Name"] == "J Tube")
    connection = jtube[next(key for key in jtube if key.startswith("Connection, "))]
    top, bottom = connection[0][1:4], connection[1][1:4]
    dx = dz = 0.0
    for segment in case["path"]:
        if isinstance(segment, Straight):
            dx += segment.length_m * math.cos(segment.inclination_rad)
            dz += segment.length_m * math.sin(segment.inclination_rad)
        else:
            eps = 1 if segment.end_inclination_rad > segment.start_inclination_rad else -1
            p0, p1 = segment.start_inclination_rad, segment.end_inclination_rad
            dx += eps * segment.radius_m * (math.sin(p1) - math.sin(p0))
            dz += eps * segment.radius_m * (math.cos(p0) - math.cos(p1))
    # Nominal pre-bend geometry against End B, which is free: its file position is a
    # static result. The residual (0.10 m in x, 0.02 m in z) is not decomposed here.
    assert dx == pytest.approx(top[0] - bottom[0], abs=0.15)
    assert dz == pytest.approx(top[2] - bottom[2], abs=0.05)
    assert case["path_length_m"] == pytest.approx(78.0)


def test_d04_inputs_come_from_the_model_file(d04):
    _, _, case = d04
    assert case["friction"] == 0.2 and case["lateral_friction"] == 0
    assert case["radial_clearance_m"] == pytest.approx(0.225)
    # (0.181325 - 1.025 pi 0.35^2 / 4) te/m * 9.80665 m/s2.
    assert case["riser_weight_kn_m"] == pytest.approx(0.811093, rel=1e-5)
    assert case["haul_in_rate_m_s"] * case["main_stage_s"] == pytest.approx(27.5)


def test_d04_screen_at_end_of_haul_in(d04):
    module, _, case = d04
    result = module.screen(case, 27.5, Declared(10.0, "parametric, not a D04 value"))
    assert [row["line_section"] for row in result["segments"]][:3] == ["riser"] * 3
    assert result["top_tension_kn"] == pytest.approx(52.94, abs=0.01)
    assert result["components_kn"]["submerged_weight"] == pytest.approx(26.20, abs=0.01)
    # R = 1 / 0.26 m on the intrados less 0.225 m: sigma = 117.1875 kappa 0.175 / I.
    assert result["peak_bending_stress_mpa"] == pytest.approx(10.39, abs=0.01)


def _bend(arc, line):
    return jtube_pull_in(
        [arc],
        line,
        friction=given(0.0),
        back_tension_kn=given(5.0),
        radial_clearance_m=given(0.125),
    )


@pytest.mark.parametrize("kind", [np.uint8, np.int8, np.uint16, np.int32, float])
def test_fixed_width_integer_arc_does_not_wrap(kind):
    """Follow-up to #5943: a 100 m radius arc from 0 to 3 rad is 300 m long.

    With uint8 fields, 100 * 3 wrapped to 300 - 256 = 44 m. By hand, with
    mu = 0, w = 1 kN/m and T_back = 5 kN, the arc rises
    100 * (1 - cos 3) = 198.999250 m, so T_top = 203.999250 kN.
    """
    arc = Arc(kind(100), kind(0), kind(3))
    with pytest.raises(ValueError, match="fill the J-tube path"):
        _bend(arc, [LineSection("line", 44.0, 1.0)])
    result = _bend(arc, [LineSection("line", 300.0, 1.0)])
    assert result["path_length_m"] == pytest.approx(300.0)
    assert result["top_tension_kn"] == pytest.approx(203.999250, abs=1e-6)
    assert result["top_tension_kn"] == pytest.approx(5.0 + 100.0 * (1.0 - math.cos(3.0)))
    assert type(result["path_length_m"]) is float


def test_fixed_width_integer_arc_turning_back_does_not_wrap():
    """uint8 3 -> 0 rad: 0 - 3 wrapped to 253, so 100 * 253 gave a false length.

    By hand the arc is 300 m. Travel inclination stays in (0, 3) rad, so
    sin(phi) > 0 throughout and the arc rises
    -100 * (cos 3 - cos 0) = 198.999250 m, as in the 0 -> 3 rad case;
    with mu = 0 and T_back = 5 kN, T_top = 203.999250 kN.
    """
    result = _bend(
        Arc(np.uint8(100), np.uint8(3), np.uint8(0)), [LineSection("line", 300.0, 1.0)]
    )
    assert result["path_length_m"] == pytest.approx(300.0)
    assert result["top_tension_kn"] == pytest.approx(203.999250, abs=1e-6)


def test_fixed_width_integer_line_lengths_do_not_wrap():
    """Two uint8 sections of 200 m fill a 300 m arc (guard: 200 + 200 must not wrap to 144)."""
    arc = Arc(100.0, 0.0, 3.0)
    line = [LineSection("a", np.uint8(200), np.uint8(1)), LineSection("b", np.uint8(200), 1.0)]
    result = _bend(arc, line)
    assert result["top_tension_kn"] == pytest.approx(203.999250, abs=1e-6)


def test_compression_between_samples():
    # At horizontal, T = 1.3397 + 10*(cos(30 deg) - 1) = -0.000046 kN.
    with pytest.raises(ValueError, match="compression"):
        run([Arc(10, -DEG30, math.radians(89))], 1, 0, 1.3397)

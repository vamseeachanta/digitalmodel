"""NAVFAC SP-2209-OCN (2012), pp. 4-40–46 and 4-48–52.

The invariants below reuse dimensions, loads and stresses from those two
problems in different combinations. They are algebra checks only.
"""

import math
from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.mudmat_skirts import (
    Clay,
    Layout,
    Load,
    Profile,
    Sand,
    installation,
    overturning,
    skirted_mudmat,
)
from scripts.reusable.mudmat_skirt_checks import FT, LB, PCF, PSF, comparisons, render

# Problem 2, pp. 4-48–52. Rough interface estimate from p. 4-28.
SAND = Sand(60 * PCF, 35, 30, 3560 * PSF)
GRID = Layout(15 * FT, 15 * FT, 1.5 * FT, 0.1 * FT, 0, 0)
WEIGHT = 74_900 * LB
# Problem 1, pp. 4-41–46. Reuse the printed loads as independent inputs.
CLAY = Clay(28 * PCF, 144 * PSF, 45 * PCF)
LOAD = Load(67_500 * LB, 18_180 * LB, 104_320 * LB * FT)
INTERNAL = 7 - 2


def screen(**changes):
    inputs = dict(
        layout=GRID,
        low=Profile(CLAY),
        high=Profile(SAND),
        submerged_weight_kn=WEIGHT,
        along_b=LOAD,
        along_l=LOAD,
    )
    return skirted_mudmat(**(inputs | changes))


def test_worked_components_and_page():
    rows = comparisons()
    # Printed precision in lbf, key count and ft respectively.
    for row, reference, tol in zip(
        rows,
        (31030, 40080, 6163, 7, 2.17, 1.55, 2.17),
        (5, 5, 0.5, 0, 0.005, 0.005, 0.005),
        strict=True,
    ):
        assert row[2] == reference
        assert row[1] == pytest.approx(reference, abs=tol)
    page = Path(__file__).parents[2] / "docs/domains/geotechnical/mudmat-skirts.md"
    assert page.read_text(encoding="utf-8") == render()


def test_crossing_walls_and_clay_strip():
    grid = replace(GRID, internal_normal_b=INTERNAL, internal_normal_l=INTERNAL)
    # Subtract the 36 clear cells from gross plan and sum their inside faces.
    clear = (15 - 7 * 0.1) * FT / 6
    assert grid.tip_area_m2 == pytest.approx((15 * FT) ** 2 - 36 * clear**2)
    assert grid.wall_perimeter_m == pytest.approx(60 * FT + 36 * 4 * clear)
    r = installation(grid, Profile(CLAY), WEIGHT)
    end = r["curve"][-1]
    # Eqs. 4-16, 4-23, 4-28 and p. 4-32 using the thin strip width.
    area = 225 - (15 - 7 * 0.1) ** 2
    nc = 2 + math.pi
    factor = (1 + 0.1**2 / area / nc) * (1 + 2 * math.atan(15) / nc)
    tip = (144 + 45 * (1.5 + 0.7 * 0.1 / 2)) * nc * factor + 28 * 1.5
    assert end["tip_kn"] / LB == pytest.approx(tip * area)
    assert end["wall_kn"] / LB == pytest.approx(
        (60 + 36 * 4 * clear / FT) * 1.5 * (144 + 45 * 0.75)
    )
    assert r["extra_weight_kn"] == pytest.approx(end["resistance_kn"] - WEIGHT)
    assert r["required_suction_kpa"] * 36 * clear**2 == pytest.approx(r["extra_weight_kn"])


def test_weak_lower_layer_does_not_hide_barrier():
    cut = 1.3 * FT
    profile = Profile(SAND, cut, CLAY)
    upper = installation(replace(GRID, target_m=cut), Profile(SAND), WEIGHT)
    probe = installation(GRID, profile, WEIGHT)
    end = probe["curve"][-1]
    assert end["resistance_kn"] < upper["peak_kn"]
    r = installation(GRID, profile, end["resistance_kn"])
    assert r["peak_kn"] == pytest.approx(upper["peak_kn"])
    assert r["peak_depth_m"] == cut
    assert not r["reaches_target"]
    assert 0 < r["self_weight_m"] < cut
    first_stop = r["curve"][1]
    assert first_stop["resistance_kn"] == pytest.approx(end["resistance_kn"])
    assert [p["depth_m"] for p in r["curve"]].count(cut) == 2
    # Sand wall shear above the cut plus linear adhesion below.
    h = 1.5 - 1.3
    wall = 60 * 1.3**2 / 2 * math.tan(math.radians(35)) + h * (144 + 45 * h / 2)
    assert end["wall_kn"] / LB == pytest.approx(2 * 59.6 * wall)


def test_interface_jump_and_exact_target():
    cut = 1.3 * FT
    profile = Profile(CLAY, cut, SAND)
    drive = installation(GRID, profile, WEIGHT)
    first, second = drive["curve"][1:3]
    assert first["resistance_kn"] < second["resistance_kn"]
    stop = installation(GRID, profile, first["resistance_kn"])
    assert stop["self_weight_m"] == cut
    assert installation(GRID, profile, 0)["self_weight_m"] == 0
    assert installation(GRID, profile, drive["peak_kn"])["reaches_target"]
    sand = installation(GRID, Profile(SAND), WEIGHT)
    assert sand["self_weight_m"] == GRID.target_m
    assert sand["required_suction_kpa"] == 0


def test_axes_bare_parity_and_block_gate():
    grid = replace(GRID, width_b_m=13 * FT, internal_normal_b=INTERNAL)
    result = screen(layout=grid, depths_m=iter([1.3 * FT]))
    for case in result["cases"].values():
        assert 1.3 * FT in [p["depth_m"] for p in case["skirted"]["installation"]["curve"]]
        assert case["bare"]["installation"]["peak_kn"] == 0
    clay = result["cases"]["low"]["skirted"]
    b, length = clay["B"], clay["L"]
    assert b["net_skirt_kn"] / length["net_skirt_kn"] == pytest.approx(15 / 13)
    assert b["keys"]["block_established"] and b["sliding_kn"] == b["block_sliding_kn"]
    assert not length["keys"]["close_enough"] and length["sliding_kn"] is None
    assert result["governing_holding"]["skirted"]["mode"] == "soil plug not established"
    gain = result["cases"]["low"]["gain"]
    assert gain["L"]["sliding_kn"] is None
    assert gain["B"]["sliding_kn"] == pytest.approx(b["net_skirt_kn"] + 45 * 1.5 * 13 * 15 * LB)
    assert gain["B"]["allowing_uplift_knm"] is None
    sand = result["cases"]["high"]
    prior = mudmat_bearing_capacity(
        13 * FT,
        15 * FT,
        0,
        "drained",
        60 * PCF,
        LOAD.vertical_kn,
        friction_angle_deg=35,
        interface_friction_angle_deg=30,
    )
    assert sand["bare"]["B"]["sliding_kn"] == pytest.approx(prior.sliding_capacity_kn)
    kp = math.tan(math.radians(45 + 35 / 2)) ** 2
    assert sand["skirted"]["L"]["net_skirt_kn"] / LB == pytest.approx(
        (kp - 1 / kp) * 60 * 1.5**2 / 2 * 13
    )
    assert sand["skirted"]["B"]["keys"]["spacing_m"] < 2 * grid.target_m
    assert not sand["skirted"]["B"]["keys"]["block_established"]


def test_sealed_suction_and_pressure_limited_rocking():
    # Exercise the clamp using the published overburden as a pressure scale.
    pressure = CLAY.gamma_sub_kn_m3 * GRID.target_m
    zero = screen()
    sealed = screen(short_term_suction_kpa=pressure)
    for case in ("low", "high"):
        dry, wet = (r["cases"][case] for r in (zero, sealed))
        assert dry["bare"] == wet["bare"]
        a, b = dry["skirted"]["B"], wet["skirted"]["B"]
        assert a["suction_force_kn"] == 0
        assert a["moment"]["demand_knm"] == pytest.approx(
            LOAD.moment_knm + LOAD.horizontal_kn * GRID.target_m
        )
        delta = b["moment"]["first_lift_knm"] - a["moment"]["first_lift_knm"]
        assert delta == pytest.approx(pressure * GRID.clear_area_m2 * GRID.width_b_m / 6)
        assert b["moment"]["allowing_uplift_knm"] is None
    # At twice mean pressure, half the span carries V. Its centroid is at span/4.
    span = GRID.width_b_m
    v = LOAD.vertical_kn
    m = overturning(span, span, v, v * span / 4, 2 * v / span**2)
    assert m["edge_lifts"]
    assert m["without_uplift_knm"] == pytest.approx(v * span / 6)
    assert m["allowing_uplift_knm"] == pytest.approx(v * span / 4)
    assert m["pivot_bound_knm"] == pytest.approx(v * span / 2)
    # Limit pressure equal to the mean leaves no reserve for moment.
    at_mean = overturning(span, span, v, 0, v / span**2)
    assert at_mean["without_uplift_knm"] == pytest.approx(0)
    assert at_mean["allowing_uplift_knm"] == pytest.approx(0)


def test_decisions_follow_load_and_soil():
    no_shear = replace(LOAD, horizontal_kn=0)
    common = dict(along_b=no_shear, along_l=no_shear)
    result = screen(**common, allow_uplift=True)
    assert result["governing_holding"]["bare"]["mode"] == "bearing limit not established"
    assert result["governing_installation"] == "low"  # labels alone cannot order resistance
    pressure = SAND.su_critical_kpa
    clay = Profile(CLAY, bare_pressure_limit_kpa=pressure, tip_pressure_limit_kpa=pressure)
    sand = Profile(SAND, bare_pressure_limit_kpa=pressure, tip_pressure_limit_kpa=pressure)
    held = screen(**common, low=sand, high=clay, allow_uplift=True, submerged_weight_kn=0)
    assert held["governing_installation"] == "high"
    assert held["cases"]["high"]["skirted"]["governing"]["mode"] == "installation"
    assert held["governing_holding"]["skirted"]["mode"] == "overturning"
    assert held["governing_holding"]["skirted"]["case"].startswith("high")
    assert screen(**common)["governing_holding"]["bare"]["mode"] == "edge uplift"
    shear = replace(LOAD, moment_knm=0)
    assert screen(along_b=shear, along_l=shear)["governing_holding"]["bare"]["mode"] == "sliding"


def test_reject_invalid_inputs():
    with pytest.raises(ValueError, match="interface_m"):
        Profile(CLAY, lower=SAND)
    with pytest.raises(ValueError, match="thickness_m"):
        replace(GRID, thickness_m=GRID.width_b_m / 2)
    with pytest.raises(ValueError, match="counts"):
        replace(GRID, internal_normal_b=True)
    with pytest.raises(ValueError, match="depths_m"):
        screen(depths_m=[GRID.length_l_m])
    with pytest.raises(TypeError, match="short_term_suction"):
        screen(short_term_suction_kpa=True)
    with pytest.raises(ValueError, match="phi_deg"):
        screen(low=Profile(replace(SAND, phi_deg=math.nextafter(90, 0))))
    with pytest.raises(ValueError, match="gradient"):
        replace(CLAY, gradient_kpa_m=-CLAY.gradient_kpa_m)
    with pytest.raises(ValueError, match="phi_deg"):
        replace(SAND, phi_deg=math.nan)

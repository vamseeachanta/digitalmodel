"""Anchor capacity against published curves and hand calculations.

Expected values are literals: read from the figures of NAVFAC SP-2209-OCN, Handbook
for Marine Geotechnical Engineering (2012), or worked out by hand in the docstrings.
None is computed with the formulas of the module under test.
"""

import math

import pytest

from digitalmodel.geotechnical.anchors import (
    DRAG_ANCHOR_POWER_LAW,
    drag_anchor_capacity,
    suction_anchor_capacity,
)

KN_PER_KIP = 4.44822


# Holding capacity in kips at the right edge (100 kips) of Figures 7.5-1 and 7.5-2,
# scaled from the page image. The curves are a separate printed record of the table.
FIGURE_READINGS_AT_100_KIPS = [
    ("stevpris_mk5", "soft_clay", 2970),
    ("bruce_ffts", "soft_clay", 2210),
    ("stevpris_mk3", "soft_clay", 1660),
    ("stevin", "soft_clay", 1170),
    ("danforth", "soft_clay", 734),
    ("stockless_fixed_fluke", "soft_clay", 392),
    ("bruce_cast", "soft_clay", 265),
    ("stockless_movable_fluke", "soft_clay", 200),
    ("bruce_ffts", "sand", 2580),
    ("stevpris_mk3", "sand", 1880),
    ("stevin", "sand", 1040),
    ("danforth", "sand", 799),
    ("moorfast", "sand", 647),
    ("stockless_movable_fluke", "sand", 450),
    ("stockless_movable_fluke_48deg", "sand", 289),
]


@pytest.mark.parametrize("model,soil,figure_kips", FIGURE_READINGS_AT_100_KIPS)
def test_drag_capacity_matches_published_curves(model, soil, figure_kips):
    """8% covers the reading of a logarithmic chart and the drawn line position."""
    result = drag_anchor_capacity(100 * KN_PER_KIP - 0.01, soil, model)
    assert result.holding_capacity_kn / KN_PER_KIP == pytest.approx(figure_kips, rel=0.08)
    assert not any("extrapolated" in note for note in result.notes)


@pytest.mark.parametrize("model,soil,expected_kn", [
    # 10 kips: 10**0.92 = 8.3176, 10**0.94 = 8.7096, 10**0.80 = 6.3096
    ("stevpris_mk3", "soft_clay", 839.9),  # 22.7 * 8.3176 = 188.81 kips
    ("stevpris_mk5", "soft_clay", 1572.4),  # 42.5 * 8.3176 = 353.50 kips
    ("bruce_cast", "soft_clay", 144.3),  # 3.9 * 8.3176 = 32.44 kips
    ("stevpris_mk3", "sand", 933.7),  # 24.1 * 8.7096 = 209.90 kips
    ("bruce_cast", "sand", 1111.4),  # 39.6 * 6.3096 = 249.86 kips
    ("bruce_ffts", "stiff_clay", 1332.7),  # 34.4 * 8.7096 = 299.61 kips
])
def test_drag_capacity_hand_calculation_at_ten_kips(model, soil, expected_kn):
    result = drag_anchor_capacity(10 * KN_PER_KIP, soil, model)
    assert result.holding_capacity_kn == pytest.approx(expected_kn, rel=1e-3)
    assert result.efficiency == pytest.approx(expected_kn / 44.4822, rel=1e-3)


def test_one_kip_anchor_holds_m_kips():
    """At 1 kip the weight term is 1, so the capacity in kips is the table's m."""
    result = drag_anchor_capacity(KN_PER_KIP, "soft_clay", "stato")
    assert result.holding_capacity_kn / KN_PER_KIP == pytest.approx(24.1, rel=1e-5)


@pytest.mark.parametrize("model", sorted(DRAG_ANCHOR_POWER_LAW))
def test_ratio_falls_as_weight_rises(model):
    soil = "soft_clay" if DRAG_ANCHOR_POWER_LAW[model]["soft"] else "sand"
    small, large = (drag_anchor_capacity(w, soil, model) for w in (50.0, 400.0))
    assert large.holding_capacity_kn > small.holding_capacity_kn
    assert large.efficiency < small.efficiency


@pytest.mark.parametrize("model,soil", [
    ("stevpris_mk5", "sand"), ("bruce_ffts_mk4", "stiff_clay"), ("stevmud", "sand"),
    ("flipper_delta", "sand"), ("stockless_movable_fluke_48deg", "soft_clay"),
])
def test_no_value_where_the_handbook_has_none(model, soil):
    with pytest.raises(ValueError, match="No published holding capacity"):
        drag_anchor_capacity(100.0, soil, model)


@pytest.mark.parametrize("name,hint", [
    ("stevpris", "stevpris_mk3 or stevpris_mk5"), ("bruce", "bruce_cast"),
    ("vryhof_stevshark", "no curve"),
])
def test_names_without_one_model_are_refused(name, hint):
    with pytest.raises(ValueError, match=f"Unknown anchor type.*{hint}"):
        drag_anchor_capacity(100.0, "soft_clay", name)


def test_drag_weight_limits():
    for weight in (0.88, math.nan, math.inf, -1.0):  # 200 lb is 0.8896 kN
        with pytest.raises(ValueError, match="anchor_weight_kn"):
            drag_anchor_capacity(weight, "sand", "stevin")
    assert drag_anchor_capacity(0.89, "sand", "stevin").holding_capacity_kn > 0
    assert "extrapolated" in drag_anchor_capacity(446.0, "sand", "stevin").notes[0]


def test_drag_result_names_its_source_and_the_fluke_anchor_practice():
    result = drag_anchor_capacity(100.0, "sand", "stevin")
    assert result.standard == "NAVFAC SP-2209-OCN"
    assert result.design_standard == "DNV-RP-E301"


def test_suction_slender_caisson_is_governed_by_plug_uplift():
    """D = 5 m, t = 0.04 m, L = 20 m, su = 25 kPa, alpha = 0.65, Nc = 9.

    Unit friction 0.65 * 25 = 16.25 kPa; unit bearing 9 * 25 = 225 kPa.
    Outer wall: pi * 5.00 * 20 = 314.159 m2 -> 5105.1 kN
    Inner wall: pi * 4.92 * 20 = 309.133 m2 -> 5023.4 kN
    Full base:  pi/4 * 25 = 19.6350 m2 -> 4417.9 kN
    Steel rim:  pi/4 * (25 - 24.2064) = 0.62329 m2 -> 140.2 kN
    Plug uplift 5105.1 + 4417.9 = 9523.0; wall pull-out 5105.1 + 5023.4 + 140.2 = 10268.7.
    Adding all parts, as the earlier code did, gave 14546 kN.
    """
    result = suction_anchor_capacity(5.0, 20.0, 25.0, alpha=0.65, nc=9.0,
                                     wall_thickness_m=0.04)
    assert result.plug_uplift_capacity_kn == pytest.approx(9523.0, abs=0.1)
    assert result.wall_pullout_capacity_kn == pytest.approx(10268.7, abs=0.1)
    assert result.governing_mechanism == "plug_uplift"
    assert result.total_capacity_kn == pytest.approx(9523.0, abs=0.1)
    assert result.skin_friction_kn == pytest.approx(5105.1, abs=0.1)
    assert result.reverse_end_bearing_kn == pytest.approx(4417.9, abs=0.1)


def test_suction_stubby_caisson_is_governed_by_wall_pullout():
    """D = 8 m, t = 0.04 m, L = 10 m, su = 30 kPa, alpha = 0.65, Nc = 9.

    Unit friction 19.5 kPa; unit bearing 270 kPa.
    Outer wall: pi * 8.00 * 10 = 251.327 m2 -> 4900.9 kN
    Inner wall: pi * 7.92 * 10 = 248.814 m2 -> 4851.9 kN
    Full base:  pi/4 * 64 = 50.2655 m2 -> 13571.7 kN
    Steel rim:  pi/4 * (64 - 62.7264) = 1.00028 m2 -> 270.1 kN
    Plug uplift 18472.6; wall pull-out 10022.8.
    """
    result = suction_anchor_capacity(8.0, 10.0, 30.0)
    assert result.plug_uplift_capacity_kn == pytest.approx(18472.6, abs=0.2)
    assert result.wall_pullout_capacity_kn == pytest.approx(10022.8, abs=0.2)
    assert result.governing_mechanism == "wall_pullout"
    assert result.total_capacity_kn == pytest.approx(10022.8, abs=0.2)
    assert result.skin_friction_kn == pytest.approx(9752.8, abs=0.2)
    assert result.reverse_end_bearing_kn == pytest.approx(270.1, abs=0.1)


def test_suction_mechanisms_swap_where_plug_friction_equals_plug_base_bearing():
    """The plug stays with the wall while its inner friction exceeds its base bearing.

    alpha * pi * Di * L = Nc * pi/4 * Di**2 gives L = 9 * 4.92 / (4 * 0.65) = 17.0308 m.
    """
    below = suction_anchor_capacity(5.0, 17.02, 40.0)
    above = suction_anchor_capacity(5.0, 17.04, 40.0)
    assert below.governing_mechanism == "wall_pullout"
    assert above.governing_mechanism == "plug_uplift"
    at_swap = suction_anchor_capacity(5.0, 9 * 4.92 / 2.6, 40.0)
    assert at_swap.plug_uplift_capacity_kn == pytest.approx(
        at_swap.wall_pullout_capacity_kn, rel=1e-9)


@pytest.mark.parametrize("soil,limit_kn", [("sand", 90.0), ("stiff_clay", 90.0),
                                         ("soft_clay", 100 * 4.4482216152605)])
def test_bruce_cast_warns_beyond_its_own_curve(soil, limit_kn):
    at_limit = drag_anchor_capacity(limit_kn, soil, "bruce_cast")
    beyond = drag_anchor_capacity(limit_kn + 0.01, soil, "bruce_cast")
    assert not any("extrapolated" in note for note in at_limit.notes)
    assert any("extrapolated" in note for note in beyond.notes)


@pytest.mark.parametrize("model,soil", [
    (model, soil) for model, groups in DRAG_ANCHOR_POWER_LAW.items()
    for soil, group in [("soft_clay", "soft"), ("sand", "hard")]
    if groups[group] is not None
])
def test_every_drag_curve_carries_its_own_boundary(model, soil):
    from digitalmodel.geotechnical.anchors import DRAG_ANCHOR_SOIL_GROUP

    curve = DRAG_ANCHOR_POWER_LAW[model][DRAG_ANCHOR_SOIL_GROUP[soil]]
    at_limit = drag_anchor_capacity(curve.max_weight_kn, soil, model)
    beyond = drag_anchor_capacity(curve.max_weight_kn + 0.01, soil, model)
    assert not any("extrapolated" in note for note in at_limit.notes)
    assert any("extrapolated" in note for note in beyond.notes)


def test_stiff_clay_names_the_handbook_strength_limit():
    result = drag_anchor_capacity(50.0, "stiff_clay", "bruce_cast")
    assert any("very stiff to hard clay" in note for note in result.notes)
    assert not any("very stiff to hard clay" in note for note in
                   drag_anchor_capacity(50.0, "sand", "bruce_cast").notes)


def test_explorer_stops_bruce_cast_bars_beyond_the_curve():
    import importlib.util
    from pathlib import Path

    script = Path(__file__).resolve().parents[2] / "scripts/capabilities/build_anchor_holding_explorer.py"
    spec = importlib.util.spec_from_file_location("anchor_explorer", script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    study = module.build_study()
    for soil in ("sand", "stiff_clay"):
        points = study["series"][f"{soil}|bruce_cast"]
        assert all(point["h"] is not None for point in points if point["w"] <= 90.0)
        assert all(point["h"] is None for point in points if point["w"] > 90.0)
        assert all("extrapolated" in " ".join(point["notes"])
                   for point in points if point["w"] > 90.0)
    assert "beyond published curve" in module._HTML


def test_heavy_bruce_cast_in_sand_is_marked_extrapolated():
    result = drag_anchor_capacity(400.0, "sand", "bruce_cast")
    assert any("extrapolated" in note for note in result.notes)


@pytest.mark.parametrize("weight,has_dashes", [(85.0, False), (85.01, True)])
def test_bruce_cast_soft_clay_marks_the_dashed_curve(weight, has_dashes):
    result = drag_anchor_capacity(weight, "soft_clay", "bruce_cast")
    assert any("dashed" in note for note in result.notes) == has_dashes

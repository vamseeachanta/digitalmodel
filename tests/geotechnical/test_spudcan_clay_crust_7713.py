"""Stiff clay crust over soft clay spudcan screen (#7713).

Expected values are hand calculations written here from the weak-layer paper
(2015) equation 6 with 4*alpha = 3: q_net = min(N su_t, N su_b + 3 su_t h / D).
"""

import json
import math

import pytest

from digitalmodel.geotechnical.spudcan_clay_crust import (
    StiffOverSoftClay,
    clay_crust_screen,
    stiff_over_soft_clay_screen,
)

D = 12.0
AREA = math.pi / 4 * D * D


def profile(**overrides):
    values = dict(crust_thickness_m=3.0, su_crust_kpa=80.0, su_soft_kpa=15.0,
                  soft_bottom_m=24.0, crust_weight_kn_m3=7.0, soft_weight_kn_m3=6.0)
    values.update(overrides)
    return StiffOverSoftClay(**values)


def test_peak_by_inherited_factor_matches_hand_calculation():
    screen = clay_crust_screen(profile(), D, preload_kn=30000.0)
    method = screen["methods"]["punching_6.34"]
    expected = (6.34 * 15 + 3 * 80 * 3 / 12) * AREA  # 155.1 kPa net at mudline
    assert method["peak_load_kn"] == pytest.approx(expected, rel=1e-9)
    assert method["peak_tip_depth_m"] == pytest.approx(0.0)
    # Interface: 6.34*15 net plus 7*3 effective overburden.
    assert method["interface_load_kn"] == pytest.approx((6.34 * 15 + 21) * AREA, rel=1e-9)


def test_weak_layer_paper_factor_gives_spread_and_lower_peak_governs():
    screen = clay_crust_screen(profile(), D, preload_kn=30000.0)
    paper = screen["methods"]["punching_6.05"]
    assert paper["peak_load_kn"] == pytest.approx((6.05 * 15 + 60) * AREA, rel=1e-9)
    assert screen["governing_method"] == "punching_6.05"
    assert screen["spread_ratio"] == pytest.approx((6.34 * 15 + 60) / (6.05 * 15 + 60))
    assert screen["punch_through_flag"] is True
    assert screen["preload_to_peak_ratio"] == pytest.approx(
        30000.0 / paper["peak_load_kn"])
    for name in ("iso_19905_1_2016", "sname_5_5a_brown_meyerhof"):
        assert screen["methods"][name]["status"] == "not established"


def test_peak_at_branch_crossing_before_interface():
    screen = clay_crust_screen(profile(su_crust_kpa=40, su_soft_kpa=39.7), D, 30000)
    for factor, depth in ((6.05, 2.8185), (6.34, 2.8098)):
        method = screen["methods"][f"punching_{factor}"]
        # Eq. 6 branches meet at z = 3 - 12 N (40 - 39.7) / (3 * 40).
        assert method["peak_tip_depth_m"] == pytest.approx(depth)
        assert method["peak_load_kn"] == pytest.approx((factor * 40 + 7 * depth) * AREA)
        assert method["capacity_drop"] is True
    assert screen["punch_through_flag"] is True


def test_rising_crust_peaks_at_interface():
    screen = clay_crust_screen(profile(su_crust_kpa=24), D, 30000)
    assert screen["peak_tip_depth_m"] == 3
    assert screen["peak_load_kn"] == pytest.approx((6.05 * 15 + 7 * 3) * AREA)
    assert screen["punch_through_flag"] is False


def test_flat_punching_branch_has_no_drop():
    clay = profile(su_crust_kpa=32, su_soft_kpa=10, crust_weight_kn_m3=8)
    screen = clay_crust_screen(clay, D, 30000)
    assert screen["peak_load_kn"] == pytest.approx(84.5 * AREA)
    assert screen["methods"]["punching_6.05"]["capacity_drop"] is False
    assert screen["punch_through_flag"] is False


@pytest.mark.parametrize("depths", ["", {}, True, 1.0])
def test_screen_rejects_non_list_depths(depths):
    with pytest.raises(ValueError, match="depths_m"):
        stiff_over_soft_clay_screen(**vars(profile()), diameter_m=D, preload_kn=30000,
                                    depths_m=depths)


def test_preload_below_peak_is_not_flagged():
    screen = clay_crust_screen(profile(), D, preload_kn=10000.0)
    assert screen["punch_through_flag"] is False
    assert screen["punch_through_margin_kn"] == pytest.approx(
        (6.05 * 15 + 60) * AREA - 10000.0)


def test_cone_factor_scales_crust_strength_and_is_reported():
    screen = clay_crust_screen(profile(crust_cone_factor=1.7), D, preload_kn=30000.0)
    corrected = 80 * 1.7
    assert screen["methods"]["punching_6.34"]["peak_load_kn"] == pytest.approx(
        (6.34 * 15 + 3 * corrected * 3 / 12) * AREA, rel=1e-9)
    assert screen["assumptions"]["crust_cone_factor"] == 1.7
    assert screen["assumptions"]["su_crust_used_kpa"] == pytest.approx(corrected)


def test_cone_factor_outside_stated_range_warns():
    screen = clay_crust_screen(profile(crust_cone_factor=2.5), D, preload_kn=30000.0)
    assert any("cone factor" in w for w in screen["warnings"])


def test_crust_not_stronger_than_soft_clay_is_rejected():
    with pytest.raises(ValueError, match="stronger"):
        profile(su_crust_kpa=10.0).validate()


def test_mcp_function_is_json_ready_and_names_mitigations():
    result = stiff_over_soft_clay_screen(
        diameter_m=D, crust_thickness_m=3.0, su_crust_kpa=80.0, su_soft_kpa=15.0,
        soft_bottom_m=24.0, crust_weight_kn_m3=7.0, soft_weight_kn_m3=6.0,
        preload_kn=30000.0)
    json.dumps(result, allow_nan=False)
    assert result["tool"] == "spudcan_clay_crust_punch_through"
    assert "perforation" in result["mitigation_note"]
    assert "assumed" in result["mitigation_note"].lower()
    assert "outside" not in result["mitigation_note"]
    assert result["curve"][0]["tip_depth_m"] == 0.0


def test_mcp_function_rejects_text_input():
    with pytest.raises(ValueError, match="su_crust_kpa"):
        stiff_over_soft_clay_screen(
            diameter_m=D, crust_thickness_m=3.0, su_crust_kpa="80", su_soft_kpa=15.0,
            soft_bottom_m=24.0, crust_weight_kn_m3=7.0, soft_weight_kn_m3=6.0,
            preload_kn=30000.0)


def test_inherited_factor_matches_layered_envelope():
    from digitalmodel.geotechnical.spudcan import (
        LayeredProfile, SoilLayer, Spudcan, penetration_curve)
    layered = LayeredProfile((SoilLayer("clay", 0, 3, 7, su_kpa=80),
                              SoilLayer("clay", 3, 24, 6, su_kpa=15)))
    curve = penetration_curve(layered, Spudcan(diameter_m=D), [0.0, 1.5, 3.0, 10.0])
    screen = clay_crust_screen(profile(), D, 30000.0, depths_m=[0.0, 1.5, 3.0, 10.0])
    ours = {p["tip_depth_m"]: p["load_kn"]
            for p in screen["methods"]["punching_6.34"]["curve"]}
    for point in curve.points:
        if point.depth_m in ours:
            assert ours[point.depth_m] == pytest.approx(point.load_kn, rel=1e-9)
    assert curve.peak.load_kn == pytest.approx(
        screen["methods"]["punching_6.34"]["peak_load_kn"], rel=1e-9)


@pytest.mark.parametrize("diameter,depth,factor", [
    (10, math.nan, 6.34), (10, -1, 6.34), (10, 25, 6.34),
    (0, 1, 6.34), (10, 1, 0), (10, 1, math.nan),
])
def test_direct_net_pressure_inputs(diameter, depth, factor):
    from digitalmodel.geotechnical.spudcan_clay_crust import net_pressure_kpa

    with pytest.raises(ValueError):
        net_pressure_kpa(StiffOverSoftClay(2, 60, 10, 20, 8, 6), diameter, depth, factor)


@pytest.mark.parametrize("depth", [-1, True, 25, math.nan])
def test_overburden_stays_inside_profile(depth):
    soil = StiffOverSoftClay(2, 60, 10, 20, 8, 6)
    assert soil.overburden_kpa(20) == 124
    with pytest.raises(ValueError):
        soil.overburden_kpa(depth)

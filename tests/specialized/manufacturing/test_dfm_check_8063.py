"""Design-for-manufacture feature check (issue #8063 item 2).

Limits are the Protolabs design-guideline values cited in the module.
"""

from __future__ import annotations

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.specialized.manufacturing.dfm_check import (
    SCREENING_NOTICE,
    cad_feature_feasibility_check,
)


def _rules(result):
    return [v["rule"] for v in result["violations"]]


def test_sheet_metal_clean_part_has_no_violations():
    feats = [
        {"type": "hole", "diameter": 1.5, "thickness": 1.5, "edge_distance": 3.175},
        {"type": "flange", "length": 6.0, "thickness": 1.5},  # 4 t on the limit
        {"type": "notch", "width": 1.5, "length": 7.5, "thickness": 1.5},
        {"type": "tab", "width": 3.2, "length": 16.0, "thickness": 1.5},
    ]
    r = cad_feature_feasibility_check(feats, "sheet_metal")
    assert r["violations"] == []
    assert r["feasible"] is True
    assert r["screening_notice"] == SCREENING_NOTICE
    assert r["review"] == {}


def test_sheet_metal_limits_values():
    feats = [
        {"type": "hole", "diameter": 1.0, "thickness": 1.2, "edge_distance": 3.0},
        {"type": "flange", "length": 4.7, "thickness": 1.2},
        {"type": "notch", "width": 1.0, "length": 5.1, "thickness": 0.8},
        {"type": "tab", "width": 3.0, "length": 20.0, "thickness": 0.8},
    ]
    r = cad_feature_feasibility_check(feats, "sheet_metal")
    by_rule = {v["rule"]: v for v in r["violations"]}
    assert by_rule["hole_diameter_min"]["limit"] == pytest.approx(1.2)
    assert by_rule["hole_edge_distance_min"]["limit"] == pytest.approx(3.175)
    assert by_rule["flange_length_min"]["limit"] == pytest.approx(4.8)
    assert by_rule["notch_width_min"]["limit"] == pytest.approx(1.016)  # max(t, 1.016)
    assert by_rule["notch_length_max"]["limit"] == pytest.approx(5.0)
    assert by_rule["tab_width_min"]["limit"] == pytest.approx(3.2)  # max(2t, 3.200)
    assert by_rule["tab_length_max"]["limit"] == pytest.approx(15.0)
    assert by_rule["flange_length_min"]["severity"] == "error"
    assert by_rule["hole_diameter_min"]["severity"] == "warning"
    assert all(v["source"] for v in r["violations"])
    assert r["feasible"] is False


def test_sheet_metal_thin_edge_boundary_counts_as_thin():
    # 0.914 mm "or thinner" takes the 1.574 mm edge distance
    hole = {"type": "hole", "diameter": 1.0, "thickness": 0.914, "edge_distance": 1.574}
    assert cad_feature_feasibility_check([hole], "sheet_metal")["violations"] == []
    hole["thickness"] = 0.915
    assert _rules(cad_feature_feasibility_check([hole], "sheet_metal")) == [
        "hole_edge_distance_min"
    ]


def test_flange_on_limit_built_from_decimals():
    t = 0.1 * 7  # 0.7000000000000001, inside the 0.609 to 6.35 mm stock range
    feat = {"type": "flange", "length": 2.8, "thickness": t}  # 4 t = 2.8000000000000003
    assert cad_feature_feasibility_check([feat], "sheet_metal")["violations"] == []


def test_injection_moulding_wall_draft_rib():
    feats = [
        {"type": "wall", "thickness": 0.045 * 25.4, "material": "ABS"},  # range edge
        {"type": "wall", "thickness": 4.0, "material": "abs"},
        {"type": "draft", "angle_deg": 0.4},
        {"type": "draft", "angle_deg": 2.0, "texture": "heavy"},
        {"type": "rib", "thickness": 1.5, "wall_thickness": 2.0},
    ]
    r = cad_feature_feasibility_check(feats, "injection_moulding")
    got = [(v["feature"], v["rule"], v["limit"]) for v in r["violations"]]
    assert got == [
        (1, "wall_thickness_max", pytest.approx(0.140 * 25.4)),
        (2, "draft_angle_min", 0.5),
        (3, "draft_angle_min", 5.0),
        (4, "rib_ratio_max", 0.6),
    ]
    assert [v["severity"] for v in r["violations"]] == ["warning", "warning", "error", "warning"]
    assert r["feasible"] is False


def test_unknown_material_reported_not_guessed():
    r = cad_feature_feasibility_check(
        [{"type": "wall", "thickness": 2.0, "material": "PEEK"}], "injection_moulding"
    )
    assert r["violations"] == []
    assert "PEEK" in r["not_checked"][0]
    assert r["feasible"] is None


def test_machining_hole_and_wall():
    feats = [
        {"type": "hole", "diameter": 5.0, "depth": 30.0},  # 6 d on the limit
        {"type": "hole", "diameter": np.int32(5), "depth": np.int32(31)},
        {"type": "wall", "thickness": 0.4},
        {"type": "pocket", "depth": 52.0},
    ]
    r = cad_feature_feasibility_check(feats, "machining")
    assert [(v["feature"], v["rule"]) for v in r["violations"]] == [
        (1, "hole_depth_ratio_max"),
        (2, "feature_thickness_min"),
        (3, "feature_depth_max"),
    ]


@pytest.mark.parametrize(
    "bad",
    [math.nan, math.inf, None, True, np.bool_(True), "1.5", 1 + 0j,
     dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked, -1.0, np.float64("nan"),
     np.timedelta64(1, "D"), np.datetime64("2026-01-01"), "abc", np.bool_(False)],
)
def test_refuses_bad_values_on_every_input(bad):
    for feat, process in [
        ({"type": "hole", "diameter": bad, "thickness": 1.0}, "sheet_metal"),
        ({"type": "hole", "diameter": 1.0, "thickness": bad}, "sheet_metal"),
        ({"type": "hole", "diameter": 1, "thickness": 1, "edge_distance": bad}, "sheet_metal"),
        ({"type": "draft", "angle_deg": bad}, "injection_moulding"),
        ({"type": "rib", "thickness": 1.0, "wall_thickness": bad}, "injection_moulding"),
        ({"type": "hole", "diameter": 5.0, "depth": bad}, "machining"),
        ({"type": "hole", "diameter": bad, "depth": 5.0}, "machining"),
        ({"type": "flange", "length": bad, "thickness": 1.0}, "sheet_metal"),
        ({"type": "flange", "length": 4.0, "thickness": bad}, "sheet_metal"),
        ({"type": "tab", "width": bad, "length": 4.0, "thickness": 1.0}, "sheet_metal"),
        ({"type": "notch", "width": 2.0, "length": bad, "thickness": 1.0}, "sheet_metal"),
        ({"type": "wall", "thickness": bad, "material": "abs"}, "injection_moulding"),
        ({"type": "boss", "thickness": bad, "wall_thickness": 2.0}, "injection_moulding"),
        ({"type": "wall", "thickness": bad}, "machining"),
        ({"type": "pocket", "depth": bad}, "machining"),
    ]:
        with pytest.raises((TypeError, ValueError)):
            cad_feature_feasibility_check([feat], process)


def test_zero_length_refused_zero_draft_flagged():
    with pytest.raises(ValueError):
        cad_feature_feasibility_check([{"type": "wall", "thickness": 0.0}], "machining")
    r = cad_feature_feasibility_check([{"type": "draft", "angle_deg": 0}], "injection_moulding")
    assert _rules(r) == ["draft_angle_min"]


def test_refuses_missing_field_unknown_type_and_process():
    with pytest.raises(ValueError, match="thickness"):
        cad_feature_feasibility_check([{"type": "flange", "length": 5.0}], "sheet_metal")
    with pytest.raises(ValueError, match="type"):
        cad_feature_feasibility_check([{"type": "boss"}], "sheet_metal")
    with pytest.raises(ValueError, match="process"):
        cad_feature_feasibility_check([], "casting")
    with pytest.raises(TypeError):
        cad_feature_feasibility_check("hole", "machining")
    with pytest.raises(TypeError):
        cad_feature_feasibility_check([{"type": "draft", "angle_deg": 1, "texture": 3}],
                                      "injection_moulding")


# Follow-up to #8120 (the second reader's after-merge read), points 1 to 7.


def _one(feats, process):
    r = cad_feature_feasibility_check(feats, process)
    return [(v["feature"], v["rule"], v["limit"], v["severity"]) for v in r["violations"]], r


def test_point1_textured_draft_below_required_angle_is_an_error():
    # "3 degrees is required for light texture (PM-T1)", "5 or more ... heavy (PM-T2)"
    got, r = _one([{"type": "draft", "texture": "heavy", "angle_deg": 2}], "injection_moulding")
    assert got == [(0, "draft_angle_min", 5.0, "error")]
    assert r["feasible"] is False
    got, r = _one([{"type": "draft", "texture": "light", "angle_deg": np.int64(2)}],
                  "injection_moulding")
    assert got == [(0, "draft_angle_min", 3.0, "error")]
    assert r["feasible"] is False
    ok = [{"type": "draft", "texture": "light", "angle_deg": 3.0},
          {"type": "draft", "texture": "heavy", "angle_deg": 5}]
    assert cad_feature_feasibility_check(ok, "injection_moulding")["violations"] == []
    # 0.5 degrees "strongly advised" and 3 degrees "minimum for a shutoff" stay warnings
    got, r = _one([{"type": "draft", "angle_deg": 0.4},
                   {"type": "draft", "texture": "shutoff", "angle_deg": 2.0}], "injection_moulding")
    assert [g[3] for g in got] == ["warning", "warning"]
    assert r["feasible"] is True


def test_point2_sheet_stock_outside_range_is_an_error():
    # "ranges from 0.024 in. (0.609mm) to 0.250 in. (6.35mm)"
    got, r = _one([{"type": "flange", "length": 1.2, "thickness": 0.3}], "sheet_metal")
    assert got == [(0, "sheet_thickness_min", 0.609, "error")]
    assert r["feasible"] is False
    got, r = _one([{"type": "flange", "length": 28.0, "thickness": 7.0}], "sheet_metal")
    assert got == [(0, "sheet_thickness_max", pytest.approx(6.35), "error")]
    assert r["feasible"] is False
    for t in (0.609, 0.024 * 25.4, 6.35, 0.250 * 25.4, np.int64(2)):
        feat = {"type": "flange", "length": 4 * float(t), "thickness": t}
        assert cad_feature_feasibility_check([feat], "sheet_metal")["violations"] == [], t
    for t in (0.608, 6.36):
        got, _ = _one([{"type": "flange", "length": 30.0, "thickness": t}], "sheet_metal")
        assert [g[1] for g in got] in (["sheet_thickness_min"], ["sheet_thickness_max"]), t


def test_point2_mixed_stock_in_one_part_is_an_error():
    # "the part must maintain uniform wall thickness"; each flange meets 4 t alone
    feats = [{"type": "flange", "length": 4.0, "thickness": 1.0},
             {"type": "flange", "length": 6.0, "thickness": 1.5}]
    got, r = _one(feats, "sheet_metal")
    assert got == [(1, "sheet_thickness_uniform", 1.0, "error")]
    assert r["violations"][0]["value"] == 1.5
    assert r["feasible"] is False
    same = [{"type": "flange", "length": 4.0, "thickness": 1.0},
            {"type": "hole", "diameter": 1.0, "thickness": np.int32(1)}]
    assert cad_feature_feasibility_check(same, "sheet_metal")["violations"] == []


@pytest.mark.parametrize("t, edge", [
    (0.9144, 1.5748),              # inches converted at 25.4 mm/in
    (0.036 * 25.4, 0.062 * 25.4),  # the same, as computed floats
    (0.914, 1.574),                # the page's rounded mm figures
])
def test_point3_thin_sheet_boundary_in_both_unit_representations(t, edge):
    hole = {"type": "hole", "diameter": 1.0, "thickness": t, "edge_distance": edge}
    assert cad_feature_feasibility_check([hole], "sheet_metal")["violations"] == []


def test_point3_just_above_the_inch_boundary_takes_the_thick_clearance():
    hole = {"type": "hole", "diameter": 1.0, "thickness": 0.9145, "edge_distance": 1.5748}
    got, _ = _one([hole], "sheet_metal")
    assert got == [(0, "hole_edge_distance_min", pytest.approx(3.175), "warning")]


@pytest.mark.parametrize("typ", ["rib", "boss"])
def test_point4_thin_rib_and_boss_warned_below_40_percent(typ):
    # "no less than 40 to 60 percent that of adjacent walls"; 0.5 / 2 = 0.25
    got, r = _one([{"type": typ, "thickness": 0.5, "wall_thickness": 2}], "injection_moulding")
    assert got == [(0, f"{typ}_ratio_min", 0.4, "warning")]
    assert r["violations"][0]["value"] == pytest.approx(0.25)
    for thickness in (0.8, 1.2, np.int64(1)):  # 0.4, 0.6 and 0.5 of 2 mm
        feat = {"type": typ, "thickness": thickness, "wall_thickness": 2.0}
        assert cad_feature_feasibility_check([feat], "injection_moulding")["violations"] == []
    got, _ = _one([{"type": typ, "thickness": 0.79, "wall_thickness": 2.0}], "injection_moulding")
    assert [g[1] for g in got] == [f"{typ}_ratio_min"]  # 0.395


@pytest.mark.parametrize("name", ["Long-fiber reinforced plastics", "long-fiber reinforced"])
def test_point5_chart_name_of_long_fiber_plastic_is_checked(name):
    # chart row "0.075 in. - 1.000 in."; 0.075 x 25.4 = 1.905 mm, 1.000 x 25.4 = 25.4 mm
    got, r = _one([{"type": "wall", "thickness": 1.0, "material": name}], "injection_moulding")
    assert got == [(0, "wall_thickness_min", pytest.approx(1.905), "warning")]
    assert r["not_checked"] == []
    got, _ = _one([{"type": "wall", "thickness": 26.0, "material": name}], "injection_moulding")
    assert got == [(0, "wall_thickness_max", pytest.approx(25.4), "warning")]


def test_point6_hole_deeper_than_one_side_reach_is_warned():
    # "Maximum depth that can be milled is 2 in. (50.8mm) from either side"; 60 / 10 = 6
    got, r = _one([{"type": "hole", "diameter": 10.0, "depth": 60.0}], "machining")
    assert got == [(0, "hole_depth_one_side_max", pytest.approx(50.8), "warning")]
    assert r["violations"][0]["basis"] == "published"
    assert "cnc-milling/design-guidelines" in r["violations"][0]["source"]
    for depth in (50.8, np.int64(50), 2 * 25.4):
        feat = {"type": "hole", "diameter": 10.0, "depth": depth}
        assert cad_feature_feasibility_check([feat], "machining")["violations"] == []


def test_point6_six_diameter_cutoff_is_marked_assumed():
    r = cad_feature_feasibility_check([{"type": "hole", "diameter": 5, "depth": 31}], "machining")
    assert [(v["rule"], v["basis"]) for v in r["violations"]] == [
        ("hole_depth_ratio_max", "assumed")]


def test_point7_empty_input_refused():
    for process in ("machining", "sheet_metal", "injection_moulding"):
        for empty in ([], ()):
            with pytest.raises(ValueError, match="at least one"):
                cad_feature_feasibility_check(empty, process)


def test_point7_nothing_checked_is_undetermined_not_feasible():
    # a fully missing material column: no wall range, so no assessment
    r = cad_feature_feasibility_check([{"type": "wall", "thickness": 2}], "injection_moulding")
    assert r["feasible"] is None
    assert r["violations"] == []
    assert r["not_checked"] == ["feature 0: no wall range held for None"]
    # a checked error still decides the part
    feats = [{"type": "wall", "thickness": 2},
             {"type": "draft", "texture": "heavy", "angle_deg": 1.0}]
    r = cad_feature_feasibility_check(feats, "injection_moulding")
    assert r["feasible"] is False
    assert len(r["not_checked"]) == 1

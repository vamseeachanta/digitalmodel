"""Design-for-manufacture feature check (issue #8063 item 2).

Sources are the Protolabs guidelines and text-to-cad rules cited in the module.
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
    t = 0.1 * 3  # 0.30000000000000004
    feat = {"type": "flange", "length": 1.2, "thickness": t}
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


def test_unknown_material_reported_not_guessed():
    r = cad_feature_feasibility_check(
        [{"type": "wall", "thickness": 2.0, "material": "PEEK"}], "injection_moulding"
    )
    assert r["violations"] == []
    assert "PEEK" in r["not_checked"][0]
    assert r["feasible"] is False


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
     dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked, -1.0],
)
def test_refuses_bad_values_on_every_input(bad):
    for feat, process in [
        ({"type": "hole", "diameter": bad, "thickness": 1.0}, "sheet_metal"),
        ({"type": "hole", "diameter": 1.0, "thickness": bad}, "sheet_metal"),
        ({"type": "hole", "diameter": 1, "thickness": 1, "edge_distance": bad}, "sheet_metal"),
        ({"type": "draft", "angle_deg": bad}, "injection_moulding"),
        ({"type": "rib", "thickness": 1.0, "wall_thickness": bad}, "injection_moulding"),
        ({"type": "hole", "diameter": 5.0, "depth": bad}, "machining"),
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


# Public text-to-cad revision 505e299a1bfe, tests/python/packages/cad/
# test_dfm_sheet.py L1217-1229 and test_dfm_cnc_features.py L394-407.
def test_published_hole_clearance_uses_edge_to_tangent_and_local_stock():
    # Bend tangent at 40, hole centre at 34.5, diameter 5:
    # 40 - 34.5 - 5/2 = 3 mm. On 3.000 mm stock, 2t = 6 mm.
    hole = {"type": "hole", "diameter": 5, "thickness": 3, "bend_tangent_distance": 3}
    result = cad_feature_feasibility_check([dict(hole, thickness=1), hole], "sheet_metal")
    assert result["feasible"] is False
    (v,) = result["violations"]
    assert (v["feature"], v["rule"], v["severity"]) == (1, "hole_to_bend_min", "error")
    assert (v["value"], v["limit"], v["margin_mm"]) == (3, 6, -3)
    assert "2026-11-10" in v["source"] and "sheet.hole_to_bend" in v["source"]
    assert "sheet.py#L283-L286" in v["source"]


def test_published_pocket_uses_smallest_available_end_mill():
    # Of 3 and 6 mm cutters the smaller leaves a 3/2 = 1.5 mm minimum
    # vertical radius. Each of four 1 mm corners is short by 0.5 mm.
    corner = {"type": "pocket", "depth": 4, "corner_radius": 1, "tool_diameter": 3}
    result = cad_feature_feasibility_check([corner] * 4, "machining")
    assert result["feasible"] is False
    assert [v["feature"] for v in result["violations"]] == list(range(4))
    for v in result["violations"]:
        assert (v["rule"], v["severity"]) == ("pocket_corner_radius_min", "error")
        assert (v["value"], v["limit"], v["margin_mm"]) == (1, 1.5, -0.5)
        assert "2026-11-19" in v["source"] and "cnc.internal_corner_radius" in v["source"]
        assert "cnc.py#L230-L235" in v["source"]
    assert result["review"] == {} and result["screening_notice"] == SCREENING_NOTICE


@pytest.mark.parametrize("process,feature,field,limit", [
    ("sheet_metal", {"type": "hole", "diameter": 4, "thickness": 1.5},
     "bend_tangent_distance", 3.0),
    ("machining", {"type": "pocket", "depth": 8, "tool_diameter": 5},
     "corner_radius", 2.5),
])
def test_clearance_boundary_has_no_pass_band(process, feature, field, limit):
    for value in (0, math.nextafter(limit, 0), limit, math.nextafter(limit, math.inf)):
        r = cad_feature_feasibility_check([{**feature, field: value}], process)
        assert r["feasible"] is (value >= limit)
        assert len(r["violations"]) == int(value < limit)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, None, True, np.bool_(False),
                                 "1", -1, 1 + 0j, np.ma.masked])
def test_clearance_inputs_refuse_invalid_scalars(bad):
    hole = {"type": "hole", "diameter": 4, "thickness": 1}
    pocket = {"type": "pocket", "depth": 4}
    for process, feat, field in [
        ("sheet_metal", dict(hole, bend_tangent_distance=bad), "bend_tangent_distance"),
        ("machining", dict(pocket, corner_radius=bad, tool_diameter=3), "corner_radius"),
        ("machining", dict(pocket, corner_radius=1, tool_diameter=bad), "tool_diameter"),
    ]:
        with pytest.raises((TypeError, ValueError), match=field):
            cad_feature_feasibility_check([feat], process)


@pytest.mark.parametrize("fields", [
    {"corner_radius": 2}, {"tool_diameter": 4},
    {"corner_radius": 1, "tool_diameter": 0},
    {"corner_radius": 1, "tool_diameter": math.ulp(0.0)},
    {"corner_radius": 2 * math.ulp(0.0), "tool_diameter": 5 * math.ulp(0.0)},
    {"bend_tangent_distance": 2}, {"corner_raduis": 1},
])
def test_incomplete_misplaced_or_unrepresentable_dimensions_refused(fields):
    with pytest.raises(ValueError):
        cad_feature_feasibility_check([{"type": "pocket", "depth": 5, **fields}], "machining")


def test_empty_or_overflowing_screen_cannot_pass():
    with pytest.raises(ValueError):
        cad_feature_feasibility_check([], "sheet_metal")
    with pytest.raises(ValueError):
        cad_feature_feasibility_check(
            [{"type": "hole", "diameter": 1e308, "thickness": 1e308,
              "bend_tangent_distance": 1e308}], "sheet_metal"
        )


def test_module_doc_names_exactly_the_error_rules_and_draft_is_advisory():
    """Review round 2: the public description must match which rules fail."""
    import digitalmodel.specialized.manufacturing.dfm_check as mod

    cases = {
        "sheet_metal": [
            {"type": "hole", "diameter": 1, "thickness": 3, "edge_distance": 1,
             "bend_tangent_distance": 0},
            {"type": "flange", "length": 1, "thickness": 3},
            {"type": "notch", "width": 1, "length": 9, "thickness": 3},
            {"type": "tab", "width": 1, "length": 9, "thickness": 3},
        ],
        "injection_moulding": [
            {"type": "wall", "thickness": 0.1, "material": "abs"},
            {"type": "draft", "angle_deg": 2, "texture": "heavy"},
            {"type": "rib", "thickness": 2, "wall_thickness": 2},
            {"type": "boss", "thickness": 2, "wall_thickness": 2},
        ],
        "machining": [
            {"type": "hole", "diameter": 1, "depth": 9},
            {"type": "wall", "thickness": 0.1},
            {"type": "pocket", "depth": 60, "corner_radius": 0, "tool_diameter": 3},
        ],
    }
    severity = {}
    for process, feats in cases.items():
        for v in cad_feature_feasibility_check(feats, process)["violations"]:
            severity[v["rule"]] = v["severity"]
    errors = {r for r, s in severity.items() if s == "error"}
    assert errors == {"flange_length_min", "notch_width_min", "notch_length_max",
                      "tab_width_min", "tab_length_max", "hole_to_bend_min",
                      "pocket_corner_radius_min"}
    doc = " ".join(mod.__doc__.split())
    assert "Errors come only from the sheet flange length, notch and tab width and length, " \
           "and the two clearance checks." in doc
    assert "Required limits" not in doc
    assert "draft below its texture minimum stays advisory" in doc
    heavy = cad_feature_feasibility_check(
        [{"type": "draft", "angle_deg": 2, "texture": "heavy"}], "injection_moulding")
    assert heavy["feasible"] is True
    assert [(v["severity"], v["limit"]) for v in heavy["violations"]] == [("warning", 5.0)]

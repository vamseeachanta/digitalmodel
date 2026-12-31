"""Mudmat V-H-M envelope and case matrix (#7319, slice 1)."""
import math

import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.mudmat_vhm import (
    CASE_KEYS,
    evaluate_case,
    expand_cases,
    vh_envelope,
)

BASE = {"width_b_m": 5.0, "length_l_m": 5.0, "embedment_depth_m": 0.0}
CLAY = {"name": "uniform-clay", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
        "undrained_shear_strength_kpa": 20.0}
SAND = {"name": "medium-sand", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "drained", "submerged_unit_weight_kn_m3": 9.0, "friction_angle_deg": 30.0}


def test_undrained_envelope_matches_closed_form():
    # Undrained, M = 0, no embedment: V_max(H) = A su Nc sc ic(H), Nc = 2 + pi,
    # sc = 1 + 0.2 B/L, ic = 0.5 + 0.5 sqrt(1 - H / (A su)); H_max = A su.
    points = vh_envelope(BASE, CLAY, moment_knm=0.0, n_points=6)
    area, su = 25.0, 20.0
    assert points[0]["horizontal_kn"] == 0.0
    assert points[-1]["horizontal_kn"] == pytest.approx(area * su, rel=1e-12)
    for point in points:
        ic = 0.5 + 0.5 * math.sqrt(max(1.0 - point["horizontal_kn"] / (area * su), 0.0))
        expected = area * su * (2.0 + math.pi) * 1.2 * ic
        assert point["vertical_kn"] == pytest.approx(expected, rel=1e-6)


def test_envelope_points_are_on_the_failure_surface():
    for soil in (CLAY, SAND):
        for point in vh_envelope(BASE, soil, moment_knm=200.0, n_points=5)[:-1]:
            result = mudmat_bearing_capacity(
                **BASE, condition=soil["condition"],
                submerged_unit_weight_kn_m3=soil["submerged_unit_weight_kn_m3"],
                vertical_load_kn=point["vertical_kn"], moment_knm=200.0,
                horizontal_load_kn=point["horizontal_kn"],
                undrained_shear_strength_kpa=soil.get("undrained_shear_strength_kpa"),
                friction_angle_deg=soil.get("friction_angle_deg"))
            assert result.vertical_capacity_kn == pytest.approx(point["vertical_kn"], rel=1e-6)


def test_envelope_shrinks_with_moment_and_horizontal_load():
    free = vh_envelope(BASE, CLAY, moment_knm=0.0, n_points=5)
    with_moment = vh_envelope(BASE, CLAY, moment_knm=500.0, n_points=5)
    assert with_moment[0]["vertical_kn"] < free[0]["vertical_kn"]
    values = [p["vertical_kn"] for p in free]
    assert values == sorted(values, reverse=True)


def test_case_matrix_count_and_keys():
    loads = [{"name": "operating", "vertical_kn": 800.0, "horizontal_kn": 50.0, "moment_knm": 100.0},
             {"name": "storm", "vertical_kn": 800.0, "horizontal_kn": 150.0, "moment_knm": 400.0}]
    cases = expand_cases(widths_m=[4.0, 5.0, 6.0], lengths_m=[6.0, 8.0], embedments_m=[0.0, 0.3],
                         soil_profiles=[CLAY, SAND], load_cases=loads)
    assert len(cases) == 3 * 2 * 2 * 2 * 2 == 48
    assert len({c["case_id"] for c in cases}) == 48
    for case in cases:
        assert set(case) >= set(CASE_KEYS)
        result = evaluate_case(case)
        assert result["status"] in {"pass", "fail"}
        assert result["eccentricity_ratio"] == pytest.approx(
            case["load_case"]["moment_knm"] / case["load_case"]["vertical_kn"]
            / case["geometry"]["width_b_m"], rel=1e-12)


def test_evaluate_case_utilisation_hand_check():
    case = expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0], soil_profiles=[CLAY],
                        load_cases=[{"name": "v", "vertical_kn": 1000.0, "horizontal_kn": 0.0,
                                     "moment_knm": 0.0}])[0]
    result = evaluate_case(case)
    capacity = 25.0 * 20.0 * (2.0 + math.pi) * 1.2
    assert result["bearing_utilisation"] == pytest.approx(1000.0 / capacity, rel=1e-12)
    assert result["sliding_utilisation"] == 0.0
    assert result["status"] == "pass"


def test_overturning_case_reports_fail():
    case = expand_cases(widths_m=[4.0], lengths_m=[6.0], embedments_m=[0.0], soil_profiles=[CLAY],
                        load_cases=[{"name": "ot", "vertical_kn": 100.0, "horizontal_kn": 0.0,
                                     "moment_knm": 250.0}])[0]
    result = evaluate_case(case)
    assert result["status"] == "fail" and "overturn" in result["governing"]


@pytest.mark.parametrize("bad", [[], [0.0], [-2.0], [float("inf")]])
def test_expand_rejects_bad_ranges(bad):
    with pytest.raises(ValueError):
        expand_cases(widths_m=bad, lengths_m=[6.0], embedments_m=[0.0], soil_profiles=[CLAY],
                     load_cases=[{"name": "v", "vertical_kn": 1.0, "horizontal_kn": 0.0,
                                  "moment_knm": 0.0}])


# Two-way eccentricity (#7319, slice: envelope and case matrix).

def _two_way_square_v_max(moment_each_knm):
    # Square 5 m clay base, H = 0, M on both axes: B' = L' = 5 - 2 M / V, sc = 1.2,
    # V = B'^2 su Nc sc. Solved here by bisection on V, independent of the module.
    def residual(v):
        side = 5.0 - 2.0 * moment_each_knm / v
        return side * side * 20.0 * (2.0 + math.pi) * 1.2 - v if side > 0 else -v
    low, high = 1.0, 25.0 * 20.0 * (2.0 + math.pi) * 1.2
    for _ in range(200):
        middle = 0.5 * (low + high)
        low, high = (middle, high) if residual(middle) > 0 else (low, middle)
    return low


def test_two_way_envelope_matches_closed_form_at_zero_h():
    points = vh_envelope(BASE, CLAY, moment_knm=300.0, moment_other_axis_knm=300.0, n_points=3)
    assert points[0]["vertical_kn"] == pytest.approx(_two_way_square_v_max(300.0), rel=1e-6)


def test_two_way_envelope_is_symmetric_and_smaller_than_one_way():
    one_way = vh_envelope(BASE, CLAY, moment_knm=300.0, n_points=4)
    swapped = vh_envelope(BASE, CLAY, moment_knm=0.0, moment_other_axis_knm=300.0, n_points=4)
    two_way = vh_envelope(BASE, CLAY, moment_knm=300.0, moment_other_axis_knm=300.0, n_points=4)
    for a, b in zip(one_way, swapped):
        assert b["vertical_kn"] == pytest.approx(a["vertical_kn"], rel=1e-9)
    assert two_way[0]["vertical_kn"] < one_way[0]["vertical_kn"]


def test_two_way_envelope_points_are_on_the_failure_surface():
    for point in vh_envelope(BASE, SAND, moment_knm=200.0, moment_other_axis_knm=100.0,
                             n_points=4)[:-1]:
        result = mudmat_bearing_capacity(
            **BASE, condition="drained", submerged_unit_weight_kn_m3=9.0,
            vertical_load_kn=point["vertical_kn"], moment_knm=200.0,
            moment_other_axis_knm=100.0, horizontal_load_kn=point["horizontal_kn"],
            friction_angle_deg=30.0)
        assert result.vertical_capacity_kn == pytest.approx(point["vertical_kn"], rel=1e-6)


def test_two_way_case_hand_check():
    # B' = 5 - 2(500/1000) = 4.0 m, L' = 5 - 2(250/1000) = 4.5 m, A' = 18 m2,
    # sc = 1 + 0.2 (4.0 / 4.5); V_ult = A' su Nc sc.
    case = expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0], soil_profiles=[CLAY],
                        load_cases=[{"name": "biaxial", "vertical_kn": 1000.0,
                                     "horizontal_kn": 0.0, "moment_knm": 500.0,
                                     "moment_other_axis_knm": 250.0}])[0]
    result = evaluate_case(case)
    capacity = 18.0 * 20.0 * (2.0 + math.pi) * (1.0 + 0.2 * 4.0 / 4.5)
    assert result["bearing_utilisation"] == pytest.approx(1000.0 / capacity, rel=1e-12)
    assert result["eccentricity_ratio"] == pytest.approx(0.1, rel=1e-12)
    assert result["eccentricity_ratio_l"] == pytest.approx(0.05, rel=1e-12)


def test_overturning_about_the_other_axis_names_l():
    case = expand_cases(widths_m=[4.0], lengths_m=[6.0], embedments_m=[0.0], soil_profiles=[CLAY],
                        load_cases=[{"name": "ot-l", "vertical_kn": 100.0, "horizontal_kn": 0.0,
                                     "moment_knm": 0.0, "moment_other_axis_knm": 350.0}])[0]
    result = evaluate_case(case)
    assert result["status"] == "fail" and result["governing"] == "overturning: L - 2e <= 0"


def test_one_way_cases_keep_zero_other_axis_ratio():
    case = expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0], soil_profiles=[CLAY],
                        load_cases=[{"name": "v", "vertical_kn": 1000.0, "horizontal_kn": 0.0,
                                     "moment_knm": 0.0}])[0]
    assert evaluate_case(case)["eccentricity_ratio_l"] == 0.0


def test_expand_rejects_non_finite_other_axis_moment():
    with pytest.raises(ValueError, match="moment_other_axis_knm"):
        expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0], soil_profiles=[CLAY],
                     load_cases=[{"name": "v", "vertical_kn": 1.0, "horizontal_kn": 0.0,
                                  "moment_knm": 0.0, "moment_other_axis_knm": float("nan")}])


def test_undrained_case_ignores_null_effective_cohesion():
    case = {"case_id": "clay", "method": "test", "geometry": dict(BASE, length_l_m=10.0),
            "soil": dict(CLAY, undrained_shear_strength_kpa=10.0, effective_cohesion_kpa=None),
            "load_case": dict(vertical_kn=500.0, horizontal_kn=0.0, moment_knm=0.0)}
    # V / (A su Nc sc) with sc = 1 + 0.2 B/L.
    expected = 500.0 / (50.0 * 10.0 * (2.0 + math.pi) * 1.1)
    assert evaluate_case(case)["bearing_utilisation"] == pytest.approx(expected)

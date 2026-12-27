# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""MCP-ready spudcan punch-through wrapper and its pinned worked example (#7321).

Expected values are independent of the wrapper: the Hossain et al. (2019)
Site 3 inputs and the Hu et al. (2015) equations 4-14 results pinned in
tests/geotechnical/test_spudcan.py from a separate 60-digit evaluation
(peak 405.06105400 kPa, 46460.50289356 kN; clay
q(z) = 363.13709091 + 13.90772727 (z - 4.9) kPa; area 114.7 m2).
"""

import json
import math

import pytest

from digitalmodel.geotechnical.spudcan_tool import (
    TOOL_NAME,
    spudcan_punch_through,
    worked_example_arguments,
)

SITE3 = {
    "diameter_m": 12.1,
    "area_m2": 114.7,
    "sand_thickness_m": 4.9,
    "interface_su_kpa": 22.13,
    "clay_gradient_kpa_m": 0.93,
    "sand_submerged_weight_kn_m3": 9.4,
    "clay_submerged_weight_kn_m3": 7.3,
    "relative_density": 0.637,
    "preload_kn": 35600,
}


def test_worked_example_is_built_from_the_cited_catalogue_row():
    arguments = worked_example_arguments()
    assert arguments == SITE3
    assert TOOL_NAME == "spudcan_punch_through"


def test_site3_worked_example_matches_the_independent_values():
    result = spudcan_punch_through(**SITE3)
    assert result["peak_load_kn"] == pytest.approx(46460.50289356, rel=3e-8)
    assert result["peak_depth_m"] == pytest.approx(0.588)
    assert result["interface_load_kn"] == pytest.approx(41651.82432727, rel=1e-9)
    assert result["interface_depth_m"] == 4.9
    assert result["post_peak_drop_kn"] == pytest.approx(46460.50289356 - 41651.82432727,
                                                        rel=1e-7)
    assert result["capacity_drop"] is True
    assert result["preload_reaches_peak"] is False
    assert result["punch_through_flag"] is False
    # Linear mobilisation assumption: z = (35600 / 46460.50289356) * 0.588.
    assert result["preload_equilibrium_depth_m"] == pytest.approx(0.45055044, rel=3e-8)
    assert result["preload_utilisation_of_peak"] == pytest.approx(35600 / 46460.50289356,
                                                                  rel=3e-8)


def test_result_is_json_serialisable_and_names_method_and_assumptions():
    result = spudcan_punch_through(**SITE3)
    assert json.loads(json.dumps(result, allow_nan=False)) == result
    assert result["method"]["reference"] == "Hu et al. (2015), equations 4-14"
    assert result["assumptions"]["critical_state_friction_deg"] == 31.0
    assert result["assumptions"]["log_crushing_strength_kpa"] == 10.0
    assert result["assumptions"]["base_cone_angle_deg"] == 13.0
    assert "not qualified" in result["assumptions"]["basis"]
    assert any("not an installation acceptance" in limit for limit in result["limits"])


def test_curve_without_a_grid_holds_only_the_anchor_points():
    curve = spudcan_punch_through(**SITE3)["curve"]
    assert [point["depth_m"] for point in curve] == [0.0, 0.588, 4.9]
    assert [point["branch"] for point in curve] == [
        "illustrative_mobilization", "peak", "clay"]
    assert curve[2]["pressure_kpa"] == pytest.approx(363.13709091, rel=1e-9)


def test_curve_on_a_grid_within_the_investigated_depth():
    result = spudcan_punch_through(**{**SITE3, "depths_m": [1.0, 10.0],
                                      "investigated_depth_m": 10.0})
    by_depth = {point["depth_m"]: point for point in result["curve"]}
    assert sorted(by_depth) == [0.588, 1.0, 4.9, 10.0]
    assert by_depth[1.0]["load_kn"] == pytest.approx(46001.04659270, rel=3e-8)
    assert by_depth[10.0]["load_kn"] == pytest.approx(49787.42755000, rel=3e-8)
    assert by_depth[10.0]["pressure_kpa"] == pytest.approx(
        363.13709091 + 13.90772727 * 5.1, rel=1e-9)


def test_preload_past_the_peak_flags_and_reports_static_recovery():
    result = spudcan_punch_through(**{**SITE3, "preload_kn": 60000})
    assert result["punch_through_flag"] is True
    # Independently solve z = 4.9 + (load / 114.7 - 363.13709091) / 13.90772727.
    assert result["peak_recovery_depth_m"] == pytest.approx(7.91443667, rel=3e-8)
    assert result["preload_equilibrium_depth_m"] == pytest.approx(16.40199848, rel=3e-8)


@pytest.mark.parametrize("change", [
    {"preload_kn": True},
    {"preload_kn": "35600"},
    {"diameter_m": math.nan},
    {"interface_su_kpa": -1.0},
    {"sand_thickness_m": 13.0},          # H/D > 1, outside the Hu calibration
    {"relative_density": 1.2},
    {"area_m2": 200.0},                  # inconsistent with the diameter
    {"critical_state_friction_deg": 45.0},
    {"depths_m": [1.0]},                 # grid without an investigated depth
    {"depths_m": [12.0], "investigated_depth_m": 10.0},
    {"depths_m": [], "investigated_depth_m": 10.0},
    {"depths_m": "1.0", "investigated_depth_m": 10.0},
    {"investigated_depth_m": 3.0},       # above the sand-clay interface
])
def test_invalid_arguments_are_rejected(change):
    with pytest.raises(ValueError):
        spudcan_punch_through(**{**SITE3, **change})


@pytest.mark.parametrize("missing", sorted(SITE3))
def test_missing_required_arguments_are_rejected(missing):
    arguments = {key: value for key, value in SITE3.items() if key != missing}
    with pytest.raises(TypeError, match=missing):
        spudcan_punch_through(**arguments)


def test_unknown_and_positional_arguments_are_rejected():
    with pytest.raises(TypeError):
        spudcan_punch_through(**SITE3, unknown_key=1.0)
    with pytest.raises(TypeError):
        spudcan_punch_through(*SITE3.values())


@pytest.mark.parametrize("name", ["preload_kn", "interface_su_kpa", "diameter_m"])
def test_value_errors_name_the_input(name):
    with pytest.raises(ValueError, match=name):
        spudcan_punch_through(**{**SITE3, name: math.inf})


@pytest.mark.parametrize("limit", [5, 8])
def test_depths_limited_to_investigation(limit):
    result = spudcan_punch_through(**{**SITE3, "preload_kn": 50000},
                                    depths_m=[0, limit], investigated_depth_m=limit)
    assert result["preload_equilibrium_depth_m"] is None
    if limit == 5:
        assert result["peak_recovery_depth_m"] is None
    else:
        assert result["peak_recovery_depth_m"] == pytest.approx(7.91444)
    warnings = " ".join(result["limits"])
    assert "investigated_depth_m" in warnings and "preload_equilibrium_depth_m" in warnings
    assert ("peak_recovery_depth_m" in warnings) == (limit == 5)

"""Follow-up to #6521: points from the after-merge read.

1. ``evaluate_well_distances`` must survive a well with a blank location.
2. ``Scipy_Interpolation.solve_y_for_X`` must refuse a non-integer count
   instead of truncating it.
3. ``Geometry.max_distance_for_spatial_sets`` must refuse points with no
   coordinates and must not count a point paired with itself as the maximum.

All inputs are synthetic.
"""

from __future__ import annotations

import importlib
import math

import numpy as np
import pandas as pd
import pytest

MATH_SOLVER_MODULES = [
    "digitalmodel.infrastructure.base_solvers.pipeline_solvers.math_solvers",
    "digitalmodel.infrastructure.common.math_solvers",
    "digitalmodel.asset_integrity.common.math_solvers",
]

FT = 0.3048


# -- 1. the field caller survives a blank location ---------------------------


def _field(rows, prod_status=None):
    from digitalmodel.infrastructure.utils.data import AttributeDict
    from digitalmodel.infrastructure.utils.ong_fd_components import ONGFDComponents

    components = object.__new__(ONGFDComponents)
    components.output_data_api12_df = pd.DataFrame(
        rows, columns=["SURF_x_rel", "SURF_y_rel", "BOT_x_rel", "BOT_y_rel"]
    )
    components.output_data_api12_df["O_PROD_STATUS"] = (
        prod_status if prod_status is not None else [1] * len(rows)
    )
    components.field_summary = AttributeDict({"wellhead_distances": []})
    return components


def _summary(components):
    return {
        row["Description"]: row["Value"]
        for row in components.field_summary.wellhead_distances
    }


# Wells (surface -> bottom): (0,0)->(300,400) is a 3-4-5 triangle, 500 m;
# (50,0)->blank; (0,90)->(0,1090) is 1000 m.
WELLS_WITH_BLANK_BOTTOM = [
    [0.0, 0.0, 300.0, 400.0],
    [50.0, 0.0, math.nan, math.nan],
    [0.0, 90.0, 0.0, 1090.0],
]


def test_blank_bottom_hole_loses_only_that_well():
    components = _field(WELLS_WITH_BLANK_BOTTOM)
    components.evaluate_well_distances()

    departures = components.output_data_api12_df["HORZ_DEPARTURE"].tolist()
    assert departures[0] == pytest.approx(500.0)
    assert math.isnan(departures[1])
    assert departures[2] == pytest.approx(1000.0)

    summary = _summary(components)
    # 1000 m / 0.3048 = 3280.84 ft
    assert summary["All Wells, Max Horizontal Departure (ft)"] == pytest.approx(3280.8)
    assert summary["Producing Wellheads, Max Horizontal Departure (ft)"] == pytest.approx(3280.8)
    # Wellheads (0,0), (50,0), (0,90): 50 m min; sqrt(50^2 + 90^2) = 102.956 m max.
    assert summary["All Wellheads, Min Distance (ft)"] == pytest.approx(164.0)  # 164.04
    assert summary["All Wellheads, Max Distance (ft)"] == pytest.approx(337.8)  # 337.78


def test_blank_wellhead_is_left_out_of_the_field_sets():
    rows = WELLS_WITH_BLANK_BOTTOM + [[math.nan, math.nan, 10.0, 10.0]]
    components = _field(rows)
    components.evaluate_well_distances()

    assert math.isnan(components.output_data_api12_df["HORZ_DEPARTURE"].iloc[3])
    summary = _summary(components)
    assert summary["All Wellheads, Min Distance (ft)"] == pytest.approx(164.0)
    assert summary["All Wellheads, Max Distance (ft)"] == pytest.approx(337.8)
    assert summary["Producing Wellheads, Min Distance (ft)"] == pytest.approx(164.0)
    assert summary["Producing Wellheads, Max Distance (ft)"] == pytest.approx(337.8)


def test_numpy_integer_locations_still_work():
    rows = np.array([[0, 0, 3, 4], [6, 8, 6, 8]], dtype=np.int64)
    components = _field(rows.tolist(), prod_status=[1, 0])
    components.output_data_api12_df = components.output_data_api12_df.astype(
        {"SURF_x_rel": np.int64, "SURF_y_rel": np.int64}
    )
    components.evaluate_well_distances()

    departures = components.output_data_api12_df["HORZ_DEPARTURE"].tolist()
    assert departures == pytest.approx([5.0, 0.0])
    summary = _summary(components)
    # wellheads (0,0) and (6,8): 10 m = 32.81 ft
    assert summary["All Wellheads, Max Distance (ft)"] == pytest.approx(32.8)
    assert summary["All Wellheads, Min Distance (ft)"] == pytest.approx(32.8)


# -- 2. n_neighbors must be an integer ---------------------------------------


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
@pytest.mark.parametrize(
    "n_neighbors",
    [1.9, 2.0, 2.7, True, np.True_, "3", np.float64(2.0), math.nan, None],
    ids=["1.9", "2.0", "2.7", "True", "np.True_", "str3", "np.float64", "nan", "None"],
)
def test_interpolation_refuses_a_non_integer_count(module, n_neighbors):
    solver = importlib.import_module(module).Scipy_Interpolation()
    X = [[0.0], [1.0], [2.0], [3.0], [10.0]]
    y = [0.0, 1.0, 2.0, 3.0, 10.0]
    with pytest.raises(TypeError, match="n_neighbors"):
        solver.solve_y_for_X(X, y, n_neighbors, [10.0])


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
@pytest.mark.parametrize(
    "n_neighbors, expected",
    # at x = 10: n=2 gives (10+3)/2 = 6.5; n=5 gives (0+1+2+3+10)/5 = 3.2
    [(np.int64(2), 6.5), (np.uint8(5), 3.2)],
)
def test_interpolation_accepts_numpy_integers(module, n_neighbors, expected):
    pytest.importorskip("sklearn")
    solver = importlib.import_module(module).Scipy_Interpolation()
    X = [[0.0], [1.0], [2.0], [3.0], [10.0]]
    y = [0.0, 1.0, 2.0, 3.0, 10.0]
    result = solver.solve_y_for_X(X, y, n_neighbors, [10.0])
    assert result[0] == pytest.approx(expected)


# -- 3. geometry edge cases --------------------------------------------------


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
@pytest.mark.parametrize(
    "points",
    [np.empty((3, 0)), [[], []], pd.DataFrame(index=range(3)).to_numpy()],
    ids=["empty-3x0", "empty-rows", "frame-without-xy"],
)
def test_points_without_coordinates_are_refused(module, points):
    geometry = importlib.import_module(module).Geometry()
    with pytest.raises(ValueError, match="coordinate"):
        geometry.max_distance_for_spatial_sets(points)


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
def test_coincident_points_pair_off_the_diagonal(module):
    geometry = importlib.import_module(module).Geometry()
    result = geometry.max_distance_for_spatial_sets([[2, 2], [2, 2]])
    assert result["distance_max"] == 0.0
    assert result["distance_min"] == 0.0
    assert sorted(result["max_data_set"]) == [0, 1]
    assert sorted(result["min_data_set"]) == [0, 1]


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
def test_distinct_points_max_set_unchanged(module):
    geometry = importlib.import_module(module).Geometry()
    points = np.array([[0, 0, 0], [10, 0, 0], [10, 0.5, 0], [20, 0, 0]], dtype=float)
    result = geometry.max_distance_for_spatial_sets(points)
    assert sorted(result["max_data_set"]) == [0, 3]

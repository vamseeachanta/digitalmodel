"""Issue #6320: pipeline helpers must do what their docstrings say.

Item 2 of the issue (``api_burst_pressure`` with a NaN wall) was fixed on
main in 99fde5cef5 (#6218); its test here guards against a regression.
All inputs are synthetic.
"""

from __future__ import annotations

import importlib
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling.residual_curvature import RCPipe
from digitalmodel.subsea.pipeline.pipeline_pressure import dnv_system_pressure_test
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (
    PipeMaterial,
    api_burst_pressure,
)

MATH_SOLVER_MODULES = [
    "digitalmodel.infrastructure.base_solvers.pipeline_solvers.math_solvers",
    "digitalmodel.infrastructure.common.math_solvers",
    "digitalmodel.asset_integrity.common.math_solvers",
]


# -- 1. dnv_system_pressure_test --------------------------------------------


@pytest.mark.parametrize("p_d", [float("nan"), float("inf"), -1.0, 0.0])
def test_system_pressure_test_refuses_a_bad_design_pressure(p_d):
    with pytest.raises(ValueError):
        dnv_system_pressure_test(p_d)


@pytest.mark.parametrize("p_d", [10.0, 10, np.int32(10), np.float64(10.0)])
def test_system_pressure_test_accepts_a_positive_design_pressure(p_d):
    assert dnv_system_pressure_test(p_d) == pytest.approx(11.55)


# -- 2. api_burst_pressure (fixed by #6218) ---------------------------------


@pytest.mark.parametrize("t", [float("nan"), float("inf")])
def test_api_burst_refuses_a_non_finite_wall(t):
    mat = PipeMaterial(name="X65", SMYS=448.0, SMTS=531.0)
    with pytest.raises(ValueError):
        api_burst_pressure(D=0.3, t=t, mat=mat)


# -- 3. Scipy_Interpolation.solve_y_for_X -----------------------------------


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
@pytest.mark.parametrize(
    "n_neighbors, expected",
    [(1, 10.0), (2, 6.5), (3, 5.0), (np.int32(1), 10.0)],
)
def test_interpolation_uses_n_neighbors(module, n_neighbors, expected):
    pytest.importorskip("sklearn")
    solver = importlib.import_module(module).Scipy_Interpolation()
    X = [[0.0], [1.0], [2.0], [3.0], [10.0]]
    y = [0.0, 1.0, 2.0, 3.0, 10.0]
    result = solver.solve_y_for_X(X, y, n_neighbors, [10.0])
    assert result[0] == pytest.approx(expected)


# -- 4. Geometry.max_distance_for_spatial_sets ------------------------------


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
def test_minimum_distance_is_over_all_pairs(module):
    geometry = importlib.import_module(module).Geometry()
    points = np.array(
        [[0, 0, 0], [10, 0, 0], [10, 0.5, 0], [20, 0, 0]], dtype=float
    )
    result = geometry.max_distance_for_spatial_sets(points)
    assert result["distance_max"] == pytest.approx(20.0)
    assert result["distance_min"] == pytest.approx(0.5)
    assert sorted(result["min_data_set"]) == [1, 2]


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
def test_minimum_distance_accepts_int32_points(module):
    geometry = importlib.import_module(module).Geometry()
    points = np.array([[0, 0], [3, 4], [30, 40]], dtype=np.int32)
    result = geometry.max_distance_for_spatial_sets(points)
    assert result["distance_min"] == pytest.approx(5.0)
    assert result["distance_max"] == pytest.approx(50.0)


@pytest.mark.parametrize("module", MATH_SOLVER_MODULES)
@pytest.mark.parametrize(
    "points",
    [
        np.array([[0.0, 0.0, 0.0]]),
        np.array([[0.0, 0.0], [math.nan, 1.0], [2.0, 2.0]]),
    ],
    ids=["one-point", "nan"],
)
def test_minimum_distance_refuses_too_few_or_non_finite_points(module, points):
    geometry = importlib.import_module(module).Geometry()
    with pytest.raises(ValueError):
        geometry.max_distance_for_spatial_sets(points)


# -- 5. RCPipe with NumPy numbers -------------------------------------------


@pytest.mark.parametrize(
    "smys", [384_000_000, 384e6, np.int64(384_000_000), np.int32(384_000_000)]
)
def test_rcpipe_accepts_numpy_integers(smys):
    pipe = RCPipe(od_m=0.6, wt_m=0.028, smys_pa=smys)
    assert pipe.smys_pa == 384_000_000


@pytest.mark.parametrize("smys", [np.float64("nan"), np.int64(0), np.int32(-1)])
def test_rcpipe_still_refuses_bad_numpy_values(smys):
    with pytest.raises(ValueError, match="smys_pa"):
        RCPipe(od_m=0.6, wt_m=0.028, smys_pa=smys)

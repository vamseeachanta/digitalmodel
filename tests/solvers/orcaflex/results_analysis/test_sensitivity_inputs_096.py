"""Analytic sensitivities and validation of the cases used to compute them."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis.sensitivity_analysis import (
    ParameterRange, SensitivityAnalysisService,
)


@pytest.fixture
def service():
    return SensitivityAnalysisService()


def test_surface_derivatives(service):
    ranges = {"x": ParameterRange("x", 1, 5, 3), "t": ParameterRange("t", 6, 12, 9)}
    out = service.generate_response_surface(
        "x", "t", "F", ranges, lambda p: 2 * p["x"] + 5 * p["t"], grid_size=3
    )
    np.testing.assert_allclose(out["gradient_param1"], 2)
    np.testing.assert_allclose(out["gradient_param2"], 5)
    np.testing.assert_allclose(out["gradient_magnitude"], np.sqrt(29))


def _analysis(service, metric="y", keys="ABCD", nominal=2, method="correlation"):
    return service.perform_parameter_sensitivity_analysis(
        {k: {"x": i} for i, k in enumerate("ABCD", 1)},
        {k: pd.DataFrame({metric: [v]}) for k, v in zip(keys, [1, 3, 3, 1])},
        {"x": ParameterRange("x", 1, 4, nominal)}, [metric], method,
    )


def test_duplicate_axis_name(service):
    with pytest.raises(ValueError):
        _analysis(service, metric="x")


def test_different_cases(service):
    with pytest.raises(ValueError):
        _analysis(service, keys="ABCE")


def test_no_finite_evaluations(service):
    with pytest.raises(ValueError, match="No successful"):
        service.perform_monte_carlo_sensitivity(
            {"x": ParameterRange("x", 0, 1, .5)}, lambda p: {"y": np.nan}, ["y"], 8
        )


def test_standardized_response(service):
    # Orthogonal inputs with unit SD. Dividing by response SD cancels the scale.
    x, w = np.array([1, 1, 3, 3]), [1, 3, 1, 3]
    cases = {str(i): {"x": a, "w": b} for i, (a, b) in enumerate(zip(x, w))}
    ranges = {k: ParameterRange(k, 1, 3, 2) for k in ("x", "w")}
    advice = []
    for factor in (10, .01):
        responses = {k: pd.DataFrame({"y": [factor * v["x"]], "z": [v["w"]]})
                     for k, v in cases.items()}
        out = service.perform_parameter_sensitivity_analysis(
            cases, responses, ranges, ["y", "z"], method="regression"
        )
        for key, param in [("y", "x"), ("z", "w")]:
            top = out["sensitivity_results"][key][0]
            assert top.parameter == param and top.sensitivity_index == pytest.approx(1)
        advice.append(out["recommendations"])
    assert advice[0] == advice[1]
    assert "x, w" in advice[0][0]


def _effect(service, base):
    out = service.perform_environmental_load_case_analysis(
        {"x": base}, pd.DataFrame({"x": [1, 2], "y": [100, 200]}), {"x": [1, 2]}, ["y"]
    )
    return out["load_case_analysis"]["y"]["parameter_effects"]["x"]


def test_two_points_define_slope_only(service):
    item = _effect(service, 1.5)
    assert item["sensitivity_coefficient"] == pytest.approx(100 * 1.5 / 150)
    assert item["p_value"] is None and item["std_error"] is None


@pytest.mark.parametrize("bad", [True, np.nan])
def test_invalid_normalization(service, bad):
    with pytest.raises((ValueError, TypeError)):
        _effect(service, bad)
    with pytest.raises((ValueError, TypeError)):
        _analysis(service, nominal=bad, method="one_at_a_time")


@pytest.mark.parametrize("missing", [None, np.nan])
def test_missing_response_is_undefined_not_fatal(service, missing):
    # Point 6: z has no observations; y is still analysed.
    df = pd.DataFrame({"x": [1, 2, 3], "y": [100, 200, 300], "z": [missing] * 3})
    out = service.perform_environmental_load_case_analysis(
        {"x": 2}, df, {"x": [1, 2, 3]}, ["y", "z"])["load_case_analysis"]
    z = out["z"]["parameter_effects"]["x"]
    assert z["status"] == "undefined" and z["undefined_reason"] == "insufficient_samples"
    y = out["y"]["parameter_effects"]["x"]
    # slope 100, base x 2, base response 200: elasticity 100*2/200 = 1
    assert y["status"] == "ok" and y["sensitivity_coefficient"] == pytest.approx(1.0)


def test_fixed_axis_keeps_other_derivative(service):
    # Point 7: x fixed at 2, response x+t, so dR/dt = 1 and magnitude 1.
    ranges = {"x": ParameterRange("x", 2, 2, 2), "t": ParameterRange("t", 1, 3, 2)}
    out = service.generate_response_surface(
        "x", "t", "R", ranges, lambda p: p["x"] + p["t"], grid_size=3)
    assert out["gradient_param1"] is None
    assert out["not_evaluated"] == {"gradient_param1": "fixed_parameter"}
    np.testing.assert_allclose(out["gradient_param2"], 1)
    np.testing.assert_allclose(out["gradient_magnitude"], 1)
    assert out["steepest_gradient"]["magnitude"] == pytest.approx(1.0)


@pytest.mark.parametrize("grid", [1, 2.5, np.nan, True, None, np.timedelta64(3)])
def test_grid_size_domain(service, grid):
    ranges = {"x": ParameterRange("x", 1, 3, 2), "t": ParameterRange("t", 1, 3, 2)}
    with pytest.raises((TypeError, ValueError)):
        service.generate_response_surface("x", "t", "R", ranges, lambda p: p["x"], grid_size=grid)


def test_grid_size_numpy_integer(service):
    ranges = {"x": ParameterRange("x", 1, 3, 2), "t": ParameterRange("t", 1, 3, 2)}
    out = service.generate_response_surface(
        "x", "t", "R", ranges, lambda p: p["x"], grid_size=np.int32(3))
    assert out["grid_size"] == 3

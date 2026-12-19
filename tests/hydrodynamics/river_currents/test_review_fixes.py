# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Regression tests for the defects found in the #3328 module-report review.

Each test failed before its fix: NaN scalar parameters passed the ``<= 0``
guards and returned non-finite (or silently finite) speeds, the log-law
sampler accepted a nonpositive depth, ``seasonal_summary`` rejected NumPy
arrays, and the example figure ignored the calculation exponent.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.river_currents import (
    log_law_depth_averaged,
    log_law_profile,
    power_law_depth_averaged,
    power_law_profile,
    river_velocity_profile,
    seasonal_summary,
)
from digitalmodel.hydrodynamics.river_currents.examples import profile_svg

NAN, INF = math.nan, math.inf


@pytest.mark.parametrize("kwargs", [
    {"total_depth": NAN}, {"total_depth": INF}, {"exponent_m": NAN},
    {"surface_velocity": NAN}, {"surface_velocity": INF},
])
def test_power_law_rejects_nonfinite_parameters(kwargs):
    args = {"total_depth": 4.0, "surface_velocity": 2.0, "exponent_m": 6.0} | kwargs
    with pytest.raises(ValueError, match="finite"):
        power_law_profile(2.0, **args)
    with pytest.raises(ValueError, match="finite"):
        power_law_depth_averaged(**args)


def test_power_law_depth_average_no_longer_ignores_nan_depth():
    # Before the fix, depth cancelled and NaN returned 2*6/7 silently.
    assert power_law_depth_averaged(4.0, 2.0, 6.0) == pytest.approx(12 / 7, rel=1e-15)
    with pytest.raises(ValueError):
        power_law_depth_averaged(NAN, 2.0, 6.0)


@pytest.mark.parametrize("kwargs", [
    {"shear_velocity": NAN}, {"roughness_height": NAN}, {"von_karman": NAN},
    {"shear_velocity": INF},
])
def test_log_law_rejects_nonfinite_parameters(kwargs):
    args = {"shear_velocity": 0.1, "roughness_height": 0.01, "von_karman": 0.41} | kwargs
    with pytest.raises(ValueError, match="finite"):
        log_law_profile(1.0, **args)
    with pytest.raises(ValueError, match="finite"):
        log_law_depth_averaged(4.0, **args)


def test_log_law_depth_average_rejects_nan_depth():
    with pytest.raises(ValueError, match="finite"):
        log_law_depth_averaged(NAN, 0.1, 0.01)


@pytest.mark.parametrize("depth", [-10.0, 0.0, NAN])
def test_log_law_sampler_rejects_invalid_depth(depth):
    # Before the fix, depth -10 returned heights 0..-10 m with all-zero speeds.
    with pytest.raises(ValueError, match="total_depth"):
        river_velocity_profile(5, depth, model="log_law")


def test_valid_inputs_unchanged_by_validation():
    # Hand values: u(2) = 2*(1/2)**(1/6); u(4) = (0.1/0.41)*ln(400).
    assert power_law_profile(2.0, 4.0, 2.0, 6.0) == pytest.approx(2 * 0.5 ** (1 / 6), rel=1e-15)
    assert log_law_profile(4.0, 0.1, 0.01, 0.41) == pytest.approx(0.1 / 0.41 * math.log(400), rel=1e-15)


def test_seasonal_summary_accepts_numpy_arrays():
    result = seasonal_summary(np.array([1.0, 2.0, 3.0, 4.0]),
                              np.array(["dry", "dry", "flood", "flood"]).tolist())
    assert result == {"dry": {"count": 2, "mean": 1.5, "maximum": 2.0},
                      "flood": {"count": 2, "mean": 3.5, "maximum": 4.0}}
    with pytest.raises(ValueError):
        seasonal_summary(np.array([]), [])


def test_profile_figure_uses_calculation_exponent():
    # Sample 15 of 31 is mid-depth: z/H = 1/2, so u/u_s = (1/2)**(1/m).
    # x = 60 + 360*u/u_s; y = 300 - 250/2 = 175.0 (presentation coordinates).
    square_root = profile_svg(4.0, 2.0, exponent_m=2.0)
    assert f"{60 + 360 * 0.5 ** 0.5:.1f},175.0" in square_root  # 314.6
    sixth_root = profile_svg(4.0, 2.0)
    assert f"{60 + 360 * 0.5 ** (1 / 6):.1f},175.0" in sixth_root  # 380.7

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review findings F1 and F2 of the river_currents module report (#3328)."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.river_currents import (
    log_law_depth_averaged,
    river_velocity_profile,
)


@pytest.mark.parametrize("roughness_height", [10.0, 12.0])
def test_f1_log_law_profile_refuses_roughness_at_or_above_depth(roughness_height):
    """On main this returned 21 zero speeds: every height clamps to z0."""
    with pytest.raises(ValueError, match="roughness_height"):
        river_velocity_profile(
            21, 10.0, model="log_law", shear_velocity=0.1,
            roughness_height=roughness_height,
        )
    # The depth-averaged function refuses the same input.
    with pytest.raises(ValueError):
        log_law_depth_averaged(10.0, 0.1, roughness_height)


def test_f1_log_law_profile_below_depth_is_unchanged():
    """u(z) = u*/kappa ln(z/z0): z0 = 0.01 m, u* = 0.1 m/s, kappa = 0.41."""
    heights, speeds = river_velocity_profile(
        11, 10.0, model="log_law", shear_velocity=0.1, roughness_height=0.01,
    )
    assert heights[-1] == 10.0
    assert speeds[0] == 0.0
    assert speeds[-1] == pytest.approx(0.1 / 0.41 * np.log(1000.0), rel=1e-12, abs=0)


@pytest.mark.parametrize("n_points", [2.0, 10.5, True, "10"])
def test_f2_profile_point_count_must_be_an_integer(n_points):
    """A float count raised TypeError from numpy.linspace on main."""
    with pytest.raises(ValueError, match="n_points"):
        river_velocity_profile(n_points, 10.0, surface_velocity=2.0)


def test_f2_numpy_integer_point_count_is_accepted():
    heights, speeds = river_velocity_profile(np.int64(3), 10.0, surface_velocity=2.0)
    assert list(heights) == [0.0, 5.0, 10.0]
    assert speeds[1] == pytest.approx(2.0 * 0.5 ** (1 / 6), rel=1e-12, abs=0)


def test_f3_profile_figure_uses_the_basis_exponent():
    """Point at half depth: x = 60 + 360 * 0.5**(1/m), y = 300 - 250 * 0.5."""
    from digitalmodel.hydrodynamics.river_currents.examples import profile_svg

    for m in (6.0, 3.0):
        x = 60 + 360 * 0.5 ** (1 / m)
        assert f"{x:.1f},175.0" in profile_svg(3.0, 2.0, m)
    # The default keeps the former figure for the committed exponent-6 basis.
    assert profile_svg(3.0, 2.0) == profile_svg(3.0, 2.0, 6.0)

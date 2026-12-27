"""Simplified sea-water density (legacy workbook EOS), issue #7738.

Golden rows are the issue's evaluation of the workbook formulas with
synthetic inputs; row 4 hand check: 999.83 + 0.808 * 35 = 1028.11.
"""

import math

import pytest

from digitalmodel.hydrostatics.seawater_density import (
    density_profile,
    depth_averaged_density,
    seawater_density_simplified_kg_m3,
)

GOLDEN = [
    # T (degC), p (km), S (g/l), rho (kg/m3)
    (25.0, 0.0, 37.0, 1025.052),
    (4.0, 1.0, 35.0, 1032.363127576),
    (10.0, 0.5, 30.0, 1025.031596176),
    (0.0, 0.0, 35.0, 1028.11),
    (15.0, 2.0, 34.5, 1034.274393184),
]


@pytest.mark.parametrize("t, p, s, rho", GOLDEN)
def test_golden_rows(t, p, s, rho):
    got = seawater_density_simplified_kg_m3(t, s, p)
    assert got == pytest.approx(rho, abs=1e-6)


def test_profile_takes_min_median_max_of_the_3x3_grid():
    depths = [0.0, 1.0]
    t_range = (4.0, 10.0, 25.0)
    s_range = (30.0, 35.0, 37.0)
    lo, med, hi = density_profile(depths, t_range, s_range)
    for i, p in enumerate(depths):
        grid = sorted(
            seawater_density_simplified_kg_m3(t, s, p)
            for t in t_range
            for s in s_range
        )
        assert lo[i] == pytest.approx(grid[0], abs=1e-12)
        assert med[i] == pytest.approx(grid[4], abs=1e-12)
        assert hi[i] == pytest.approx(grid[8], abs=1e-12)
    # Surface: coldest, saltiest is densest; warmest, freshest is lightest.
    assert hi[0] == pytest.approx(
        seawater_density_simplified_kg_m3(4.0, 37.0, 0.0), abs=1e-12
    )
    assert lo[0] == pytest.approx(
        seawater_density_simplified_kg_m3(25.0, 30.0, 0.0), abs=1e-12
    )


def test_depth_average_is_trapezoid_weighted():
    # (1/2)(1000 + 1002)*1 + (1/2)(1002 + 1010)*3 = 1001 + 3018 = 4019; /4
    got = depth_averaged_density([0.0, 1.0, 4.0], [1000.0, 1002.0, 1010.0])
    assert got == pytest.approx(4019.0 / 4.0, abs=1e-12)


def test_depth_average_of_constant_profile_is_that_constant():
    assert depth_averaged_density([0.0, 0.3, 2.0], [1025.0] * 3) == pytest.approx(
        1025.0, abs=1e-12
    )


@pytest.mark.parametrize(
    "t, s, p",
    [
        (-2.1, 35.0, 0.0),
        (40.1, 35.0, 0.0),
        (10.0, -0.1, 0.0),
        (10.0, 42.1, 0.0),
        (10.0, 35.0, -0.01),
        (10.0, 35.0, 11.01),
        (math.nan, 35.0, 0.0),
        (10.0, math.inf, 0.0),
    ],
)
def test_out_of_range_or_non_finite_input_raises(t, s, p):
    with pytest.raises(ValueError):
        seawater_density_simplified_kg_m3(t, s, p)


def test_range_limits_are_inclusive():
    seawater_density_simplified_kg_m3(-2.0, 0.0, 0.0)
    seawater_density_simplified_kg_m3(40.0, 42.0, 11.0)


@pytest.mark.parametrize(
    "depths, rhos",
    [
        ([0.0], [1025.0]),
        ([0.0, 1.0], [1025.0]),
        ([1.0, 0.5], [1025.0, 1026.0]),
        ([0.0, 1.0], [1025.0, math.nan]),
    ],
)
def test_depth_average_rejects_bad_profiles(depths, rhos):
    with pytest.raises(ValueError):
        depth_averaged_density(depths, rhos)


def test_empty_depths_with_valid_grid():
    assert density_profile([], [40.0], [35.0]) == ([], [], [])


@pytest.mark.parametrize("t, s", [(41, 35), (math.nan, 35), (10, math.inf), (10, -1)])
def test_empty_depths_still_validate_grid(t, s):
    with pytest.raises(ValueError, match="temperature_c|salinity_g_per_l"):
        density_profile([], [t], [s])


def test_profile_rejects_empty_ranges():
    with pytest.raises(ValueError):
        density_profile([0.0], (), (35.0,))


@pytest.mark.parametrize("bad", [-999, 0])
def test_positive_density_stations(bad):
    with pytest.raises(ValueError, match="densities"):
        depth_averaged_density([0, 1], [1025, bad])


@pytest.mark.parametrize("raw", [b"1025", bytearray(b"1025")])
def test_binary_stations(raw):
    with pytest.raises(ValueError):
        depth_averaged_density(range(4), raw)
    with pytest.raises(ValueError):
        depth_averaged_density(b"0123", [1025] * 4)

"""Hog elevation is measured from the seabed, including for submerged hang-offs."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
    LazyWaveConfiguration,
    LazyWaveConfigurationError,
    LazyWaveSolver,
)

BASE = dict(
    hangoff_angle=10,
    hangoff_below_msl=0,
    vertical_distance=1500,
    sag_bend_elevation=300,
    hog_bend_above_seabed=900,
    weight_without_buoyancy=1000,
    weight_with_buoyancy=-500,
)


@pytest.mark.parametrize("submergence, surface", [(0, 1500), (100, 1600)])
def test_hog_must_stay_below_mean_sea_level(submergence, surface):
    inputs = {key: np.int32(value) for key, value in BASE.items()}
    inputs["hangoff_below_msl"] = np.int32(submergence)
    # A submerged hang-off allows the crest to rise above the hang-off.
    inputs["hog_bend_above_seabed"] = surface - 0.001
    result = LazyWaveSolver().solve(LazyWaveConfiguration(**inputs))
    assert result.vertical_closure_error == pytest.approx(0, abs=1e-9)

    for crest in (surface, surface + 0.001, 4000):
        inputs["hog_bend_above_seabed"] = crest
        with pytest.raises(LazyWaveConfigurationError) as error:
            LazyWaveConfiguration(**inputs)
        for field in ("hog_bend_above_seabed", "vertical_distance", "hangoff_below_msl"):
            assert field in str(error.value)


def test_decimal_surface_counts_as_equality():
    inputs = dict(BASE, vertical_distance=0.2, hangoff_below_msl=0.1,
                  sag_bend_elevation=0.05, hog_bend_above_seabed=0.3)
    with pytest.raises(LazyWaveConfigurationError, match="hog_bend_above_seabed"):
        LazyWaveConfiguration(**inputs)


@pytest.mark.parametrize("field", [*BASE, "hangoff_bend_radius"])
def test_requires_finite_real_measurements(field):
    invalid = ["bad", True, np.bool_(False), np.ma.masked, np.nan, 1j,
               timedelta(days=1), datetime(2020, 1, 1), np.timedelta64(1, "D"),
               np.datetime64("NaT"), np.ma.masked_all(3)]
    if field != "hangoff_bend_radius":
        invalid.append(None)
    for value in invalid:
        with pytest.raises(LazyWaveConfigurationError, match=field):
            LazyWaveConfiguration(**{**BASE, field: value})

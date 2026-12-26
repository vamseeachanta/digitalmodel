"""Input checks found by the wind_energy module report review (#7852)."""

import math

import numpy as np
import pytest

from digitalmodel.wind_energy import atmosphere, resource


@pytest.mark.parametrize("temperature_c, pressure_hpa", [
    (math.nan, 1013.25), (15.0, math.nan), (15.0, math.inf), (math.inf, 1013.25)])
def test_air_density_refuses_non_finite_inputs(temperature_c, pressure_hpa):
    # Before the fix NaN gave NaN and an infinite pressure gave an infinite density.
    with pytest.raises(ValueError):
        atmosphere.air_density(temperature_c, pressure_hpa)


def test_air_density_refuses_boolean_temperature():
    # True was read as 1 degC and gave 1.2876 kg/m3.
    with pytest.raises(TypeError):
        atmosphere.air_density(True)


def test_air_density_value_unchanged():
    # Hand: 101325 Pa / (287.05 J/(kg K) x 288.15 K) = 1.225 0 kg/m3.
    assert atmosphere.air_density(15.0) == pytest.approx(101325.0 / (287.05 * 288.15), rel=1e-15)


def test_sector_index_refuses_nan_in_an_array():
    # Before the fix a NaN direction cast to a large negative integer and
    # landed in sector 4 of 12 with only a RuntimeWarning.
    with pytest.raises(ValueError):
        resource.sector_index(np.array([0.0, np.nan, 200.0]))


def test_sector_index_values_unchanged():
    # Hand: 30 deg sectors, sector 0 is 345 to 15 deg; 15 deg opens sector 1.
    assert resource.sector_index([0.0, 14.9, 15.0, 200.0, 345.0]).tolist() == [0, 0, 1, 7, 0]


def test_sector_frequencies_still_drop_missing_directions():
    np.testing.assert_allclose(
        resource.sector_frequencies([0.0, np.nan, 180.0, 180.0], n_sectors=4),
        [1 / 3, 0.0, 2 / 3, 0.0])

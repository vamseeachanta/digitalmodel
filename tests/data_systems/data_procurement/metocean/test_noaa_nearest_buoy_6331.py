"""NOAAClient._find_nearest_buoy ranks buoys by great-circle distance (#6331)."""

import math

import numpy as np
import pytest

from digitalmodel.data_systems.data_procurement.metocean.api_clients.noaa_client import (
    NOAAClient,
)


@pytest.fixture(scope="module")
def client():
    return NOAAClient()


def test_cos_latitude_case_picks_42040(client):
    # Planar degrees: 42001 = 2.1213, 42040 = 2.1633 (wrong pick 42001).
    # Haversine (R = 6371.0088 km): 42001 = 235.4 km, 42040 = 220.6 km.
    assert client._find_nearest_buoy({"lat": 28.0, "lon": -90.0}) == "42040"


def test_location_on_a_buoy_returns_it(client):
    assert client._find_nearest_buoy({"lat": 25.8, "lon": -93.6}) == "42002"


def test_numpy_integer_and_float_inputs(client):
    loc = {"lat": np.int32(28), "lon": np.int32(-90)}
    assert client._find_nearest_buoy(loc) == "42040"
    loc = {"lat": np.float32(28.0), "lon": np.float64(-90.0)}
    assert client._find_nearest_buoy(loc) == "42040"


@pytest.mark.parametrize(
    "loc",
    [
        {"lat": math.nan, "lon": -90.0},
        {"lat": 28.0, "lon": float("nan")},
        {"lat": 28.0, "lon": math.inf},
    ],
    ids=["nan-lat", "nan-lon", "inf-lon"],
)
def test_non_finite_location_raises_value_error(client, loc):
    with pytest.raises(ValueError, match="finite"):
        client._find_nearest_buoy(loc)


@pytest.mark.parametrize("loc", [{"lat": 28.0}, {"lon": -90.0}, {}])
def test_missing_coordinate_raises_value_error(client, loc):
    with pytest.raises(ValueError, match="lat.*lon"):
        client._find_nearest_buoy(loc)

"""Follow-up to #6513: the haversine helper and the nearest-buoy input checks.

_haversine_km clamped with min(1.0, sqrt(a)); min(1.0, nan) keeps 1.0, so a
NaN coordinate returned pi*R = 20015.114 km, a distance that looks valid.
"""

import math

import numpy as np
import pytest

from digitalmodel.data_systems.data_procurement.metocean.api_clients.noaa_client import (
    EARTH_RADIUS_KM,
    NOAAClient,
    _haversine_km,
)


@pytest.mark.parametrize("pos", range(4), ids=["lat1", "lon1", "lat2", "lon2"])
@pytest.mark.parametrize(
    "bad", [math.nan, np.nan, np.float32("nan"), math.inf, -math.inf],
    ids=["nan", "np.nan", "np.float32-nan", "inf", "-inf"],
)
def test_haversine_refuses_non_finite(pos, bad):
    args = [28.0, -90.0, 29.2, -88.2]
    args[pos] = bad
    with pytest.raises(ValueError, match="finite"):
        _haversine_km(*args)


def test_haversine_values_unchanged():
    # Independent check: central angle = atan2(|a x b|, a.b), R = 6371.0088 km.
    # (28.0, -90.0) to 42001 (25.9, -89.7) = 235.3950 km; to 42040 = 220.6416 km.
    assert _haversine_km(28.0, -90.0, 25.9, -89.7) == pytest.approx(235.3950, abs=1e-4)
    assert _haversine_km(28.0, -90.0, 29.2, -88.2) == pytest.approx(220.6416, abs=1e-4)
    assert _haversine_km(0, 0, 0, 0) == 0.0
    # Antipodes: clamp must still cap sqrt(a) at 1.0 and give pi*R.
    assert _haversine_km(0, 0, 0, 180) == pytest.approx(math.pi * EARTH_RADIUS_KM)
    assert _haversine_km(90, 0, -90, 0) == pytest.approx(math.pi * EARTH_RADIUS_KM)
    # NumPy integer types are accepted.
    assert _haversine_km(np.int32(28), np.int64(-90), 29.2, -88.2) == pytest.approx(
        _haversine_km(28.0, -90.0, 29.2, -88.2)
    )


@pytest.fixture(scope="module")
def client():
    return NOAAClient()


@pytest.mark.parametrize(
    "loc",
    [
        {"lat": None, "lon": -90.0},
        {"lat": 28.0, "lon": None},
        {"lat": True, "lon": -90.0},
        {"lat": 28.0, "lon": np.bool_(False)},
        {"lat": 91.0, "lon": -90.0},
        {"lat": -90.5, "lon": -90.0},
    ],
    ids=["none-lat", "none-lon", "bool-lat", "np-bool-lon", "lat-91", "lat-minus-90.5"],
)
def test_nearest_buoy_refuses_bad_values_with_value_error(client, loc):
    with pytest.raises(ValueError):
        client._find_nearest_buoy(loc)


def test_nearest_buoy_range_edges_still_accepted(client):
    # The poles are valid latitudes; results as read by the second reader.
    assert client._find_nearest_buoy({"lat": 90, "lon": -90.0}) == "42035"
    assert client._find_nearest_buoy({"lat": np.int64(-90), "lon": -90.0}) == "42002"
    assert client._find_nearest_buoy({"lat": 28.0, "lon": 270.0}) == "42040"


# After-merge read of #6693: bool and complex values that are not a plain
# bool/np.bool_ (0-d, 1-element and object arrays, a pandas boolean cell or
# Series) were read by float() as 1.0 and returned a buoy for lat or lon 1.0.
def _bool_cell():
    import pandas as pd

    return pd.Series([True, pd.NA], dtype="boolean").to_numpy()[:1]


def _bool_series():
    import pandas as pd

    return pd.Series([True], dtype="boolean")


@pytest.mark.parametrize("field", ["lat", "lon"])
@pytest.mark.parametrize(
    "make",
    [
        lambda: np.array(True),
        lambda: np.array([True]),
        lambda: np.array(True, dtype=object),
        _bool_cell,
        _bool_series,
        lambda: np.complex128(28 + 3j),
        lambda: 28 + 3j,
        lambda: np.array([28.0, 29.0]),
        lambda: np.array(28.0, dtype=object),
        lambda: np.datetime64("NaT"),
    ],
    ids=[
        "0d-bool", "1elem-bool", "object-bool", "pandas-boolean-cell",
        "pandas-boolean-series", "np-complex128", "complex", "2elem-array",
        "object-float", "datetime64-nat",
    ],
)
def test_nearest_buoy_refuses_array_bool_and_complex(client, field, make):
    loc = {"lat": 28.0, "lon": -90.0}
    loc[field] = make()
    with pytest.raises(ValueError):
        client._find_nearest_buoy(loc)


@pytest.mark.parametrize(
    "lat",
    [
        28.0, "28", np.int64(28), np.int32(28), np.uint8(28), np.float32(28.0),
        np.array(28.0), np.array([28.0]), np.array([28]),
    ],
    ids=[
        "float", "str", "np-int64", "np-int32", "np-uint8", "np-float32",
        "0d-float", "1elem-float", "1elem-int",
    ],
)
def test_nearest_buoy_still_accepts_numeric_forms(client, lat):
    # (28, -90): 42040 at 220.6416 km beats 42001 at 235.3950 km.
    assert client._find_nearest_buoy({"lat": lat, "lon": -90.0}) == "42040"


def test_nearest_buoy_masked_value_still_refused(client):
    with pytest.warns(UserWarning):
        with pytest.raises(ValueError, match="finite"):
            client._find_nearest_buoy({"lat": np.ma.masked, "lon": -90.0})

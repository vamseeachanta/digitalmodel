"""#6339: a non-finite location gave KeyError: None from the nearest-buoy lookup."""

import numpy as np
import pytest

from digitalmodel.data_systems.data_procurement.metocean.api_clients.noaa_client import NOAAClient


@pytest.mark.parametrize("location", [
    {"lat": float("nan"), "lon": -90.0},
    {"lat": 28.0, "lon": float("nan")},
    {"lat": float("inf"), "lon": -90.0},
])
def test_non_finite_location_is_refused(location):
    with pytest.raises(ValueError, match="finite"):
        NOAAClient()._find_nearest_buoy(location)


def test_numpy_integer_location_at_a_buoy():
    # 42040 sits at (29.2, -88.2); the integer point (29, -88) is nearest to it.
    assert NOAAClient()._find_nearest_buoy({"lat": np.int32(29), "lon": np.int64(-88)}) == "42040"

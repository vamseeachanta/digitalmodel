"""Offline checks of NOAAClient._find_nearest_buoy.

The only earlier test (tests/workflows/integration/test_metocean_streaming.py::
test_nearest_buoy_selection) is in a module skipped unless RUN_LIVE_METOCEAN=1,
although it makes no network call, and it accepted any of the nine table ids,
so a method that returned the farthest buoy also passed.

Each buoy's own position must return that buoy (distance 0). The Gulf point
(28.0 N, 90.0 W) is nearest to 42040 by great-circle distance (haversine,
R = 6371.0088 km: 42040 220.6 km, 42001 235.4 km), but the method's planar
degree distance ranks 42001 first (2.1213 against 2.1633 degrees): issue #6331.
"""

import pytest

from digitalmodel.data_systems.data_procurement.metocean import NOAAClient

# Positions as listed in the method's table.
BUOYS = {
    "42001": (25.9, -89.7),
    "42002": (25.8, -93.6),
    "42003": (26.0, -85.6),
    "42019": (27.9, -95.4),
    "42020": (26.9, -96.7),
    "42035": (29.2, -94.4),
    "42036": (28.5, -84.5),
    "42039": (28.8, -86.0),
    "42040": (29.2, -88.2),
}


@pytest.mark.parametrize("buoy_id", sorted(BUOYS))
def test_a_buoy_position_returns_that_buoy(buoy_id):
    lat, lon = BUOYS[buoy_id]
    assert NOAAClient()._find_nearest_buoy({"lat": lat, "lon": lon}) == buoy_id


def test_point_off_texas_returns_corpus_christi():
    # (26.5 N, 96.0 W): 42020 is 0.81 deg away; the next, 42019, is 1.52 deg
    # (also nearest by great-circle distance, 82.5 km against 166.6 km).
    assert NOAAClient()._find_nearest_buoy({"lat": 26.5, "lon": -96.0}) == "42020"


class PlanarNearestBuoy(Exception):
    """The known #6331 result: 42001, the planar-degree nearest buoy."""


@pytest.mark.xfail(strict=True, raises=PlanarNearestBuoy, reason="planar degree distance, issue #6331")
def test_gulf_point_returns_the_great_circle_nearest_buoy():
    # Only the known wrong answer 42001 is an expected failure. Any other
    # exception, or any other buoy id, fails the test; 42040 makes the
    # strict marker fail as an unexpected pass once #6331 is fixed.
    result = NOAAClient()._find_nearest_buoy({"lat": 28.0, "lon": -90.0})
    if result == "42001":
        raise PlanarNearestBuoy(result)
    assert result == "42040"

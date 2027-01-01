"""Offline checks of NOAAClient._find_nearest_buoy.

The live integration test (tests/workflows/integration/test_metocean_streaming.py::
test_nearest_buoy_selection) is in a module skipped unless RUN_LIVE_METOCEAN=1,
although it makes no network call, and it accepted any of the nine table ids,
so a method that returned the farthest buoy also passed.

Each buoy's own position must return that buoy (distance 0), and a point
off Texas must return Corpus Christi. The method ranks by great-circle
(haversine) distance; the Gulf point (28.0 N, 90.0 W), where planar degree
distance and great-circle distance disagree (issue #6331), is covered by
test_noaa_nearest_buoy_6331.py::test_cos_latitude_case_picks_42040.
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
    # (26.5 N, 96.0 W): by great-circle distance (R = 6371.0088 km) 42020 is
    # 82.5 km away and the next, 42019, 166.6 km.
    assert NOAAClient()._find_nearest_buoy({"lat": 26.5, "lon": -96.0}) == "42020"

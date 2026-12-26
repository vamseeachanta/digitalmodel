"""West Africa region of the regional metocean catalogue (#7310): PIRATA 6S 8E daily wind.

The stored statistics come from the daily wind means of the PIRATA mooring at
6S 8E (NOAA PMEL ERDDAP dataset ``pmelTaoDyW``, served through the
coastwatch.pfeg.noaa.gov ERDDAP mirror, read 26 Dec 2026), held as
``data/regional_metocean/pirata_6s8e_daily_wind.csv``. Only wind-speed quality
codes 1 to 3 are used (the dataset's ``QWS_5401`` description). The sensor
row is ``depth = -4.0`` m (positive down), that is 4 m above the sea surface.
``WD_410`` is the direction the wind blows toward: it equals
``atan2(WU_422, WV_423)``; the stored sectors use the direction it blows from.
"""

import csv
import hashlib
import math
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    check_wind_resources,
    load_regional_metocean,
    summarise_daily_wind_file,
)

REGION = "west_africa_pirata_6s8e"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "pirata_6s8e_daily_wind.csv"
SHA256 = "82afc3236364275dc3d3491bb60315c67e7d14b27af62490ea7be54d26a825cf"


@pytest.fixture(scope="module")
def wind():
    return load_regional_metocean().regions[REGION]["wind_resource"]


def _valid_rows():
    with SERIES.open("r", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))[1:]  # the second header line holds the units
    return [r for r in rows if 1.0 <= float(r["QWS_5401"]) <= 3.0]


def test_held_file_is_the_erddap_response_read(wind):
    assert hashlib.sha256(SERIES.read_bytes()).hexdigest() == SHA256
    assert wind["series_file"] == "data/regional_metocean/pirata_6s8e_daily_wind.csv"
    assert wind["series_format"] == "gtmba_erddap_daily_wind"


def test_counts_and_mean_recounted_from_the_held_file(wind):
    valid = _valid_rows()
    assert len(valid) == 2061
    assert {r["depth"] for r in valid} == {"-4.0"}
    speeds = [float(r["WS_401"]) for r in valid]
    assert wind["record_hours"] == 2061 * 24  # one daily mean = 24 record hours
    assert wind["calm_hours"] == 0
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3)
    assert wind["max_m_s"] == max(speeds)
    assert wind["years_used"] == [2006, 2007, 2013, 2014, 2015, 2016, 2017, 2018, 2019]
    assert wind["height_m"] == 4.0
    assert wind["speed_resolution_m_s"] == 0.1


def test_direction_column_points_where_the_wind_goes():
    for r in _valid_rows():
        toward = math.degrees(math.atan2(float(r["WU_422"]), float(r["WV_423"]))) % 360.0
        assert abs((float(r["WD_410"]) - toward + 180.0) % 360.0 - 180.0) < 5.0


def test_sectors_are_from_directions_of_the_south_east_trades(wind):
    sectors = wind["sector_frequencies"]
    assert wind["direction_sector_count"] == 12 and len(sectors) == 12
    # 12 sectors of 30 deg centred on north: index 6 is 165 to 195 deg (from the south),
    # index 5 is 135 to 165 deg (from the south-south-east).
    assert max(range(12), key=sectors.__getitem__) == 6
    assert sectors[5] + sectors[6] > 0.5
    assert sum(sectors[9:]) + sum(sectors[:3]) < 0.01  # almost never from the north


def test_stored_statistics_equal_a_recomputation(wind):
    computed = summarise_daily_wind_file(SERIES, n_sectors=12)
    for key, value in computed.items():
        assert wind[key] == value, key
    assert REGION not in check_wind_resources()


def test_daily_basis_is_stated(wind):
    assert "daily means" in wind["averaging"]
    for gap in ("hourly", "gust", "extremes"):
        assert gap in wind["not_established"]

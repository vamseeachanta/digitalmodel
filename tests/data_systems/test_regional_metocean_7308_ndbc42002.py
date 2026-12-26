"""Gulf of Mexico point region at NDBC 42002 with its held Hs-Tp scatter (#7308).

Station 42002 (25.95 N 93.78 W, 3208 m) lies 0.05 deg south of the 26 N bound of
the API 2INT-MET West-Central region, so it is its own point region; the API
regions keep no scatter (test_regional_metocean_7308.py). Position, depth and
valid hours are read from the data/wave_scatter row, not retyped here.
"""

import json
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    extreme_values,
    load_regional_metocean,
    operational_cases,
)
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
REGION = "gom_west_ndbc_42002"
RECORD = "ndbc-42002-2019-2023"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def scatter_row():
    data = json.loads((ROOT / "data" / "wave_scatter" / "data.json").read_text(encoding="utf-8"))
    return next(row for row in data["records"] if row["id"] == RECORD)


def test_region_references_the_42002_scatter(catalogue, scatter_row):
    region = catalogue.regions[REGION]
    assert region["scatter_diagrams"] == [{"database": "wave_scatter", "record_id": RECORD}]
    station = scatter_row["station"]
    assert station["publisher_id"] == "42002"
    assert region["bounds"] == {
        "west_lon_deg": station["longitude_deg"], "east_lon_deg": station["longitude_deg"],
        "north_of_lat_deg": station["latitude_deg"], "south_of_lat_deg": station["latitude_deg"],
    }
    assert region["applicability"]["wave_min_water_depth_m"] == station["water_depth_m"] == 3208.0
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    assert region["current_profiles"] == [] and "wind_resource" not in region
    # Same source as the scatter row: NDBC public-domain historical stdmet files.
    source = catalogue.sources[region["citation_id"]]
    assert source["publisher"] == "NOAA National Data Buoy Center"
    assert "42002h2019" in source["edition_or_date"] and "42002h2023" in source["edition_or_date"]


def test_point_is_outside_the_api_west_central_region(catalogue, scatter_row):
    bounds = catalogue.regions["gom_west_central"]["bounds"]
    station = scatter_row["station"]
    assert bounds["west_lon_deg"] <= station["longitude_deg"] <= bounds["east_lon_deg"]
    assert station["latitude_deg"] < bounds["north_of_lat_deg"]


def test_operational_cases_cover_the_valid_hours(catalogue, scatter_row):
    cases = operational_cases(REGION, catalogue=catalogue)
    total = sum(sum(row) for row in scatter_row["counts"])
    assert total == scatter_row["record"]["valid_hours"] == 42_789
    assert len(cases) == sum(1 for row in scatter_row["counts"] for n in row if n)
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == total
    assert sum(c["environment"]["occurrence"]["probability"] for c in cases) == pytest.approx(1.0)
    for case in cases:
        assert case["case_id"].startswith(f"{REGION}-")
        assert case["load_case"]["region"] == REGION
        assert case["environment"]["water_depth_m"] == 3208.0
        assert case["environment"]["wind"]["value"] == NOT_ESTABLISHED
        validate_case_spec(case)


def test_no_extremes_are_claimed(catalogue):
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, REGION, 100)

"""Gulf of Mexico point regions at NDBC 42001 and 42040 with their held Hs-Tp scatter (#7308).

Both stations lie east of the -90.5 deg east bound of the held API 2INT-MET
West-Central region, so each is its own point region. Position, depth and valid
hours are read from the data/wave_scatter rows, not retyped here.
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
REGIONS = {
    "gom_mid_ndbc_42001": ("ndbc-42001-2019-2023", "42001", 3195.0, 18_626),
    "gom_shelf_edge_ndbc_42040": ("ndbc-42040-2019-2023", "42040", 192.0, 36_567),
}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _scatter_row(record):
    data = json.loads((ROOT / "data" / "wave_scatter" / "data.json").read_text(encoding="utf-8"))
    return next(row for row in data["records"] if row["id"] == record)


@pytest.mark.parametrize("region_id", sorted(REGIONS))
def test_region_references_its_scatter(catalogue, region_id):
    record, station_id, depth, _ = REGIONS[region_id]
    region = catalogue.regions[region_id]
    assert region["scatter_diagrams"] == [{"database": "wave_scatter", "record_id": record}]
    station = _scatter_row(record)["station"]
    assert station["publisher_id"] == station_id
    assert region["bounds"] == {
        "west_lon_deg": station["longitude_deg"], "east_lon_deg": station["longitude_deg"],
        "north_of_lat_deg": station["latitude_deg"], "south_of_lat_deg": station["latitude_deg"],
    }
    assert region["applicability"]["wave_min_water_depth_m"] == station["water_depth_m"] == depth
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    assert region["current_profiles"] == [] and "wind_resource" not in region
    source = catalogue.sources[region["citation_id"]]
    assert source["publisher"] == "NOAA National Data Buoy Center"
    assert f"{station_id}h2019" in source["edition_or_date"]
    assert f"{station_id}h2023" in source["edition_or_date"]


@pytest.mark.parametrize("region_id", sorted(REGIONS))
def test_point_is_east_of_the_api_west_central_region(catalogue, region_id):
    bounds = catalogue.regions["gom_west_central"]["bounds"]
    station = _scatter_row(REGIONS[region_id][0])["station"]
    assert station["longitude_deg"] > bounds["east_lon_deg"]


@pytest.mark.parametrize("region_id", sorted(REGIONS))
def test_operational_cases_cover_the_valid_hours(catalogue, region_id):
    record, _, depth, valid = REGIONS[region_id]
    row = _scatter_row(record)
    cases = operational_cases(region_id, catalogue=catalogue)
    total = sum(sum(r) for r in row["counts"])
    assert total == row["record"]["valid_hours"] == valid
    assert len(cases) == sum(1 for r in row["counts"] for n in r if n)
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == total
    assert sum(c["environment"]["occurrence"]["probability"] for c in cases) == pytest.approx(1.0)
    for case in cases:
        assert case["case_id"].startswith(f"{region_id}-")
        assert case["environment"]["water_depth_m"] == depth
        assert case["environment"]["wind"]["value"] == NOT_ESTABLISHED
        validate_case_spec(case)


@pytest.mark.parametrize("region_id", sorted(REGIONS))
def test_no_extremes_are_claimed(catalogue, region_id):
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, region_id, 100)

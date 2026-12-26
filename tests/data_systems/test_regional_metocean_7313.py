"""Western Australia buoy scatters as regions of the regional metocean catalogue (#7313)."""

import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.regional_metocean import (
    RegionalMetoceanError,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
    operational_cases,
)
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
SCATTER = ROOT / "data" / "wave_scatter"
# Region id -> data/wave_scatter row it references. Valid hours, station position and
# depth are read from the scatter row below, which recounts them from the DoT hourly
# extract (data/wave_scatter/series/); the values are not retyped here.
REGIONS = {
    "sw_australia_rottnest_island_02": "dotwa-rottnest-island-02-2005-2010",
    "nw_australia_exmouth": "dotwa-exmouth-2006-2009",
    "sw_australia_cape_naturaliste_02": "dotwa-cape-naturaliste-02-2011-2020",
}
# Valid hours stated in the #7313 slices (#7526 Rottnest Island 02, #7548 Exmouth,
# #7602 Cape Naturaliste 02).
VALID_HOURS = {
    "dotwa-rottnest-island-02-2005-2010": 50_202,
    "dotwa-exmouth-2006-2009": 21_555,
    "dotwa-cape-naturaliste-02-2011-2020": 81_384,
}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def scatter_rows():
    data = json.loads((SCATTER / "data.json").read_text(encoding="utf-8"))
    return {row["id"]: row for row in data["records"]}


@pytest.mark.parametrize("region_id,record_id", sorted(REGIONS.items()))
def test_region_references_its_scatter_row(catalogue, scatter_rows, region_id, record_id):
    region = catalogue.regions[region_id]
    assert region["scatter_diagrams"] == [{"database": "wave_scatter", "record_id": record_id}]
    station = scatter_rows[record_id]["station"]
    # A point region at the buoy, valid for waves from the buoy's water depth.
    assert region["bounds"] == {
        "west_lon_deg": station["longitude_deg"], "east_lon_deg": station["longitude_deg"],
        "north_of_lat_deg": station["latitude_deg"], "south_of_lat_deg": station["latitude_deg"],
    }
    assert region["applicability"]["wave_min_water_depth_m"] == station["water_depth_m"]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    assert region["current_profiles"] == [] and "wind_resource" not in region


@pytest.mark.parametrize("region_id,record_id", sorted(REGIONS.items()))
def test_region_cites_the_same_source_as_the_scatter_row(catalogue, region_id, record_id):
    scatter_sources = yaml.safe_load((SCATTER / "sources.yml").read_text(encoding="utf-8"))
    scatter_source = scatter_sources["citations"][record_id]
    region = catalogue.regions[region_id]
    source = catalogue.sources[region["citation_id"]]
    assert source["url"] == scatter_source["url"]
    assert source["title"] == scatter_source["title"]
    assert source["locators"][region_id] == region["locator"]


@pytest.mark.parametrize("region_id,record_id", sorted(REGIONS.items()))
def test_operational_cases_cover_every_valid_hour(catalogue, region_id, record_id):
    cases = operational_cases(region_id, catalogue=catalogue)
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == VALID_HOURS[record_id]
    assert sum(c["environment"]["occurrence"]["probability"] for c in cases) == pytest.approx(1.0)
    for case in cases:
        assert case["case_id"].startswith(f"{region_id}-")
        assert case["load_case"]["region"] == region_id
        assert case["environment"]["wind"]["value"] == "not established"
    validate_case_spec(cases[0])


@pytest.mark.parametrize("region_id", sorted(REGIONS))
def test_region_holds_no_extremes_and_says_why(catalogue, region_id):
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        extreme_values(catalogue, region_id, 100)
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        expand_metocean_cases([region_id], return_periods_years=[100], water_depths_m=[60.0],
                              catalogue=catalogue)
    reason = catalogue.regions[region_id]["not_established"]
    assert "extremes" in reason and "wave direction" in reason


def test_catalogue_still_records_north_west_shelf_cyclone_extremes_as_open(catalogue):
    # The Exmouth scatter does not establish cyclone extremes; the catalogue-level gap stays.
    assert "North West Shelf cyclone extremes" in catalogue.not_established["asia_pacific_extremes"]
    assert "tropical-cyclone extremes" in catalogue.regions["nw_australia_exmouth"]["not_established"]


def test_cape_naturaliste_region_names_the_uncounted_waverider_fl_years(catalogue):
    # Source attribute ``instrument``: the files up to 2010-02-10 name Datawell Waverider FL;
    # the 2010-02-11 to 2010-12-31 file names the MK III but lies before the 2011 window.
    reason = catalogue.regions["sw_australia_cape_naturaliste_02"]["not_established"]
    assert "2004-2010 files name another instrument" not in reason
    assert "up to 2010-02-10" in reason and "Waverider FL" in reason
    assert "2010-02-11 to 2010-12-31" in reason and "MK III" in reason


@pytest.mark.parametrize("region_id,record_id", sorted(REGIONS.items()))
def test_region_label_rounds_the_source_position_once(catalogue, region_id, record_id):
    # The label position is the source attribute (geospatial_lat_min, geospatial_lon_min,
    # quoted in the scatter citation) rounded once to 3 decimals. Rounding the 4-decimal
    # bounds again is wrong: 114.764455 -> 114.7645 -> 114.765, where the source gives 114.764.
    import re
    from decimal import ROUND_HALF_UP, Decimal

    scatter_sources = yaml.safe_load((SCATTER / "sources.yml").read_text(encoding="utf-8"))
    page = scatter_sources["citations"][record_id]["page"]
    lat = Decimal(re.search(r"geospatial_lat_min (-?\d+\.\d+)", page).group(1))
    lon = Decimal(re.search(r"geospatial_lon_min (-?\d+\.\d+)", page).group(1))
    assert lat < 0 and lon > 0  # southern and eastern hemispheres for all three WA buoys
    q = Decimal("0.001")
    text = f"({abs(lat).quantize(q, ROUND_HALF_UP)}S {lon.quantize(q, ROUND_HALF_UP)}E,"
    assert text in catalogue.regions[region_id]["label"]

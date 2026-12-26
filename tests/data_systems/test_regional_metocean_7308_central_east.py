"""Central and Eastern Gulf of Mexico extremes, API Bulletin 2INT-MET (May 2007) (#7308).

Values read on 2026-12-26 from the page images of the scanned bulletin posted
by Public.Resource.Org (the copy of the West and West Central re-read, same
SHA-256): Table 4.5.3-1A on printed p. 23 (PDF p. 33), Central Gulf of Mexico
(89.5W to 86.5W), and Table 4.5.4-1A on printed p. 29 (PDF p. 39), Eastern
Gulf of Mexico (85.5W to 82.5W). The text layer of the scan misreads some
cells (3.36 as "336", 2.34 as "234", 2.78 as "2.7R"); the page images govern.
"""

import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
)

# Return periods 10, 25, 50, 100, 200, 1000, 2000, 10000 years.
TABLES = {
    "gom_central": {
        "wind_1h_10m_m_s": [33.0, 40.1, 44.4, 48.0, 51.0, 60.0, 62.4, 67.2],
        "wind_gust_3s_10m_m_s": [46.9, 59.2, 66.9, 73.7, 79.4, 97.5, 102.5, 112.8],
        "hs_m": [10.0, 13.3, 14.8, 15.8, 16.5, 19.8, 20.5, 22.1],
        "hmax_m": [17.7, 23.5, 26.1, 27.9, 29.1, 34.9, 36.3, 39.1],
        "crest_elevation_m": [11.8, 15.7, 17.4, 18.6, 19.4, 23.0, 23.8, 25.6],
        "tp_s": [13.0, 14.4, 15.0, 15.4, 15.7, 17.2, 17.5, 18.2],
        "surface_current_m_s": [1.65, 2.00, 2.22, 2.40, 2.55, 3.00, 3.12, 3.36],
    },
    "gom_east": {
        "wind_1h_10m_m_s": [28.4, 33.0, 35.7, 38.4, 40.8, 48.0, 49.9, 55.8],
        "wind_gust_3s_10m_m_s": [39.4, 46.9, 51.5, 56.2, 60.4, 73.7, 77.3, 88.9],
        "hs_m": [8.2, 10.1, 11.1, 12.2, 12.9, 15.3, 15.9, 17.7],
        "hmax_m": [14.5, 17.9, 19.6, 21.6, 22.8, 26.9, 28.0, 31.2],
        "crest_elevation_m": [9.8, 12.0, 13.1, 14.5, 15.2, 17.8, 18.4, 20.4],
        "tp_s": [11.8, 12.7, 13.3, 13.7, 14.3, 15.6, 15.9, 16.8],
        "surface_current_m_s": [1.42, 1.65, 1.79, 1.92, 2.04, 2.40, 2.50, 2.78],
    },
}
LOCATORS = {"gom_central": "Table 4.5.3-1A", "gom_east": "Table 4.5.4-1A"}
BOUNDS = {"gom_central": (-89.5, -86.5), "gom_east": (-85.5, -82.5)}
PAGES = {"gom_central": "p. 23 (PDF page 33)", "gom_east": "p. 29 (PDF page 39)"}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.mark.parametrize("rid", sorted(TABLES))
def test_held_values_equal_the_bulletin_table(catalogue, rid):
    region = catalogue.regions[rid]
    assert region["citation_id"] == "api_2int_met_2007"
    assert region["locator"] == LOCATORS[rid]
    assert region["return_periods_years"] == [10, 25, 50, 100, 200, 1000, 2000, 10000]
    assert region["extremes"] == TABLES[rid]
    west, east = BOUNDS[rid]
    assert region["bounds"] == {"west_lon_deg": west, "east_lon_deg": east, "north_of_lat_deg": 26.0}
    assert region["applicability"] == {
        "wave_min_water_depth_m": 1000, "current_min_water_depth_m": 150, "wind_min_water_depth_m": 0}


def test_spot_values_by_return_period(catalogue):
    central = extreme_values(catalogue, "gom_central", 100)
    assert central["hs_m"]["value"] == 15.8
    assert central["wind_gust_3s_10m_m_s"]["value"] == 73.7
    assert central["hs_m"]["locator"] == "Table 4.5.3-1A"
    east = extreme_values(catalogue, "gom_east", 10000)
    assert east["surface_current_m_s"]["value"] == 2.78
    assert east["tp_s"]["locator"] == "Table 4.5.4-1A"


def test_the_two_regions_are_no_longer_named_gaps(catalogue):
    assert "gom_central" not in catalogue.not_established
    assert "gom_east" not in catalogue.not_established


def test_source_records_the_pages_read(catalogue):
    source = catalogue.sources["api_2int_met_2007"]
    for rid, locator in LOCATORS.items():
        assert source["locators"][rid] == locator
        assert PAGES[rid] in source["reread"]["pages"][rid]
    assert "112 of 112" in source["reread"]["result"]


@pytest.mark.parametrize("rid", sorted(TABLES))
def test_gaps_name_the_figures_and_surge(catalogue, rid):
    gap = catalogue.regions[rid]["not_established"]
    assert "below 1000 m" in gap and "surge" in gap and "scatter" in gap


def test_shallow_wave_stays_not_established(catalogue):
    cases = expand_metocean_cases(["gom_central", "gom_east"], return_periods_years=[100],
                                  water_depths_m=[500.0, 1500.0], catalogue=catalogue)
    assert len(cases) == 4
    by_id = {c["case_id"]: c["environment"] for c in cases}
    assert by_id["gom_central-rp100-wd500"]["wave"]["hs_m"]["value"] == NOT_ESTABLISHED
    assert by_id["gom_central-rp100-wd500"]["current"]["surface_current_m_s"]["value"] == 2.40
    assert by_id["gom_east-rp100-wd1500"]["wave"]["hs_m"]["value"] == 12.2

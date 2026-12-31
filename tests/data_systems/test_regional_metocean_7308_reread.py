"""Re-read of API Bulletin 2INT-MET (May 2007) Tables 4.5.1-1A and 4.5.2-1A (#7308).

Values re-read on 2026-12-26 from the scanned bulletin posted by
Public.Resource.Org as incorporated by reference in 30 CFR 250.901
(https://law.resource.org/pub/us/cfr/ibr/002/api.2int-met.2007.pdf,
SHA-256 9efe9500...c420): Table 4.5.1-1A on printed p. 11 (PDF p. 21) and
Table 4.5.2-1A on printed p. 17 (PDF p. 27), checked on the page images.
The applicability limits from the scan await independent verification.
"""

import pytest

from digitalmodel.data_systems.regional_metocean import (
    expand_metocean_cases,
    load_regional_metocean,
)

# Return periods 10, 25, 50, 100, 200, 1000, 2000, 10000 years.
REREAD = {
    "gom_west": {
        "wind_1h_10m_m_s": [22.5, 31.2, 36.0, 39.9, 43.0, 49.9, 51.9, 57.9],
        "wind_gust_3s_10m_m_s": [30.2, 43.9, 52.0, 58.8, 64.4, 77.3, 81.2, 93.1],
        "hs_m": [6.8, 9.8, 11.3, 13.1, 13.7, 16.4, 17.0, 19.0],
        "hmax_m": [12.0, 17.3, 20.0, 23.1, 24.2, 28.9, 30.1, 33.6],
        "crest_elevation_m": [8.0, 11.4, 13.1, 15.2, 16.0, 18.9, 19.6, 21.7],
        "tp_s": [12.2, 13.8, 14.4, 15.1, 15.3, 16.7, 17.1, 18.0],
        "surface_current_m_s": [1.13, 1.56, 1.80, 2.00, 2.15, 2.49, 2.59, 2.89],
    },
    "gom_west_central": {
        "wind_1h_10m_m_s": [24.9, 30.4, 34.3, 38.1, 41.6, 47.6, 49.3, 55.2],
        "wind_gust_3s_10m_m_s": [33.9, 42.6, 49.1, 55.6, 61.8, 72.9, 76.1, 87.7],
        "hs_m": [8.1, 10.2, 11.5, 12.3, 13.5, 15.4, 16.0, 17.8],
        "hmax_m": [14.3, 18.0, 20.3, 21.7, 23.8, 27.2, 28.2, 31.5],
        "crest_elevation_m": [9.6, 12.0, 13.5, 14.5, 15.9, 18.0, 18.6, 20.7],
        "tp_s": [12.6, 13.6, 14.2, 14.4, 14.8, 15.8, 16.1, 17.0],
        "surface_current_m_s": [1.25, 1.52, 1.72, 1.91, 2.08, 2.38, 2.46, 2.76],
    },
}
PAGES = {"gom_west": "p. 11", "gom_west_central": "p. 17"}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.mark.parametrize("rid", sorted(REREAD))
def test_held_values_equal_the_reread_table(catalogue, rid):
    region = catalogue.regions[rid]
    assert region["return_periods_years"] == [10, 25, 50, 100, 200, 1000, 2000, 10000]
    assert set(region["extremes"]) == set(REREAD[rid])
    for key, values in REREAD[rid].items():
        assert region["extremes"][key] == values, key


def test_source_records_the_reread(catalogue):
    source = catalogue.sources["api_2int_met_2007"]
    reread = source["reread"]
    assert reread["date"] == "2026-12-26"
    assert reread["copy_url"] == (
        "https://law.resource.org/pub/us/cfr/ibr/002/api.2int-met.2007.pdf")
    assert reread["copy_sha256"] == (
        "9efe95008a081b965245c54fe3107ef0cbcf9656a5a103231d83359e8503c420")
    for rid, page in PAGES.items():
        assert page in reread["pages"][rid]
    assert "56 of 56" in reread["result"]
    assert "assumed" in reread["pages"]["regions"]
    assert "assumed" in reread["result"] and "figure" in reread["result"]
    # The cited url stays the official Federal Register record (#7455 point 2).
    assert source["url"].startswith("https://www.govinfo.gov/")


@pytest.mark.parametrize("rid", sorted(REREAD))
def test_depth_latitude_and_figure_coverage_remain_assumed(catalogue, rid):
    region = catalogue.regions[rid]
    status = region["applicability_status"]
    assert status.startswith("assumed")
    assert "re-read 2026-12-26" in status and PAGES[rid] in status
    assert all(term in status for term in ("1000 m", "150 m", "26N", "figures only"))
    assert "assumed" in region["label"] and "26N" in region["label"]
    assert "assumed" in region["not_established"]


def test_depth_refusal_reason_names_the_reread(catalogue):
    (case,) = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                    water_depths_m=[500.0], catalogue=catalogue)
    reason = case["environment"]["wave"]["hs_m"]["reason"]
    assert "1000 m" in reason and "assumed" in reason and "re-read 2026-12-26" in reason

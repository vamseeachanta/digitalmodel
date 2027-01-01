"""Regional metocean, Asia-Pacific (#7311): PIL100 current profile, North West Shelf.

Stored values were computed by ``scripts/data/imos_current_profile.py`` from the
IMOS ANMN PIL100 hourly velocity product (FV02, 2012-02-20 to 2014-08-17, five
upward-looking ADCP deployments, sha256 44bf8c24...) with 8 m bins from 6 m to
86 m, so each bin holds one ADCP cell (cells are 8 m apart).
"""

import pytest

from digitalmodel.data_systems.regional_metocean import (
    CURRENT_STATISTICS,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    current_profile_cases,
    expand_current_profile_matrix,
    extreme_values,
    load_regional_metocean,
)

REGION = "nw_australia_pilbara_pil100"
PROFILE = "pil100-2012-2014-hourly"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _profile(catalogue):
    (profile,) = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE]
    return profile


def test_spot_values_of_the_stored_profile(catalogue):
    profile = _profile(catalogue)
    assert profile["source_file_sha256"] == (
        "44bf8c242ce9083c85837ab6a41eb14183d1ecfd0598d1ab10d5871329cb36de")
    assert profile["site_water_depth_m"] == 100
    assert profile["record_hours"] == 21467
    assert profile["bin_size_m"] == 8
    by_depth = {b["depth_m"]: b for b in profile["bins"]}
    assert sorted(by_depth) == [18.0, 26.0, 34.0, 42.0, 50.0, 58.0, 66.0, 74.0, 82.0]
    assert by_depth[18.0]["mean_m_s"] == 0.251
    assert by_depth[18.0]["p99_m_s"] == 0.613
    assert by_depth[42.0]["p90_m_s"] == 0.397
    assert by_depth[82.0]["p50_m_s"] == 0.174
    assert by_depth[82.0]["max_m_s"] == 0.896


def test_each_bin_holds_about_one_sample_per_record_hour(catalogue):
    profile = _profile(catalogue)
    for b in profile["bins"]:
        assert abs(b["samples"] - profile["record_hours"]) <= 0.001 * profile["record_hours"]
        assert b["p50_m_s"] <= b["p90_m_s"] <= b["p99_m_s"] <= b["max_m_s"]


def test_profile_cites_its_own_file(catalogue):
    profile = _profile(catalogue)
    source = catalogue.sources[profile["citation_id"]]
    assert "PIL100" in source["url"]
    assert "PIL100" in profile["locator"]
    assert "CC BY 4.0" in source["licence"] or "4.0" in source["licence"]


def test_region_holds_no_extremes(catalogue):
    with pytest.raises(RegionalMetoceanError, match=NOT_ESTABLISHED):
        extreme_values(catalogue, REGION, 100)
    assert "cyclone" in catalogue.regions[REGION]["not_established"]


def test_cases_and_worked_matrix(catalogue):
    (case,) = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[0.0],
                                    catalogue=catalogue)
    assert case["environment"]["water_depth_m"] == 100
    assert case["environment"]["current"]["profile"][0] == {"depth_m": 18.0, "speed_m_s": 0.433}
    cases = expand_current_profile_matrix(
        ["nw_australia_pilbara_pil200", REGION], statistics=CURRENT_STATISTICS,
        directions_deg=[0.0, 90.0, 180.0], catalogue=catalogue)
    assert len(cases) == 2 * len(CURRENT_STATISTICS) * 3 == 30
    assert len({c["case_id"] for c in cases}) == 30

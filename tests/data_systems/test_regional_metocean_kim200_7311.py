"""Regional metocean, Asia-Pacific (#7311): KIM200 current profile, Kimberley shelf.

Stored values were computed by ``scripts/data/imos_current_profile.py`` from the
IMOS ANMN KIM200 hourly velocity product (FV02, 2012-02-02 to 2014-08-27, five
upward-looking ADCP deployments, sha256 76b518ac...) with 10 m bins from 3 m to
183 m, so each bin holds one ADCP cell (cells are 10 m apart; the deepest cell of
the five deployments lies between 176.5 m and 179.6 m).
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

REGION = "nw_australia_kimberley_kim200"
PROFILE = "kim200-2012-2014-hourly"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _profile(catalogue):
    (profile,) = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE]
    return profile


def test_spot_values_of_the_stored_profile(catalogue):
    profile = _profile(catalogue)
    assert profile["source_file_sha256"] == (
        "76b518acb1d86735ec6fd21fc5a069ab7648b446a7bc39c8c4ab8eb4e79257ac")
    assert profile["site_water_depth_m"] == 200
    assert profile["record_hours"] == 17791
    assert profile["bin_size_m"] == 10
    by_depth = {b["depth_m"]: b for b in profile["bins"]}
    assert sorted(by_depth) == [28.0 + 10.0 * k for k in range(16)]
    assert by_depth[28.0]["mean_m_s"] == 0.240
    assert by_depth[38.0]["max_m_s"] == 1.468
    assert by_depth[98.0]["p90_m_s"] == 0.410
    assert by_depth[178.0]["p99_m_s"] == 0.682
    assert by_depth[178.0]["p50_m_s"] == 0.242


def test_each_bin_holds_about_one_sample_per_record_hour(catalogue):
    profile = _profile(catalogue)
    for b in profile["bins"]:
        assert abs(b["samples"] - profile["record_hours"]) <= 0.005 * profile["record_hours"]
        assert b["p50_m_s"] <= b["p90_m_s"] <= b["p99_m_s"] <= b["max_m_s"]


def test_profile_cites_its_own_file(catalogue):
    profile = _profile(catalogue)
    source = catalogue.sources[profile["citation_id"]]
    assert "KIM200" in source["url"]
    assert "KIM200" in profile["locator"]
    assert "4.0" in source["licence"]


def test_region_holds_no_extremes(catalogue):
    with pytest.raises(RegionalMetoceanError, match=NOT_ESTABLISHED):
        extreme_values(catalogue, REGION, 100)
    assert "cyclone" in catalogue.regions[REGION]["not_established"]


def test_cases_and_worked_matrix(catalogue):
    (case,) = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[0.0],
                                    catalogue=catalogue)
    assert case["environment"]["water_depth_m"] == 200
    assert case["environment"]["current"]["profile"][0] == {"depth_m": 28.0, "speed_m_s": 0.391}
    regions = ["nw_australia_pilbara_pil200", "nw_australia_pilbara_pil100", REGION]
    cases = expand_current_profile_matrix(
        regions, statistics=CURRENT_STATISTICS, directions_deg=[0.0, 90.0, 180.0],
        catalogue=catalogue)
    assert len(cases) == 3 * len(CURRENT_STATISTICS) * 3 == 45
    assert len({c["case_id"] for c in cases}) == 45

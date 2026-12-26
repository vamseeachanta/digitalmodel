"""Regional metocean extremes, Gulf of Mexico first slice (#7308)."""

import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
)

RAW = Path(__file__).resolve().parents[2] / "data" / "vessels" / "raw" / "support__metocean.json"
# Field of the earlier transcription -> parameter key of the regional catalogue.
RAW_FIELDS = {
    "Hs_m_by_RP": "hs_m", "Hmax_m_by_RP": "hmax_m", "max_crest_elev_m_by_RP": "crest_elevation_m",
    "Tp_peak_spectral_s_by_RP": "tp_s", "wind_1hr_10m_ms_by_RP": "wind_1h_10m_m_s",
    "wind_3s_gust_ms_by_RP": "wind_gust_3s_10m_m_s",
    "surface_current_ms_by_RP": "surface_current_m_s",
}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def test_spot_values_match_the_cited_tables(catalogue):
    west = extreme_values(catalogue, "gom_west", 100)
    # API Bulletin 2INT-MET (2007) Table 4.5.1-1A, 100-year column.
    assert west["hs_m"]["value"] == 13.1
    assert west["tp_s"]["value"] == 15.1
    assert west["wind_1h_10m_m_s"]["value"] == 39.9
    assert west["surface_current_m_s"]["value"] == 2.00
    assert west["hs_m"]["locator"] == "Table 4.5.1-1A"
    west_central = extreme_values(catalogue, "gom_west_central", 100)
    # Table 4.5.2-1A, 100-year column.
    assert west_central["hs_m"]["value"] == 12.3
    assert west_central["wind_gust_3s_10m_m_s"]["value"] == 55.6
    assert extreme_values(catalogue, "gom_west_central", 10000)["hmax_m"]["value"] == 31.5


def test_every_value_equals_the_earlier_transcription(catalogue):
    raw = json.loads(RAW.read_text(encoding="utf-8"))
    by_region = {r["fields"]["region"]: r["fields"] for r in raw["records"]
                 if "2INT-MET" in r["fields"].get("data_basis", "")}
    assert len(by_region) == 2
    for region in catalogue.regions.values():
        if region["citation_id"] != "api_2int_met_2007":
            continue  # other regions are checked in their own test modules
        if region["transcribed_region"].startswith("not transcribed"):
            continue  # Central and Eastern: test_regional_metocean_7308_central_east.py
        fields = by_region[region["transcribed_region"]]
        periods = [int(p) for p in fields["return_periods_yr"].split(" / ")]
        assert periods == region["return_periods_years"]
        for raw_key, key in RAW_FIELDS.items():
            expected = [float(v) for v in fields[raw_key].split(" / ")]
            assert region["extremes"][key] == expected, (region["id"], key)


def test_bulletin_regions_name_their_gaps(catalogue):
    # Central and Eastern now hold Tables 4.5.3-1A and 4.5.4-1A (#7308).
    for region in catalogue.regions.values():
        if region["citation_id"] != "api_2int_met_2007":
            continue
        assert region["scatter_diagrams"] == []
        assert region["current_profiles"] == []
        assert "scatter" in region["not_established"]


def test_worked_matrix_count_and_applicability(catalogue):
    cases = expand_metocean_cases(
        ["gom_west", "gom_west_central"], return_periods_years=[10, 100, 1000],
        water_depths_m=[500.0, 1000.0, 2000.0], catalogue=catalogue)
    assert len(cases) == 2 * 3 * 3 == 18
    assert len({c["case_id"] for c in cases}) == 18
    by_id = {c["case_id"]: c for c in cases}
    shallow = by_id["gom_west-rp100-wd500"]["environment"]
    # Waves are listed for water depth >= 1000 m only; currents for >= 150 m.
    assert shallow["wave"]["hs_m"]["value"] == NOT_ESTABLISHED
    assert "1000 m" in shallow["wave"]["hs_m"]["reason"]
    assert shallow["current"]["surface_current_m_s"]["value"] == 2.00
    assert shallow["wind"]["wind_1h_10m_m_s"]["value"] == 39.9
    deep = by_id["gom_west_central-rp1000-wd2000"]["environment"]
    assert deep["wave"]["hs_m"]["value"] == 15.4
    assert deep["wave"]["tp_s"]["value"] == 15.8
    assert deep["water_depth_m"] == 2000.0
    assert by_id["gom_west-rp10-wd1000"]["environment"]["wave"]["hs_m"]["value"] == 6.8
    assert set(by_id["gom_west-rp10-wd1000"]) == {"case_id", "environment", "load_case", "method",
                                                  "not_covered"}
    assert by_id["gom_west-rp10-wd1000"]["load_case"]["combination"] == "independent extremes"


def test_unlisted_return_period_is_not_interpolated(catalogue):
    with pytest.raises(RegionalMetoceanError, match="not listed"):
        extreme_values(catalogue, "gom_west", 500)
    with pytest.raises(RegionalMetoceanError, match="unknown region"):
        extreme_values(catalogue, "gom_south", 100)


@pytest.mark.parametrize("depths", [[], [0.0], [-1.0], [math.inf], [True], ["1000"]])
def test_invalid_water_depths_are_refused(catalogue, depths):
    with pytest.raises(RegionalMetoceanError, match="water_depths_m"):
        expand_metocean_cases(["gom_west"], return_periods_years=[100],
                              water_depths_m=depths, catalogue=catalogue)


def _copy(tmp_path):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    return target


def test_series_length_mismatch_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["regions"][0]["extremes"]["hs_m"].pop()
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="hs_m has 7 values"):
        load_regional_metocean(target)


def test_unknown_citation_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["regions"][0]["citation_id"] = "nowhere"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="sources.yml"):
        load_regional_metocean(target)


def test_schema_violation_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["regions"][0]["extremes"]["hs_m"][0] = -1.0
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="validation failed"):
        load_regional_metocean(target)

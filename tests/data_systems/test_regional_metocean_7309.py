"""Regional metocean extremes, North Sea first slice (#7309)."""

import json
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
REGION = "north_sea_buchan_deep"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _raw_fields():
    raw = json.loads(RAW.read_text(encoding="utf-8"))
    (record,) = [r for r in raw["records"] if "Buchan Deep" in r["name"]]
    return record["fields"]


def test_spot_values_match_the_cited_tables(catalogue):
    # Hywind Buchan Deep Metocean Design Basis RE2014-002 Rev 2, Table 3.8 (Hs, associated Tp)
    # and Table 2.11 (1-hour mean wind at 10 m), omni-directional rows.
    rp100 = extreme_values(catalogue, REGION, 100)
    assert rp100["hs_m"]["value"] == 13.8
    assert rp100["tp_associated_mean_s"]["value"] == 16.5
    assert rp100["tp_associated_p5_s"]["value"] == 14.6
    assert rp100["tp_associated_p95_s"]["value"] == 18.6
    rp1 = extreme_values(catalogue, REGION, 1)
    assert rp1["hs_m"]["value"] == 7.8
    assert rp1["wind_1h_10m_m_s"]["value"] == 26.5
    assert extreme_values(catalogue, REGION, 50)["wind_1h_10m_m_s"]["value"] == 31.0


def test_values_not_given_by_the_source_are_not_established(catalogue):
    rp100 = extreme_values(catalogue, REGION, 100)
    assert rp100["wind_1h_10m_m_s"]["value"] == NOT_ESTABLISHED
    assert "100-year" in rp100["wind_1h_10m_m_s"]["reason"]
    rp10 = extreme_values(catalogue, REGION, 10)
    assert rp10["tp_associated_mean_s"]["value"] == NOT_ESTABLISHED
    assert rp10["hs_m"]["value"] == 9.4
    # Surface current is left out: the transcribed value is a sector value.
    assert "surface_current_m_s" not in rp10
    assert "surface current" in catalogue.regions[REGION]["not_established"]


def test_every_value_equals_the_earlier_transcription(catalogue):
    fields = _raw_fields()
    extremes = catalogue.regions[REGION]["extremes"]
    assert catalogue.regions[REGION]["return_periods_years"] == [1, 10, 50, 100]
    assert extremes["hs_m"] == [float(fields[f"Hs_omni_{rp}yr_m"]) for rp in (1, 10, 50, 100)]
    assert extremes["wind_1h_10m_m_s"][:3] == [
        float(fields[f"wind_1hr_10m_omni_{rp}yr_ms"]) for rp in (1, 10, 50)]
    for rp, index in ((50, 2), (100, 3)):
        # Transcribed as "mean (P5 x / P95 y)".
        text = fields[f"Tp_associated_mean_s_at_Hs{rp}"]
        mean, rest = text.split(" (P5 ")
        p5, p95 = rest.rstrip(")").split(" / P95 ")
        assert extremes["tp_associated_mean_s"][index] == float(mean)
        assert extremes["tp_associated_p5_s"][index] == float(p5)
        assert extremes["tp_associated_p95_s"][index] == float(p95)


def test_worked_matrix_count_and_site_depth_range(catalogue):
    cases = expand_metocean_cases(
        [REGION], return_periods_years=[1, 10, 50, 100],
        water_depths_m=[100.0, 120.0, 140.0], catalogue=catalogue)
    assert len(cases) == 4 * 3 == 12
    assert len({c["case_id"] for c in cases}) == 12
    by_id = {c["case_id"]: c for c in cases}
    case = by_id[f"{REGION}-rp50-wd120"]["environment"]
    assert case["wave"]["hs_m"]["value"] == 10.9
    assert case["wave"]["tp_associated_mean_s"]["value"] == 14.6
    assert case["wind"]["wind_1h_10m_m_s"]["value"] == 31.0
    assert case["current"] == {}
    # The design basis is for a 100-140 m site; other depths are not established.
    deep = expand_metocean_cases([REGION], return_periods_years=[100], water_depths_m=[300.0],
                                 catalogue=catalogue)[0]["environment"]
    assert deep["wave"]["hs_m"]["value"] == NOT_ESTABLISHED
    assert "140 m" in deep["wave"]["hs_m"]["reason"]
    assert deep["wind"]["wind_1h_10m_m_s"]["value"] == NOT_ESTABLISHED


def test_gulf_of_mexico_cases_are_unchanged(catalogue):
    deep = extreme_values(catalogue, "gom_west_central", 1000)
    assert deep["hs_m"]["value"] == 15.4
    assert "reason" not in deep["hs_m"]


def _copy(tmp_path):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    return target


def _edit(target, change):
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    change(next(r for r in data["regions"] if r["id"] == REGION))
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")


def test_a_series_with_no_value_is_refused(tmp_path):
    target = _copy(tmp_path)
    _edit(target, lambda r: r["extremes"].update(hs_m=[None, None, None, None]))
    with pytest.raises(RegionalMetoceanError, match="hs_m has no listed value"):
        load_regional_metocean(target)


def test_maximum_depth_below_minimum_is_refused(tmp_path):
    target = _copy(tmp_path)
    _edit(target, lambda r: r["applicability"].update(max_water_depth_m=50))
    with pytest.raises(RegionalMetoceanError, match="max_water_depth_m"):
        load_regional_metocean(target)

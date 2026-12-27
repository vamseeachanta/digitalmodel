"""After-merge read of #7455: source status, assumed limits, case ids, input domains."""

import datetime as dt
import json
import math
import shutil

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
)

GOM = ("gom_west", "gom_west_central")


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _copy(tmp_path):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    return target


# Point 1: the bulletin is a historical API publication, no longer in 30 CFR 250.198.
def test_source_status_records_the_supersession(catalogue):
    source = catalogue.sources["api_2int_met_2007"]
    assert "historical" in source["status"]
    assert "73 FR 20166" in source["status"]
    assert "API RP 2MET" in source["status"] and "January 2021" in source["status"]
    assert "posted publicly as a document incorporated" not in source["licence"]
    for rid in GOM:
        assert "superseded" in catalogue.regions[rid]["basis"]
        assert "superseded" in extreme_values(catalogue, rid, 100)["hs_m"]["citation"]


def test_emitted_cases_carry_the_supersession(catalogue):
    (case,) = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                    water_depths_m=[1000.0], catalogue=catalogue)
    assert "superseded" in case["environment"]["wind"]["wind_1h_10m_m_s"]["citation"]
    assert "superseded" in case["not_covered"]


# Point 2: no unofficial copy is cited; the public reference is the Federal Register record.
def test_citation_is_bibliographic_with_the_official_record(catalogue):
    source = catalogue.sources["api_2int_met_2007"]
    assert "law.resource.org" not in source["url"]
    assert source["url"].startswith("https://www.govinfo.gov/")
    assert "1st ed" in source["edition_or_date"]
    assert "not checked against an API copy" in source["note"]


# Point 3: the limits carry their status in data and output. Since the
# 2026-12-26 re-read (#7308) the depth and latitude limits are re-read; what
# remains unchecked stays marked assumed.
def test_applicability_limits_carry_their_status(catalogue):
    for rid in GOM:
        region = catalogue.regions[rid]
        assert region["applicability_status"].startswith("re-read 2026-12-26")
        assert "26N" in region["applicability_status"]
        assert "assumed (from the 2026-06-18 transcription, not re-read)" in (
            region["applicability_status"])
    (case,) = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                    water_depths_m=[500.0], catalogue=catalogue)
    reason = case["environment"]["wave"]["hs_m"]["reason"]
    assert "1000 m" in reason
    assert "re-read 2026-12-26" in reason


# Point 4: ids never collide; duplicate selections are refused.
def test_case_ids_are_unique_across_the_wave_threshold(catalogue):
    cases = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                  water_depths_m=[999.9999, 1000.0, 1000.0001],
                                  catalogue=catalogue)
    ids = [c["case_id"] for c in cases]
    assert ids == ["gom_west-rp100-wd999.9999", "gom_west-rp100-wd1000",
                   "gom_west-rp100-wd1000.0001"]
    assert cases[0]["environment"]["wave"]["hs_m"]["value"] == NOT_ESTABLISHED
    assert cases[1]["environment"]["wave"]["hs_m"]["value"] == 13.1
    big = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                water_depths_m=[1234567.0, 1234568.0], catalogue=catalogue)
    assert [c["case_id"] for c in big] == ["gom_west-rp100-wd1234567",
                                           "gom_west-rp100-wd1234568"]


@pytest.mark.parametrize("kwargs", [
    {"region_ids": ["gom_west", "gom_west"]},
    {"return_periods_years": [100, 100]},
    {"return_periods_years": [100, 100.0]},
    {"water_depths_m": [1000.0, 1000]},
])
def test_duplicate_selections_are_refused(catalogue, kwargs):
    args = {"region_ids": ["gom_west"], "return_periods_years": [100],
            "water_depths_m": [1000.0], **kwargs}
    with pytest.raises(RegionalMetoceanError, match="duplicate"):
        expand_metocean_cases(args.pop("region_ids"), catalogue=catalogue, **args)


# Point 5: NaN, Infinity and overflowing numbers in data.json are refused.
@pytest.mark.parametrize("literal", ["NaN", "Infinity", "-Infinity", "1e400"])
def test_non_finite_series_value_is_refused(tmp_path, literal):
    target = _copy(tmp_path)
    text = (target / "data.json").read_text(encoding="utf-8")
    assert '"hs_m": [6.8, 9.8,' in text
    text = text.replace('"hs_m": [6.8, 9.8,', f'"hs_m": [{literal}, 9.8,', 1)
    (target / "data.json").write_text(text, encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="finite"):
        load_regional_metocean(target)


def test_fully_missing_column_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["regions"][0]["extremes"]["hs_m"] = [None] * 8
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="hs_m has no listed value"):
        load_regional_metocean(target)


def test_sources_file_that_is_not_a_mapping_is_refused(tmp_path):
    target = _copy(tmp_path)
    (target / "sources.yml").write_text(yaml.safe_dump(["a", "b"]), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="sources.yml"):
        load_regional_metocean(target)


# Input domains (validate.positive / validate.finite_values).
BAD_SCALARS = [True, np.bool_(True), None, math.nan, math.inf, 0, -10, "100", b"100",
               np.timedelta64(100), np.datetime64("2026-01-01"), dt.timedelta(days=100),
               dt.datetime(2026, 1, 1), 100 + 0j, np.ma.masked, 100.5, 10 ** 400]


@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_extreme_values_refuses_a_bad_return_period(catalogue, value):
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, "gom_west", value)


@pytest.mark.parametrize("value", [100, 100.0, np.int64(100), np.float64(100.0),
                                   np.array(100)], ids=repr)
def test_extreme_values_accepts_numpy_and_integral_periods(catalogue, value):
    values = extreme_values(catalogue, "gom_west", value)
    assert values["hs_m"]["value"] == 13.1
    assert values["hs_m"]["return_period_years"] == 100
    assert type(values["hs_m"]["return_period_years"]) is int


@pytest.mark.parametrize("region", [None, ["gom_west"], 1, b"gom_west", "", "GOM_WEST"],
                         ids=repr)
def test_extreme_values_refuses_a_bad_region(catalogue, region):
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, region, 100)


BAD_SEQUENCES = [None, 1000.0, "1000", [], [None], [math.nan], [math.inf], [0.0], [-1.0],
                 [True], [np.bool_(True)], ["1000"], [np.timedelta64(1000)],
                 [np.datetime64("2026-01-01")], [dt.timedelta(1)], [1000 + 0j],
                 [10 ** 400], [[1000.0]], np.ma.masked_array([1000.0, 2000.0], [0, 1]),
                 np.array([1000, 2000], dtype="m8[s]"), np.array([True])]


@pytest.mark.parametrize("depths", BAD_SEQUENCES, ids=repr)
def test_bad_water_depths_are_refused(catalogue, depths):
    with pytest.raises(RegionalMetoceanError, match="water_depths_m"):
        expand_metocean_cases(["gom_west"], return_periods_years=[100],
                              water_depths_m=depths, catalogue=catalogue)


@pytest.mark.parametrize("periods", BAD_SEQUENCES + [[100.5]], ids=repr)
def test_bad_return_periods_are_refused(catalogue, periods):
    with pytest.raises(RegionalMetoceanError, match="return_periods_years"):
        expand_metocean_cases(["gom_west"], return_periods_years=periods,
                              water_depths_m=[1000.0], catalogue=catalogue)


@pytest.mark.parametrize("ids", [None, "gom_west", [], [["gom_west"]], [None], [1]], ids=repr)
def test_bad_region_ids_are_refused(catalogue, ids):
    with pytest.raises(RegionalMetoceanError, match="region"):
        expand_metocean_cases(ids, return_periods_years=[100], water_depths_m=[1000.0],
                              catalogue=catalogue)


def test_numpy_integer_depths_and_periods_are_accepted(catalogue):
    cases = expand_metocean_cases(["gom_west"], return_periods_years=np.array([10, 100]),
                                  water_depths_m=np.arange(1000, 3000, 1000),
                                  catalogue=catalogue)
    assert [c["case_id"] for c in cases] == [
        "gom_west-rp10-wd1000", "gom_west-rp10-wd2000",
        "gom_west-rp100-wd1000", "gom_west-rp100-wd2000"]
    assert cases[2]["environment"]["wave"]["hs_m"]["value"] == 13.1
    assert type(cases[0]["load_case"]["return_period_years"]) is int
    assert type(cases[0]["environment"]["water_depth_m"]) is float


# Round 2, point 1: the RP 2SK longitude cross-check is unchecked, so it sits
# inside the assumed list and is never stated as fact.
def test_rp_2sk_longitude_clause_is_inside_the_assumed_list(catalogue):
    prefix = "assumed (from the 2026-06-18 transcription, not re-read): "
    for rid in GOM:
        status = catalogue.regions[rid]["applicability_status"]
        assumed_list = status[status.index(prefix) + len(prefix):]
        assert ";" not in assumed_list
        assert "agreement of the longitude bounds with API RP 2SK" in assumed_list
        assert "bounds agree with" not in status
    (case,) = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                    water_depths_m=[500.0], catalogue=catalogue)
    assert "bounds agree with" not in case["environment"]["wave"]["hs_m"]["reason"]


# Round 2, point 2: extreme_values runs one return-period guard, not two.
def test_extreme_values_checks_the_return_period_once(catalogue, monkeypatch):
    import digitalmodel.data_systems.regional_metocean as rm

    calls = []
    original = rm.validate.positive

    def counting(name, value, *args, **kwargs):
        calls.append(name)
        return original(name, value, *args, **kwargs)

    monkeypatch.setattr(rm.validate, "positive", counting)
    assert extreme_values(catalogue, "gom_west", np.int32(100))["hs_m"]["value"] == 13.1
    assert calls == ["return_period_years"]

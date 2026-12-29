"""Follow-up to #7520 (after-merge read): PIL200 site depth basis and record dates."""

import datetime as dt
import json
import shutil

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    RegionalMetoceanError,
    current_profile_cases,
    load_regional_metocean,
    summarise_daily_current_file,
)

REGION = "nw_australia_pilbara_pil200"
PROFILE = "pil200-2012-2014-hourly"
# FV01 attribute site_depth_at_deployment of PIL200-1202, 1208, 1301, 1307 and 1402
# (AODN THREDDS .das headers, read 2026-12-27).
DEPLOYMENT_DEPTHS_M = [200.0, 202.0, 206.0, 206.0, 208.0]


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _profile(data):
    (region,) = [r for r in data["regions"] if r["id"] == REGION]
    (profile,) = [p for p in region["current_profiles"] if p["id"] == PROFILE]
    return region, profile


def _load_mutated(tmp_path, change):
    folder = tmp_path / "rm"
    shutil.copytree(DATA_DIR, folder)
    data = json.loads((folder / "data.json").read_text(encoding="utf-8"))
    change(*_profile(data))
    (folder / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return load_regional_metocean(folder)


# --- Point 1: the site depth is a 200-208 m range, 200 m is an assumed case depth ---

def test_site_depth_range_is_the_deployment_metadata(catalogue):
    profile = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE][0]
    assert profile["site_depths_at_deployment_m"] == DEPLOYMENT_DEPTHS_M
    assert profile["site_water_depth_m"] == 200
    assert profile["site_water_depth_basis"].startswith("assumed: site code PIL200")
    assert "200-208 m" in profile["site_water_depth_basis"]
    assert catalogue.regions[REGION]["applicability"]["max_water_depth_m"] == 208
    assert "200-208 m" in catalogue.regions[REGION]["label"]


def test_region_name_keeps_the_published_200_m_mooring_title(catalogue):
    # FV01 global attribute title of PIL200-1202, 1208 and 1301 (AODN THREDDS .das,
    # read 2026-12-27): "IMOS Pilbara Transect - 200m Mooring. Deployed ...".
    name = catalogue.regions[REGION]["transcribed_region"]
    assert "Pilbara 200 m mooring" in name
    assert "deployment depths 200 to 208 m" in name
    assert "not a published depth" not in name

def test_cases_carry_the_assumed_depth_basis(catalogue):
    (case,) = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[90],
                                    catalogue=catalogue)
    env = case["environment"]
    assert env["water_depth_m"] == 200
    assert "assumed: site code PIL200" in env["water_depth_source"]
    assert "nominal" not in env["water_depth_source"]


def test_not_established_text_gives_the_real_reason_for_the_deep_bins(catalogue):
    profile = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE][0]
    text = profile["not_established"]
    assert "below the ADCP head" not in text
    assert "177.35 m" in text


@pytest.mark.parametrize("depth", [199.0, 208.5])
def test_loader_refuses_a_case_depth_outside_the_deployment_range(tmp_path, depth):
    def change(region, profile):
        profile["site_water_depth_m"] = depth
    with pytest.raises(RegionalMetoceanError, match="deployment"):
        _load_mutated(tmp_path, change)


def test_loader_refuses_deployment_depths_without_a_basis(tmp_path):
    def change(region, profile):
        del profile["site_water_depth_basis"]
    with pytest.raises(RegionalMetoceanError, match="basis"):
        _load_mutated(tmp_path, change)


# --- Point 2: record dates are ISO 8601 UTC date-times and the end follows the start ---

ISO = r"record_start(: pattern validation failed| must be an ISO 8601 UTC date-time)"
CAL = "not a calendar date-time"
AFTER = "must be after record_start"


@pytest.mark.parametrize("field, value, message", [
    ("record_start", "01:00:00", ISO),                   # a time with no date
    ("record_start", "2012-02-20", ISO),                 # a date with no time
    ("record_end", "2000-01-01T00:00:00Z", AFTER),       # before the start
    ("record_end", "2012-02-20T01:00:00Z", AFTER),       # equal to the start
    ("record_start", "2012-02-30T01:00:00Z", CAL),       # no such day
    ("record_start", "2012-02-20T25:00:00Z", CAL),       # no such hour
    ("record_start", "2012-02-20T01:00:00", ISO),        # no UTC designator
    ("record_start", "2012-02-20T01:00:00+08:00", ISO),  # not UTC
    ("record_start", "\uff12\uff10\uff11\uff12-02-20T01:00:00Z", ISO),  # full-width digits
    ("record_start", "2012-02-20T01:00:00Z\n", ISO),    # trailing newline
])
def test_loader_refuses_malformed_or_reversed_record_dates(tmp_path, field, value, message):
    def change(region, profile):
        profile[field] = value
    with pytest.raises(RegionalMetoceanError, match=message):
        _load_mutated(tmp_path, change)


def test_loader_refuses_more_record_hours_than_the_span_holds(tmp_path):
    # 2012-02-20T01Z to 2014-08-17T00Z is 909 days less 1 h = 21815 h, so at most
    # 21816 distinct hours; 21817 is impossible.
    def change(region, profile):
        profile["record_hours"] = 21817
    with pytest.raises(RegionalMetoceanError, match="record_hours"):
        _load_mutated(tmp_path, change)


def test_span_arithmetic_of_the_stored_record(catalogue):
    profile = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE][0]
    start = dt.datetime.fromisoformat(profile["record_start"])
    end = dt.datetime.fromisoformat(profile["record_end"])
    assert (end - start) == dt.timedelta(days=909, hours=-1)
    assert profile["record_hours"] <= 21816


# --- current_profile_cases input domain (validate.in_range for directions) ---

@pytest.mark.parametrize("direction", [
    True, np.True_, None, float("nan"), 360, -1e-9, "45", 1 + 0j,
    np.timedelta64(45, "s"), np.datetime64("2012-01-01"), np.ma.masked,
    dt.timedelta(hours=1), dt.datetime(2012, 1, 1), np.array([45.0]),
])
def test_cases_refuse_directions_outside_the_domain(catalogue, direction):
    with pytest.raises(RegionalMetoceanError, match="direction"):
        current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[direction],
                              catalogue=catalogue)


@pytest.mark.parametrize("direction, tag", [
    (np.int64(45), "dir45"), (np.float32(45.5), "dir45.5"), (np.array(45.0), "dir45"),
    (-0.0, "dir0"), (359.9999999, "dir359.9999999"),
])
def test_cases_accept_numpy_reals_and_keep_case_ids_distinct(catalogue, direction, tag):
    (case,) = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[direction],
                                    catalogue=catalogue)
    assert case["case_id"].endswith("-p90-" + tag)


def test_close_directions_get_distinct_case_ids(catalogue):
    cases = current_profile_cases(REGION, statistics=["p90_m_s"],
                                  directions_deg=[123.4561, 123.4562], catalogue=catalogue)
    assert len({c["case_id"] for c in cases}) == 2


def test_cases_refuse_duplicate_directions_and_statistics(catalogue):
    with pytest.raises(RegionalMetoceanError, match="duplicate"):
        current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[45, 45.0],
                              catalogue=catalogue)
    with pytest.raises(RegionalMetoceanError, match="duplicate"):
        current_profile_cases(REGION, statistics=["p90_m_s", "p90_m_s"], directions_deg=[45],
                              catalogue=catalogue)


@pytest.mark.parametrize("kwargs", [
    {"statistics": None}, {"statistics": "p90_m_s"}, {"statistics": [None]},
    {"directions_deg": None}, {"directions_deg": 45},
    {"region_id": None}, {"region_id": ["x"]}, {"catalogue": "catalogue"},
])
def test_cases_refuse_missing_or_wrong_type_inputs(catalogue, kwargs):
    args = {"region_id": REGION, "statistics": ["p90_m_s"], "directions_deg": [45],
            "catalogue": catalogue}
    args.update(kwargs)
    region_id = args.pop("region_id")
    with pytest.raises(RegionalMetoceanError):
        current_profile_cases(region_id, **args)


# --- Round 2: daily means count 24 h each, so a contiguous daily record fits its span ---

DAILY_REGION = "west_africa_pirata_6s8e"
DAILY_PROFILE = "6s8e-10m-2006-2017-daily"


def _load_daily_mutated(tmp_path, change):
    folder = tmp_path / "rm"
    shutil.copytree(DATA_DIR, folder)
    data = json.loads((folder / "data.json").read_text(encoding="utf-8"))
    (region,) = [r for r in data["regions"] if r["id"] == DAILY_REGION]
    (profile,) = [p for p in region["current_profiles"] if p["id"] == DAILY_PROFILE]
    change(profile)
    (folder / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return load_regional_metocean(folder)


def _contiguous_days(days):
    # Daily means stamped 12:00Z from 2006-06-28: N days span (N - 1) * 24 h between
    # the first and last stamps and cover N * 24 h (00:00Z of day 1 to 24:00Z of day N).
    def change(profile):
        start = dt.datetime(2006, 6, 28, 12, tzinfo=dt.timezone.utc)
        end = start + dt.timedelta(days=days - 1)
        profile["record_start"] = start.strftime("%Y-%m-%dT%H:%M:%SZ")
        profile["record_end"] = end.strftime("%Y-%m-%dT%H:%M:%SZ")
        profile["record_hours"] = days * 24
    return change


@pytest.mark.parametrize("days", [2, 7, 14, 30])
def test_loader_accepts_a_contiguous_daily_record(tmp_path, days):
    catalogue = _load_daily_mutated(tmp_path, _contiguous_days(days))
    (profile,) = [p for p in catalogue.regions[DAILY_REGION]["current_profiles"]
                  if p["id"] == DAILY_PROFILE]
    assert profile["sample_hours"] == 24
    assert profile["record_hours"] == days * 24


def test_first_30_daily_means_are_contiguous_and_give_720_hours(tmp_path):
    # The first 30 days of the held CSV at 10 m (2006-06-28 to 2006-07-27) are all valid.
    source = DATA_DIR / "pirata_6s8e_daily_currents.csv"
    lines = source.read_text(encoding="utf-8").splitlines(keepends=True)
    head = [ln for ln in lines[2:] if ln.split(",")[3] < "2006-07-28"]
    clipped = tmp_path / "first30.csv"
    clipped.write_text("".join(lines[:2] + head), encoding="utf-8")
    bins, days = summarise_daily_current_file(clipped, depth_m=10.0)
    assert days == 30
    assert bins[0]["p90_m_s"] == pytest.approx(0.260, abs=5e-4)
    _load_daily_mutated(tmp_path, _contiguous_days(days))  # 720 h fits the 30-day span


def test_loader_refuses_one_day_more_than_a_daily_span_holds(tmp_path):
    def change(profile):
        _contiguous_days(30)(profile)
        profile["record_hours"] = 31 * 24
    with pytest.raises(RegionalMetoceanError, match="record_hours"):
        _load_daily_mutated(tmp_path, change)


def test_loader_refuses_record_hours_not_a_whole_number_of_samples(tmp_path):
    def change(profile):
        _contiguous_days(30)(profile)
        profile["record_hours"] = 30 * 24 - 1
    with pytest.raises(RegionalMetoceanError, match="sample_hours"):
        _load_daily_mutated(tmp_path, change)


@pytest.mark.parametrize("value", [0, -24, 24.5, True, None, "24", float("nan")])
def test_loader_refuses_a_malformed_sample_interval(tmp_path, value):
    def change(profile):
        profile["sample_hours"] = value
    with pytest.raises(RegionalMetoceanError):
        _load_daily_mutated(tmp_path, change)


def test_hourly_profile_keeps_the_hourly_limit(catalogue):
    profile = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE][0]
    assert profile.get("sample_hours", 1) == 1

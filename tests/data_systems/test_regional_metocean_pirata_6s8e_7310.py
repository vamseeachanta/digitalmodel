"""West Africa region of the regional metocean catalogue (#7310): PIRATA 6S 8E currents.

The stored statistics come from the daily current-meter means of the PIRATA
mooring at 6S 8E (NOAA PMEL ERDDAP dataset ``pmelTaoDyCur``, read 26 Dec 2026),
held as ``data/regional_metocean/pirata_6s8e_daily_currents.csv``. Only
quality codes 1 to 3 are used (the dataset's ``QCS_5300`` description: 1 highest,
2 standard, 3 lower). The 10 m and 12 m records come from consecutive
deployments that do not overlap in time, so each is its own single-depth profile.
"""

import csv
import hashlib
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    current_profile_cases,
    extreme_values,
    load_regional_metocean,
    operational_cases,
    summarise_daily_current_file,
)

REGION = "west_africa_pirata_6s8e"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "pirata_6s8e_daily_currents.csv"
SHA256 = "cc6c8cfb1f793d41b04907e6ae703a79f63d75ce539002d4cc2bb476eca46908"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _profiles(catalogue):
    return {p["id"]: p for p in catalogue.regions[REGION]["current_profiles"]}


def _rows():
    with SERIES.open("r", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows[1:]  # the second ERDDAP header line holds the units


def test_held_file_is_the_erddap_response_read(catalogue):
    assert hashlib.sha256(SERIES.read_bytes()).hexdigest() == SHA256
    for profile in _profiles(catalogue).values():
        assert profile["source_file_sha256"] == SHA256


def test_spot_values_of_the_stored_profiles(catalogue):
    profiles = _profiles(catalogue)
    assert sorted(profiles) == ["6s8e-10m-2006-2017-daily", "6s8e-12m-2017-2019-daily"]
    (ten,) = profiles["6s8e-10m-2006-2017-daily"]["bins"]
    assert ten == {"depth_m": 10.0, "samples": 1720, "mean_m_s": 0.198, "p50_m_s": 0.185,
                   "p90_m_s": 0.34, "p99_m_s": 0.479, "max_m_s": 0.662}
    (twelve,) = profiles["6s8e-12m-2017-2019-daily"]["bins"]
    assert twelve == {"depth_m": 12.0, "samples": 647, "mean_m_s": 0.162, "p50_m_s": 0.147,
                      "p90_m_s": 0.294, "p99_m_s": 0.404, "max_m_s": 0.597}
    # one daily mean per day: 24 record hours per valid day
    assert profiles["6s8e-10m-2006-2017-daily"]["record_hours"] == 1720 * 24
    assert profiles["6s8e-12m-2017-2019-daily"]["record_hours"] == 647 * 24


def test_counts_recounted_from_the_held_file():
    rows = _rows()
    assert len(rows) == 9580
    valid = [r for r in rows if 1.0 <= float(r["QCS_5300"]) <= 3.0]
    assert len(valid) == 2367
    ten = [r["time"] for r in valid if r["depth"] == "10.0"]
    twelve = [r["time"] for r in valid if r["depth"] == "12.0"]
    assert (len(ten), min(ten), max(ten)) == (1720, "2006-06-28T12:00:00Z", "2017-03-18T12:00:00Z")
    assert (len(twelve), min(twelve), max(twelve)) == (
        647, "2017-03-20T12:00:00Z", "2019-08-08T12:00:00Z")
    assert max(ten) < min(twelve)  # consecutive deployments, no common day


def test_stored_statistics_equal_a_recomputation(catalogue):
    for profile in _profiles(catalogue).values():
        (stored,) = profile["bins"]
        bins, days = summarise_daily_current_file(SERIES, depth_m=stored["depth_m"])
        assert bins == profile["bins"]
        assert days * 24 == profile["record_hours"]


def test_daily_bin_includes_lower_edge_and_excludes_upper_edge():
    # The held 10 m and 12 m deployments have no days in common.
    (combined,), days = summarise_daily_current_file(SERIES, depth_m=12, bin_half_width_m=2)
    assert days == combined["samples"] == 2367
    assert combined["p90_m_s"] == 0.328
    (ten,), days = summarise_daily_current_file(SERIES, depth_m=11, bin_half_width_m=1)
    assert days == ten["samples"] == 1720
    assert ten["p90_m_s"] == 0.340


def test_daily_means_do_not_establish_hourly_percentiles(catalogue):
    # Synthetic unidirectional current with two hours of peaks on each of two days.
    hourly = np.full((100, 24), 0.1)
    hourly[:2, :2] = 0.7
    assert np.percentile(hourly.mean(axis=1), 99) == pytest.approx(0.150)
    assert np.percentile(hourly, 99) == pytest.approx(0.100)
    for profile in _profiles(catalogue).values():
        assert "hourly P99 and maximum are not established" in profile["not_established"]


def test_summary_refuses_a_depth_without_data():
    with pytest.raises(RegionalMetoceanError, match="no valid daily current"):
        summarise_daily_current_file(SERIES, depth_m=50.0)


def test_region_holds_no_extremes_or_scatter_and_says_why(catalogue):
    region = catalogue.regions[REGION]
    with pytest.raises(RegionalMetoceanError, match=NOT_ESTABLISHED):
        extreme_values(catalogue, REGION, 100)
    with pytest.raises(RegionalMetoceanError, match="no scatter diagram listed"):
        operational_cases(REGION, catalogue=catalogue)
    # daily 4 m wind means are held since the wind slice; see the _wind_7310 test module
    assert region["wind_resource"]["series_format"] == "gtmba_erddap_daily_wind"
    for gap in ("waves", "hourly winds", "daily means", "Angola"):
        assert gap in region["not_established"]
    assert "west_africa" in catalogue.not_established


def test_cases_carry_the_daily_averaging_and_gebco_depth(catalogue):
    cases = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[0.0, 180.0],
                                  catalogue=catalogue)
    assert len(cases) == 2 * 1 * 2
    first = cases[0]["environment"]
    assert first["water_depth_m"] == 4091
    assert first["current"]["profile"] == [{"depth_m": 10.0, "speed_m_s": 0.34}]
    for profile in _profiles(catalogue).values():
        assert "daily means" in profile["averaging"]
        assert "GEBCO" in profile["not_established"]


def test_audit_current_units(tmp_path):
    path = tmp_path / "current.csv"
    path.write_text("time,depth,U_320,V_321,QCS_5300\nUTC,m,m/s,m/s,\n"
                    "2020-01-01T12:00:00Z,10,0.3,0.4,1\n")
    with pytest.raises(RegionalMetoceanError, match="units"):
        summarise_daily_current_file(path, depth_m=10)


def test_audit_duplicate_daily_current(tmp_path):
    path = tmp_path / "current.csv"
    path.write_text("time,depth,U_320,V_321,QCS_5300\nUTC,m,cm s-1,cm s-1,\n"
                    "2020-01-01T12:00:00Z,10,30,40,1\n"
                    "2020-01-02T12:00:00Z,10,60,80,1\n"
                    "2020-01-01T12:00:00Z,10,30,40,1\n")
    with pytest.raises(RegionalMetoceanError, match="duplicate"):
        summarise_daily_current_file(path, depth_m=10)


_HEADER = "time,depth,U_320,V_321,QCS_5300\nUTC,m,cm s-1,cm s-1,\n"
_TWO_DAYS = "2020-01-01T12:00:00Z,10,30,40,1\n2020-01-02T12:00:00Z,10,60,80,1\n"


def test_audit_r2_two_days_mean(tmp_path):
    path = tmp_path / "current.csv"
    path.write_text(_HEADER + _TWO_DAYS)
    bins, days = summarise_daily_current_file(path, depth_m=10)
    # speeds 0.5 and 1.0 m/s: mean 0.75 m/s over 2 days
    assert days == 2 and bins[0]["mean_m_s"] == 0.75


@pytest.mark.parametrize("repeat", ["2020-01-01T12:00:00", "2020-01-01T12:00:00+00:00",
                                    "2020-01-01T13:00:00+01:00"])
def test_audit_r2_duplicate_after_utc_normalisation(tmp_path, repeat):
    path = tmp_path / "current.csv"
    path.write_text(_HEADER + _TWO_DAYS + f"{repeat},10,30,40,1\n")
    with pytest.raises(RegionalMetoceanError, match="duplicate"):
        summarise_daily_current_file(path, depth_m=10)


@pytest.mark.parametrize("stamp", ["2020-01-03", "12:00:00", "2020-01-03T", "garbage",
                                   "2020-02-30T12:00:00Z"])
def test_audit_r2_incomplete_daily_timestamp(tmp_path, stamp):
    path = tmp_path / "current.csv"
    path.write_text(_HEADER + _TWO_DAYS + f"{stamp},10,30,40,1\n")
    with pytest.raises(RegionalMetoceanError, match="timestamp"):
        summarise_daily_current_file(path, depth_m=10)

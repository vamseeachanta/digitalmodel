"""Norwegian Sea, Heidrun platform wind region of the regional metocean catalogue (#7309)."""

import calendar
import csv
import gzip
import importlib.util
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    check_wind_resources,
    compute_wind_resource,
    extreme_values,
    load_regional_metocean,
    operational_cases,
)

REGION = "norwegian_sea_heidrun_011025"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "isd_011025_heidrun_hourly.csv.gz"
# Hours per used year printed by scripts/data/wind_isd_011025_hourly.py from the ISD
# files read 26 Dec 2026 (the completeness table in data/regional_metocean/sources.yml).
HOURS_BY_YEAR = {2013: 8684, 2014: 8717, 2015: 8710, 2016: 8721, 2017: 8682, 2018: 8646,
                 2019: 8695, 2020: 8739, 2021: 8606, 2022: 8686, 2023: 8643, 2024: 8386}
CALM_HOURS = 353
NO_DIRECTION_HOURS = 1291  # calm hours plus METAR variable (VRB) hours


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def wind(catalogue):
    return catalogue.regions[REGION]["wind_resource"]


def _rows():
    with gzip.open(SERIES, "rt", encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_counts_match_the_completeness_table(wind):
    rows = _rows()
    assert wind["years_used"] == sorted(HOURS_BY_YEAR)
    assert wind["record_hours"] == len(rows) == sum(HOURS_BY_YEAR.values()) == 103_915
    for year, hours in HOURS_BY_YEAR.items():
        assert sum(1 for r in rows if r["time_utc"].startswith(str(year))) == hours
        assert hours / ((366 if calendar.isleap(year) else 365) * 24) >= 0.70
    # 2025 holds 5,591 of 8,760 hours (64 %; the file ends in August) and is not used.
    assert not any(r["time_utc"].startswith("2025") for r in rows)
    assert wind["calm_hours"] == sum(1 for r in rows if float(r["wspd_ms"]) == 0.0) == CALM_HOURS


def test_mean_and_sectors_recounted_with_math_only(wind):
    rows = _rows()
    speeds = [float(r["wspd_ms"]) for r in rows]
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3) == 10.672
    assert wind["max_m_s"] == max(speeds) == 39.6
    counts = [0] * 12
    for r in rows:
        if r["wdir_deg"]:
            counts[int(((float(r["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    total = sum(counts)
    assert total == len(rows) - NO_DIRECTION_HOURS
    assert wind["sector_frequencies"] == [round(c / total, 4) for c in counts]
    # The 240, 210 and 270 deg sectors (south-west to west) carry the largest shares.
    assert sorted(range(12), key=lambda i: -counts[i])[:3] == [8, 7, 9]


def test_peak_hours_sit_in_a_continuous_storm_run():
    """The 39.6 m/s hour is one of a run of hours above 25 m/s, not a lone spike."""
    rows = _rows()
    i = max(range(len(rows)), key=lambda j: float(rows[j]["wspd_ms"]))
    assert rows[i]["time_utc"] == "2024-02-01T00:00:00Z"
    assert all(float(r["wspd_ms"]) > 25.0 for r in rows[i - 3:i + 4])


def test_weibull_fits_are_consistent_with_the_record(wind):
    mle = wind["weibull_mle_non_calm"]
    assert mle["scale_m_s"] * math.gamma(1.0 + 1.0 / mle["k"]) == pytest.approx(
        wind["mean_m_s"], rel=0.01)
    moments = wind["weibull_moments_all"]
    assert moments["scale_m_s"] * math.gamma(1.0 + 1.0 / moments["k"]) == pytest.approx(
        wind["mean_m_s"], abs=2e-3)


def test_stored_statistics_equal_a_recomputation(catalogue, wind):
    computed = compute_wind_resource(SERIES)
    assert {key: wind[key] for key in computed} == computed
    assert check_wind_resources(catalogue) == []


def test_script_reads_fm15_reports_only(tmp_path):
    spec = importlib.util.spec_from_file_location(
        "wind_isd_011025", ROOT / "scripts" / "data" / "wind_isd_011025_hourly.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    builder = mod.configured()

    def line(when, report, wind, lat="+65333", lon="+007317"):
        text = "0051" + "011025" + "99999" + when + "4" + lat + lon + report + "+008099999V020" + wind
        assert text[15:27] == when and text[41:46] == report and text[60:70] == wind
        return text + "199999999999999999+00651+00151100441"

    t, u, d = builder.parse_line(line("202101010050", "FM-15", "2401N00511"))
    assert (t.minute, u, d) == (50, 5.1, 240.0)
    assert builder.parse_line(line("202101010000", "FM-13", "2401N00511")) is None  # SYNOP
    assert builder.parse_line(line("202101010120", "FM-15", "9999C00001"))[1:] == (0.0, None)
    assert builder.parse_line(line("202101010150", "FM-15", "9991V00261"))[1:] == (2.6, None)
    assert builder.parse_line(line("202101010220", "FM-15", "2401N99999")) is None  # missing
    assert builder.parse_line(line("202101010250", "FM-15", "2401N00511", lat="+65500")) is None

    # The previous year fails completeness but supplies the nearer midnight record.
    for stamp, speed in [("201512312350", "0201"), ("201601010020", "0185")]:
        with gzip.open(tmp_path / f"{builder.STATION}-{stamp[:4]}.gz", "wt") as out:
            out.write(line(stamp, "FM-15", f"2401N{speed}1") + "\n")
    builder.MIN_COMPLETENESS = 1 / 8784
    rows, summary = builder.build(tmp_path)
    assert [s[1] for s in summary] == [0, 1]
    assert rows == [("2016-01-01T00:00:00Z", "20.1", "240", "", "")]


def test_metar_unit_exceptions_are_disclosed(wind):
    source = yaml.safe_load((SERIES.parent / "sources.yml").read_text(encoding="utf-8"))
    for note in (source["sources"]["isd_011025_heidrun"]["note"], wind["not_established"]):
        assert "Five retained METAR reports lack a wind-unit" in note
        assert "assumed" not in note and "assumption" not in note
        assert "original units are not established" in note


def test_isd_distribution_terms():
    source = yaml.safe_load((SERIES.parent / "sources.yml").read_text(encoding="utf-8"))
    licence = source["sources"]["isd_011025_heidrun"]["licence"]
    builder = (ROOT / "scripts/data/wind_isd_011025_hourly.py").read_text(encoding="utf-8")
    for text in (licence, builder):
        assert "https://registry.opendata.aws/noaa-isd/" in text
        assert "https://www.noaa.gov/big-data-project-frequently-asked-questions" in text
        assert "Government work" not in text


def test_region_holds_no_extremes_scatter_or_height_and_says_why(catalogue, wind):
    region = catalogue.regions[REGION]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        extreme_values(catalogue, REGION, 100)
    with pytest.raises(RegionalMetoceanError, match="no scatter diagram listed"):
        operational_cases(REGION, catalogue=catalogue)
    assert wind["height_m"] is None
    assert wind["height_status"].startswith(NOT_ESTABLISHED)
    assert wind["averaging"].startswith(NOT_ESTABLISHED)
    for gap in ("waves", "current profiles", "water depth"):
        assert gap in region["not_established"]


# Rebuilt 1 Jan 2027 from the NOAA annual files 2013 to 2025 with
# scripts/data/wind_isd_011025_hourly.py (cross-year midnight selection).
SERIES_SHA256 = "8d920ffb7296ec02dab60a9a7b238deb69ced89f49ffb30a1637d544a4084ec4"
# Midnight hours whose nearest record lies in the previous year's file.
MIDNIGHT = {"2014": ("11.8", "230"), "2016": ("20.1", "190"), "2017": ("17.5", "10"),
            "2019": ("9.8", "280"), "2020": ("24.2", "260"), "2021": ("6.7", "160"),
            "2023": ("16.5", "290")}
# Retained hours chosen from a METAR report with no wind-unit suffix (original units unknown).
NO_UNIT_SUFFIX = {"2015-05-27T19:00:00Z": "12.0", "2016-05-25T01:00:00Z": "9.0",
                  "2019-11-16T02:00:00Z": "4.0", "2019-11-18T00:00:00Z": "7.0",
                  "2019-12-21T11:00:00Z": "24.0"}


def test_held_series_is_the_cross_year_rebuild():
    import hashlib
    assert hashlib.sha256(SERIES.read_bytes()).hexdigest() == SERIES_SHA256
    by_time = {r["time_utc"]: r for r in _rows()}
    for year, (speed, direction) in MIDNIGHT.items():
        row = by_time[f"{year}-01-01T00:00:00Z"]
        assert (row["wspd_ms"], row["wdir_deg"]) == (speed, direction)
    assert "2013-01-01T00:00:00Z" not in by_time  # the 2012 file is not read
    assert {t: by_time[t]["wspd_ms"] for t in NO_UNIT_SUFFIX} == NO_UNIT_SUFFIX

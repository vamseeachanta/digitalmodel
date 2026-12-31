"""North Sea, Ekofisk platform wind region of the regional metocean catalogue (#7309)."""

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

REGION = "north_sea_ekofisk_014033"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "isd_014033_ekofisk_hourly.csv.gz"
# Hours per used year printed by scripts/data/wind_isd_014033_hourly.py from the ISD
# files read 26 Dec 2026 (the completeness table in data/regional_metocean/sources.yml).
HOURS_BY_YEAR = {2018: 8101, 2019: 8514, 2020: 8167, 2021: 8424, 2023: 7080, 2024: 6974}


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
    assert wind["record_hours"] == len(rows) == sum(HOURS_BY_YEAR.values()) == 47_260
    for year, hours in HOURS_BY_YEAR.items():
        assert sum(1 for r in rows if r["time_utc"].startswith(str(year))) == hours
        assert hours / ((366 if calendar.isleap(year) else 365) * 24) >= 0.70
    # 2022 holds 4,138 of 8,760 hours (47 %) and is not used.
    assert not any(r["time_utc"].startswith("2022") for r in rows)
    assert wind["calm_hours"] == sum(1 for r in rows if float(r["wspd_ms"]) == 0.0) == 3


def test_speeds_are_held_to_one_tenth_of_a_metre_per_second(wind):
    for row in _rows():
        assert float(row["wspd_ms"]) * 10 == pytest.approx(round(float(row["wspd_ms"]) * 10), abs=1e-9)
    assert wind["speed_resolution_m_s"] == 0.1


def test_mean_and_sectors_recounted_with_math_only(wind):
    rows = _rows()
    speeds = [float(r["wspd_ms"]) for r in rows]
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3) == 7.851
    assert wind["max_m_s"] == max(speeds) == 24.7
    counts = [0] * 12
    for r in rows:
        if r["wdir_deg"]:
            counts[int(((float(r["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    total = sum(counts)
    assert total == len(rows) - 1  # one calm hour carries no direction
    assert wind["sector_frequencies"] == [round(c / total, 4) for c in counts]
    # The 210, 240 and 270 deg sectors (south-south-west to west) carry the largest shares.
    assert sorted(range(12), key=lambda i: -counts[i])[:3] == [7, 8, 9]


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


@pytest.fixture
def script():
    spec = importlib.util.spec_from_file_location(
        "wind_isd_014033", ROOT / "scripts" / "data" / "wind_isd_014033_hourly.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_fm13_report_type_and_2017_transition(script, wind):
    # NOAA ISD report type at bytes 42-46 and station 014033's 2017 file.
    sources = yaml.safe_load((SERIES.parent / "sources.yml").read_text())["sources"]
    for note in (script.__doc__, sources["isd_014033_ekofisk"]["note"]):
        assert "FM-13 (SHIP)" in note
        assert "25 May 2017" in note and "7 December 2017" in note
    assert "FM-13 (SHIP)" in wind["averaging"]


def test_waves_are_unassessed_in_the_wind_product(catalogue):
    # UA1 in the first retained raw report carries 9 s and 3.5 m.
    assert "wave statistics not extracted or validated" in catalogue.regions[REGION]["not_established"]


@pytest.mark.parametrize("missing", [False, True])
def test_empty_build_preserves_existing_series(script, tmp_path, missing):
    src = tmp_path / "input"
    if not missing:
        src.mkdir()
        with gzip.open(src / "014033-99999-2016.gz", "wt") as raw:
            raw.write(" " * 41 + "FM-15")
    dest = tmp_path / "wind.csv.gz"
    dest.write_bytes(SERIES.read_bytes())
    assert script.main([src, dest]) != 0
    assert dest.read_bytes() == SERIES.read_bytes()


def test_script_reads_fm13_reports_only(script):
    builder = script.configured()

    def line(when, report, wind, lat="+56540", lon="+003220"):
        text = "0051" + "014033" + "99999" + when + "4" + lat + lon + report + "+001099999V020" + wind
        assert text[15:27] == when and text[41:46] == report and text[60:70] == wind
        return text + "199999999999999999+00651+00151100441"

    t, u, d = builder.parse_line(line("202101010100", "FM-13", "3371N00511"))
    assert (t.hour, u, d) == (1, 5.1, 337.0)
    assert builder.parse_line(line("201601010000", "FM-15", "3371N00511")) is None  # METAR
    assert builder.parse_line(line("202101010200", "FM-13", "9999C00001"))[1:] == (0.0, None)
    assert builder.parse_line(line("202101010300", "FM-13", "3371N99999")) is None  # missing
    assert builder.parse_line(line("202101010400", "FM-13", "3371N00511", lat="+56700")) is None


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

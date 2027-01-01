"""West Africa region of the regional metocean catalogue (#7310): PIRATA 6S 8E daily wind.

The stored statistics come from the daily wind means of the PIRATA mooring at
6S 8E (NOAA PMEL ERDDAP dataset ``pmelTaoDyW``, served through the
coastwatch.pfeg.noaa.gov ERDDAP mirror, read 26 Dec 2026), held as
``data/regional_metocean/pirata_6s8e_daily_wind.csv``. Only wind-speed quality
codes 1 to 3 are used (the dataset's ``QWS_5401`` description). The sensor
row is ``depth = -4.0`` m (positive down), that is 4 m above the sea surface.
``WD_410`` is the direction the wind blows toward: it equals
``atan2(WU_422, WV_423)``; the stored sectors use the direction it blows from.
"""

import csv
import gzip
import hashlib
import json
import math
from pathlib import Path

import pytest
from jsonschema import Draft202012Validator

from digitalmodel.data_systems.regional_metocean import (
    _wind_statistics,
    check_wind_resources,
    compute_wind_resource,
    load_regional_metocean,
    summarise_daily_wind_file,
)

REGION = "west_africa_pirata_6s8e"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "pirata_6s8e_daily_wind.csv"
SHA256 = "82afc3236364275dc3d3491bb60315c67e7d14b27af62490ea7be54d26a825cf"


@pytest.fixture(scope="module")
def wind():
    return load_regional_metocean().regions[REGION]["wind_resource"]


def _valid_rows():
    with SERIES.open("r", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))[1:]  # the second header line holds the units
    return [r for r in rows if float(r["QWS_5401"]) in {1, 2, 3}]


def test_held_file_is_the_erddap_response_read(wind):
    assert hashlib.sha256(SERIES.read_bytes()).hexdigest() == SHA256
    assert wind["series_file"] == "data/regional_metocean/pirata_6s8e_daily_wind.csv"
    assert wind["series_format"] == "gtmba_erddap_daily_wind"


def test_counts_and_mean_recounted_from_the_held_file(wind):
    valid = _valid_rows()
    assert len(valid) == 2061
    assert {r["depth"] for r in valid} == {"-4.0"}
    speeds = [float(r["WS_401"]) for r in valid]
    assert wind["record_hours"] == 2061 * 24  # one daily mean = 24 record hours
    assert wind["calm_hours"] == 0
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3)
    assert wind["max_m_s"] == max(speeds)
    assert wind["years_used"] == [2006, 2007, 2013, 2014, 2015, 2016, 2017, 2018, 2019]
    assert wind["height_m"] == 4.0
    assert wind["speed_resolution_m_s"] == 0.1


def test_direction_column_points_where_the_wind_goes():
    for r in _valid_rows():
        toward = math.degrees(math.atan2(float(r["WU_422"]), float(r["WV_423"]))) % 360.0
        assert abs((float(r["WD_410"]) - toward + 180.0) % 360.0 - 180.0) < 4.5


def test_sectors_are_from_directions_of_the_south_east_trades(wind):
    sectors = wind["sector_frequencies"]
    assert wind["direction_sector_count"] == 12 and len(sectors) == 12
    # 12 sectors of 30 deg centred on north: index 6 is 165 to 195 deg (from the south),
    # index 5 is 135 to 165 deg (from the south-south-east).
    assert max(range(12), key=sectors.__getitem__) == 6
    assert sectors[5] + sectors[6] > 0.5
    assert sum(sectors[9:]) + sum(sectors[:3]) < 0.01  # almost never from the north


def test_stored_statistics_equal_a_recomputation(wind):
    computed = summarise_daily_wind_file(SERIES, n_sectors=12)
    for key, value in computed.items():
        assert wind[key] == value, key
    assert REGION not in check_wind_resources()


def test_daily_basis_is_stated(wind):
    assert "daily means" in wind["averaging"]
    for gap in ("hourly", "gust", "extremes"):
        assert gap in wind["not_established"]


def test_published_fits_and_sectors(wind):
    # Independent SciPy weibull_min fit (location fixed at zero) and moment
    # equations on the 2,061 retained pmelTaoDyW rows. Angles from -v - i*u.
    assert wind["std_m_s"] == 1.148
    assert wind["weibull_mle_non_calm"] == {"k": 4.3781, "scale_m_s": 4.958}
    assert wind["weibull_moments_all"] == {"k": 4.4643, "scale_m_s": 4.958}
    counts = [0, 1, 0, 2, 10, 352, 1200, 428, 55, 11, 2, 0]
    assert wind["sector_frequencies"] == [round(n / 2061, 4) for n in counts]


def test_region_describes_both_daily_records(wind):
    region = load_regional_metocean().regions[REGION]
    for key in ("basis", "transcribed_region"):
        assert "wind" in region[key] and "current" in region[key]
    assert "understate" not in wind["not_established"]


def _daily(tmp_path, extra=""):
    path = tmp_path / "wind.csv"
    path.write_text(
        "time,WU_422,WV_423,WS_401,QWS_5401,QWD_5410\n"
        "UTC,m s-1,m s-1,m s-1,,\n"
        "2006-06-28T12:00:00Z,0,-1,1,1,1\n"
        "2006-06-29T12:00:00Z,0,-3,3,3,3\n" + extra,
        encoding="utf-8",
    )
    return path


def test_only_discrete_quality_codes_count_and_calms_have_no_bearing(tmp_path):
    path = _daily(tmp_path, "2006-06-30T12:00:00Z,0,9,9,1.5,2\n"
                  "2006-07-01T12:00:00Z,0,4,4,2,2.5\n"
                  "2006-07-02T12:00:00Z,0,0,0,2,2\n")
    result = summarise_daily_wind_file(path, 4)
    assert result["record_hours"] == 4 * 24
    assert result["calm_hours"] == 24
    assert result["mean_m_s"] == 2.0
    assert result["sector_frequencies"] == [1.0, 0.0, 0.0, 0.0]


@pytest.mark.parametrize("row", [
    "2006-06-30T12:00:00Z,0,2,-2,2,2",
    "2006-06-30T12:00:00Z,0,2,NaN,2,2",
    "2006-06-30T12:00:00Z,NaN,2,2,2,2",
    "2006-06-30T12:00:00Z,0,inf,2,2,2",
    "2006-06-30T12:00:00Z,0,1e300,2,2,2",
    "2006-06-28T12:00:00Z,0,2,2,2,2",
    "2006-02-30T12:00:00Z,0,2,2,2,2",
])
def test_refuse_invalid_daily_observations(tmp_path, row):
    with pytest.raises(ValueError):
        summarise_daily_wind_file(_daily(tmp_path, row + "\n"))


def test_missing_units_must_not_drop_first_day(tmp_path):
    path = _daily(tmp_path, "2006-06-30T12:00:00Z,0,2,2,2,2\n")
    path.write_text(path.read_text().replace("UTC,m s-1,m s-1,m s-1,,\n", ""))
    with pytest.raises(ValueError, match="units"):
        summarise_daily_wind_file(path)


def test_wide_wind_record_has_a_finite_positive_weibull_fit():
    # The MLE scales speeds before raising them to a power (#9094).
    result = _wind_statistics([1, 2, 1e40], [0, 360], {1900}, 1, hours_per_sample=1)
    fit = result["weibull_mle_non_calm"]
    for value in (fit["k"], fit["scale_m_s"]):
        assert math.isfinite(value) and value > 0


@pytest.mark.parametrize(("field", "bad"), [
    ("speeds", [1e-5, 3e-5]), ("speeds", [1, 1.01, 1.02]),
    ("speeds", [True, 2, 3]), ("speeds", [2, 2, 2]), ("speeds", [1, 2, 1e200]),
    ("directions", []), ("directions", [None, 0]), ("directions", [True, 0]),
    ("directions", [-1]), ("directions", [361]), ("directions", [float("nan")]),
    ("years", set()), ("years", {1899}), ("years", {10000}), ("years", {"2006"}),
    ("hours_per_sample", True), ("hours_per_sample", -1), ("hours_per_sample", 0),
    ("n_sectors", 1.5), ("n_sectors", 10_001), ("n_sectors", 10**40),
])
def test_refuse_invalid_wind_statistics(field, bad):
    inputs = dict(speeds=[1, 2, 3], directions=[0, 360], years={1900}, n_sectors=1,
                  hours_per_sample=1)
    inputs[field] = bad
    with pytest.raises(ValueError):
        _wind_statistics(**inputs)


@pytest.mark.parametrize(("stamp", "speed", "direction"), [
    ("2006-bad", 2, 45), ("2006-06-28T02:00:00Z", -1, 90),
    ("2006-06-28T02:00:00Z", 2, "nan"),
])
def test_hourly_reader_rejects_bad_observations(tmp_path, stamp, speed, direction):
    path = tmp_path / "wind.csv.gz"
    with gzip.open(path, "wt") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n2006-06-28T00:00:00Z,1,0\n"
                     "2006-06-28T01:00:00Z,3,360\n"
                     f"{stamp},{speed},{direction}\n")
    with pytest.raises(ValueError):
        compute_wind_resource(path)


def test_daily_series_cannot_carry_an_hourly_monthly_table(wind):
    schema = json.loads((SERIES.parent / "schema.json").read_text())
    catalogue = load_regional_metocean()
    monthly = catalogue.regions["north_sea_ekofisk_014033"]["wind_resource"]["monthly"]
    candidate = dict(wind, monthly=monthly)
    validator = Draft202012Validator({"$ref": "#/$defs/wind_resource", "$defs": schema["$defs"]})
    assert validator.is_valid(wind)
    assert not validator.is_valid(candidate)
    catalogue.regions[REGION]["wind_resource"] = candidate
    with pytest.raises(ValueError, match="monthly"):
        check_wind_resources(catalogue)


@pytest.mark.parametrize("count", [1, 10_000])
def test_sector_and_year_limits_include_north(count):
    result = _wind_statistics([1, 3], [0, 360], {1900, 9999}, count, hours_per_sample=1)
    assert result["sector_frequencies"] == [1.0] + [0.0] * (count - 1)
    assert result["years_used"] == [1900, 9999]


def test_refuse_unknown_series_format_in_supplied_catalogue():
    catalogue = load_regional_metocean()
    catalogue.regions["north_sea_ekofisk_014033"]["wind_resource"]["series_format"] = "unknown"
    with pytest.raises(ValueError, match="series_format"):
        check_wind_resources(catalogue)

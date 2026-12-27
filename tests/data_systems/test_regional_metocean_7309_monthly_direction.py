"""Monthly direction-sector frequencies of the #7309 ISD platform regions.

Comparator: a plain recount of the held hourly series (standard library only),
12 sectors of 30 deg centred on north, over the hours that carry both a speed
and a direction, by UTC calendar month pooled over all years.
"""

import csv
import gzip
import json
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    RegionalMetoceanError,
    check_wind_resources,
    compute_monthly_wind,
    load_regional_metocean,
)

ROOT = Path(__file__).resolve().parents[2]
REGIONS = ("north_sea_ekofisk_014033", "norwegian_sea_heidrun_011025")


def _recount(path, n=12):
    width = 360.0 / n
    counts = [[0] * n for _ in range(12)]
    with gzip.open(path, "rt", encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["wspd_ms"] == "" or row["wdir_deg"] == "":
                continue
            sector = int(((float(row["wdir_deg"]) + width / 2) % 360.0) // width)
            counts[int(row["time_utc"][5:7]) - 1][sector] += 1
    return [sum(c) for c in counts], [[round(x / sum(c), 4) for x in c] for c in counts]


@pytest.mark.parametrize("rid", REGIONS)
def test_monthly_sector_frequencies_match_a_plain_recount(rid):
    wind = load_regional_metocean().regions[rid]["wind_resource"]
    monthly = wind["monthly"]
    hours, frequencies = _recount(ROOT / wind["series_file"], wind["direction_sector_count"])
    assert monthly["direction_hours"] == hours
    assert monthly["sector_frequencies"] == frequencies
    for month, row in enumerate(frequencies):
        assert len(row) == wind["direction_sector_count"]
        assert abs(sum(row) - 1.0) < 1e-3
        assert hours[month] <= monthly["record_hours"][month]


def test_compute_monthly_wind_returns_sector_rows(tmp_path):
    path = tmp_path / "year.csv.gz"
    with gzip.open(path, "wt", encoding="utf-8", newline="") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n")
        for month in range(1, 13):
            handle.write(f"2020-{month:02d}-01T00:00:00Z,5.0,350\n")
            handle.write(f"2020-{month:02d}-01T01:00:00Z,5.0,100\n")
            handle.write(f"2020-{month:02d}-01T02:00:00Z,5.0,\n")
    monthly = compute_monthly_wind(path, n_sectors=4)
    assert monthly["record_hours"] == [3] * 12
    assert monthly["direction_hours"] == [2] * 12
    # 350 deg falls in the north sector (315-45), 100 deg in the east sector (45-135).
    assert monthly["sector_frequencies"] == [[0.5, 0.5, 0.0, 0.0]] * 12


def test_month_without_a_direction_is_refused(tmp_path):
    path = tmp_path / "nodir.csv.gz"
    with gzip.open(path, "wt", encoding="utf-8", newline="") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n")
        for month in range(1, 13):
            handle.write(f"2020-{month:02d}-01T00:00:00Z,5.0,{'' if month == 3 else 90}\n")
    with pytest.raises(RegionalMetoceanError, match="no direction"):
        compute_monthly_wind(path)


def test_check_flags_a_drifted_monthly_sector_row():
    catalogue = load_regional_metocean()
    assert check_wind_resources(catalogue) == []
    row = catalogue.regions["north_sea_ekofisk_014033"]["wind_resource"]["monthly"]["sector_frequencies"][0]
    original = list(row)
    try:
        row[0] += 0.01
        assert check_wind_resources(catalogue) == ["north_sea_ekofisk_014033"]
    finally:
        row[:] = original


def test_schema_refuses_eleven_monthly_sector_rows():
    jsonschema = pytest.importorskip("jsonschema")
    schema = json.loads((ROOT / "data" / "regional_metocean" / "schema.json").read_text())
    data = json.loads((ROOT / "data" / "regional_metocean" / "data.json").read_text())
    jsonschema.validate(data, schema)
    for region in data["regions"]:
        if region["id"] == "north_sea_ekofisk_014033":
            region["wind_resource"]["monthly"]["sector_frequencies"].pop()
    with pytest.raises(jsonschema.ValidationError):
        jsonschema.validate(data, schema)

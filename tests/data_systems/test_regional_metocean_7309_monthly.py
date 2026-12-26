"""Monthly wind statistics of the #7309 ISD platform regions (Ekofisk, Heidrun)."""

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


def _recount(path):
    """Month-by-month hours, mean and maximum with the standard library only."""
    hours, sums, peaks = [0] * 12, [0.0] * 12, [0.0] * 12
    with gzip.open(path, "rt", encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["wspd_ms"] == "":
                continue
            m = int(row["time_utc"][5:7]) - 1
            u = float(row["wspd_ms"])
            hours[m] += 1
            sums[m] += u
            peaks[m] = max(peaks[m], u)
    return hours, [round(s / h, 3) for s, h in zip(sums, hours)], peaks


@pytest.mark.parametrize("rid", REGIONS)
def test_monthly_table_matches_a_plain_recount(rid):
    wind = load_regional_metocean().regions[rid]["wind_resource"]
    monthly = wind["monthly"]
    hours, means, peaks = _recount(ROOT / wind["series_file"])
    assert monthly["record_hours"] == hours
    assert sum(monthly["record_hours"]) == wind["record_hours"]
    assert monthly["mean_m_s"] == means
    assert monthly["max_m_s"] == peaks
    assert max(monthly["max_m_s"]) == wind["max_m_s"]


def test_heidrun_spot_values_and_winter_maximum():
    monthly = load_regional_metocean().regions["norwegian_sea_heidrun_011025"]["wind_resource"]["monthly"]
    means = monthly["mean_m_s"]
    # The 39.6 m/s peak hour (2024-02-01T00:00Z) sits in February.
    assert monthly["max_m_s"][1] == 39.6
    # Winter months (Dec to Feb) are windier than summer (Jun to Aug) at the platform.
    assert min(means[11], means[0], means[1]) > max(means[5], means[6], means[7])


def test_compute_monthly_wind_refuses_a_series_without_a_month(tmp_path):
    path = tmp_path / "short.csv.gz"
    with gzip.open(path, "wt", encoding="utf-8", newline="") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n2020-01-01T00:00:00Z,5.0,90\n")
    with pytest.raises(RegionalMetoceanError, match="no hours in month"):
        compute_monthly_wind(path)


def test_check_flags_a_drifted_monthly_table(tmp_path):
    catalogue = load_regional_metocean()
    assert check_wind_resources(catalogue) == []
    wind = catalogue.regions["norwegian_sea_heidrun_011025"]["wind_resource"]
    original = list(wind["monthly"]["mean_m_s"])
    try:
        wind["monthly"]["mean_m_s"][0] += 0.1
        assert check_wind_resources(catalogue) == ["norwegian_sea_heidrun_011025"]
    finally:
        wind["monthly"]["mean_m_s"][:] = original


def test_schema_accepts_monthly_and_refuses_eleven_months():
    jsonschema = pytest.importorskip("jsonschema")
    schema = json.loads((ROOT / "data" / "regional_metocean" / "schema.json").read_text())
    data = json.loads((ROOT / "data" / "regional_metocean" / "data.json").read_text())
    jsonschema.validate(data, schema)
    for region in data["regions"]:
        if region["id"] == "norwegian_sea_heidrun_011025":
            region["wind_resource"]["monthly"]["mean_m_s"].pop()
    with pytest.raises(jsonschema.ValidationError):
        jsonschema.validate(data, schema)

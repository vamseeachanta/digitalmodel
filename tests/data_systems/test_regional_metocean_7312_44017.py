"""US East Coast region 2 of the regional metocean catalogue: buoy 44017 off Montauk (#7312)."""

import calendar
import csv
import gzip
import importlib.util
import math
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    check_wind_resources,
    compute_wind_resource,
    extreme_values,
    load_regional_metocean,
)

REGION = "us_east_montauk_44017"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "isd_996330_44017_hourly.csv.gz"
# Valid and calm hours per used year printed by scripts/data/wind_isd_44017_hourly.py
# from the ISD files read 25 Dec 2026 (completeness table in sources.yml).
HOURS_BY_YEAR = {2003: (8419, 45), 2004: (7927, 78)}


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
    assert wind["record_hours"] == len(rows) == 16_346
    assert wind["calm_hours"] == sum(c for _, c in HOURS_BY_YEAR.values()) == 123
    for year, (hours, calm) in HOURS_BY_YEAR.items():
        year_rows = [r for r in rows if r["time_utc"].startswith(str(year))]
        assert len(year_rows) == hours
        assert sum(1 for r in year_rows if r["wspd_ms"] == "0.0") == calm
        assert hours / ((366 if calendar.isleap(year) else 365) * 24) >= 0.70


def test_statistics_recounted_with_math_only(wind):
    rows = _rows()
    speeds = [float(r["wspd_ms"]) for r in rows]
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3) == 6.891
    assert wind["max_m_s"] == max(speeds) == 21.0
    counts = [0] * 12
    for r in rows:
        if r["wdir_deg"]:
            counts[int(((float(r["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    assert sum(counts) == len(rows) - wind["calm_hours"]
    assert wind["sector_frequencies"] == [round(c / sum(counts), 4) for c in counts]
    mle = wind["weibull_mle_non_calm"]
    calm = wind["calm_hours"] / wind["record_hours"]
    assert (1 - calm) * mle["scale_m_s"] * math.gamma(1 + 1 / mle["k"]) == pytest.approx(
        wind["mean_m_s"], rel=0.01)


def test_stored_statistics_equal_a_recomputation(catalogue, wind):
    computed = compute_wind_resource(SERIES)
    assert {key: wind[key] for key in computed} == computed
    assert check_wind_resources(catalogue) == []


def test_script_keeps_both_deployments_and_drops_garbled_positions():
    spec = importlib.util.spec_from_file_location(
        "wind_isd_44017", ROOT / "scripts" / "data" / "wind_isd_44017_hourly.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    base = mod._base()

    def line(lat, lon):
        text = "0104" + "996330" + "99999" + "200301050700" + "4" + lat + lon
        text += "FM-18+0000DB63 V020" + "2401N01001"
        return text + "9999999N9+00801+99999101061"

    assert base.parse_line(line("+40700", "-072000"))[1:] == (10.0, 240.0)
    assert base.parse_line(line("+40567", "-072000"))[1:] == (10.0, 240.0)
    assert base.parse_line(line("+41100", "-066600")) is None


def test_region_gaps_are_stated(catalogue, wind):
    region = catalogue.regions[REGION]
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        extreme_values(catalogue, REGION, 50)
    # Waves are held since #7312 (NDBC 44017, 2015-2022): test_wave_scatter_ndbc_44017_7312.py.
    assert region["scatter_diagrams"] == [{"database": "wave_scatter",
                                           "record_id": "ndbc-44017-2015-2022"}]
    assert wind["height_m"] is None and wind["height_status"].startswith(NOT_ESTABLISHED)
    # The joint table is held since #7312 from the NDBC 2015-2022 wind (test_joint_wind_wave_44017_7312.py);
    # the ISD 2003-2004 wind years still do not overlap the waves, so the joint wind is not this block's.
    assert "joint wind-wave record" not in region["not_established"]
    assert region["joint_wind_wave"]["wind_citation_id"] != wind["citation_id"]

"""Wind at NDBC 44025 (New York Bight) in the regional metocean catalogue (#7312)."""

import csv
import gzip
import importlib.util
import math
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    check_wind_resources,
    compute_wind_resource,
    load_regional_metocean,
)

REGION = "us_east_ny_bight_44025"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "ndbc_44025_2015_2022_wind_hourly.csv.gz"
SCRIPT = ROOT / "scripts" / "data" / "ndbc_stdmet_wind_hourly.py"
# Hours with WSPD and calm hours per year, printed by scripts/data/ndbc_stdmet_wind_hourly.py
# from the NDBC files 44025h2015 to 44025h2022 fetched 26 Dec 2026 (hashes in sources.yml).
HOURS_BY_YEAR = {2015: (6044, 8), 2016: (8738, 11), 2017: (8405, 10), 2018: (8694, 0),
                 2019: (8670, 7), 2020: (8278, 37), 2021: (8567, 4), 2022: (8759, 7)}


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def wind(catalogue):
    return catalogue.regions[REGION]["wind_resource"]


def _rows():
    with gzip.open(SERIES, "rt", encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_counts_match_the_script_output(wind):
    rows = _rows()
    assert wind["years_used"] == sorted(HOURS_BY_YEAR)
    assert wind["record_hours"] == len(rows) == 66_155
    assert wind["calm_hours"] == sum(c for _, c in HOURS_BY_YEAR.values()) == 84
    for year, (hours, calm) in HOURS_BY_YEAR.items():
        year_rows = [r for r in rows if r["time_utc"].startswith(str(year))]
        assert len(year_rows) == hours
        assert sum(1 for r in year_rows if r["wspd_ms"] == "0.0") == calm


def test_statistics_recounted_with_math_only(wind):
    rows = _rows()
    speeds = [float(r["wspd_ms"]) for r in rows]
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3) == 6.655
    assert wind["max_m_s"] == max(speeds) == 25.1
    counts = [0] * 12
    for r in rows:
        if r["wdir_deg"]:
            counts[int(((float(r["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    # 16,290 non-calm hours carry no WDIR, 8,752 of them in 2022.
    assert sum(counts) == len(rows) - wind["calm_hours"] - 16_290
    assert wind["sector_frequencies"] == [round(c / sum(counts), 4) for c in counts]
    mle = wind["weibull_mle_non_calm"]
    calm = wind["calm_hours"] / wind["record_hours"]
    assert (1 - calm) * mle["scale_m_s"] * math.gamma(1 + 1 / mle["k"]) == pytest.approx(
        wind["mean_m_s"], rel=0.01)


def test_stored_statistics_equal_a_recomputation(catalogue, wind):
    computed = compute_wind_resource(SERIES)
    assert {key: wind[key] for key in computed} == computed
    assert check_wind_resources(catalogue) == []


def test_wind_resource_keeps_its_gaps(wind):
    assert wind["height_m"] is None
    assert "4.1 m" in wind["height_status"]
    assert "eight-minute" in wind["averaging"]
    assert "2022" in wind["not_established"]


def _script():
    spec = importlib.util.spec_from_file_location("ndbc_stdmet_wind_hourly", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _archive(path, speed=12):
    with gzip.open(path, "wt") as handle:
        handle.write(f"#YY MM DD hh mm WDIR WSPD\n2020 01 01 00 00 90 {speed}\n")
    return str(path)


def test_script_refuses_mixed_stations(tmp_path):
    out = tmp_path / "out.csv.gz"
    first = _archive(tmp_path / "44025h2020.txt.gz")
    second = _archive(tmp_path / "44017h2020.txt.gz", 3)
    with pytest.raises(ValueError, match="station"):
        _script().main([str(out), first, second])
    assert not out.exists()


@pytest.mark.parametrize("alias", ["same", "symlink", "hardlink"])
def test_script_preserves_input_archive(tmp_path, alias):
    source = tmp_path / "44025h2020.txt.gz"
    _archive(source)
    original = source.read_bytes()
    out = tmp_path / "out.csv.gz"
    if alias == "symlink":
        out.symlink_to(source)
    elif alias == "hardlink":
        out.hardlink_to(source)
    else:
        out = source
    with pytest.raises(ValueError, match="input"):
        _script().main([str(out), str(source)])
    assert source.read_bytes() == original


def test_station_id_with_internal_h(tmp_path):
    out = tmp_path / "out.csv.gz"
    source = _archive(tmp_path / "4h394h2020.txt.gz")
    assert _script().main([str(out), source]) == 0
    with gzip.open(out, "rt") as handle:
        assert handle.readlines()[1] == "2020-01-01T00:00:00Z,12.0,90\n"


def test_script_keeps_nearest_record_and_drops_missing_values():
    mod = _script()
    lines = [
        "#YY  MM DD hh mm WDIR WSPD GST  WVHT   DPD   APD MWD   PRES  ATMP  WTMP  DEWP  VIS  TIDE",
        "#yr  mo dy hr mn degT m/s  m/s     m   sec   sec degT   hPa  degC  degC  degC   mi    ft",
        "2021 01 01 00 00 334  7.9 10.1 99.00 99.00 99.00 999 1024.8 999.0   9.0 999.0 99.0 99.00",
        "2021 01 01 00 10 330  8.3 10.8 99.00 99.00 99.00 999 1025.3 999.0   9.0 999.0 99.0 99.00",
        "2021 01 01 00 50 999 99.0 99.0 99.00 99.00 99.00 999 1025.3 999.0   9.0 999.0 99.0 99.00",
        "2021 01 01 01 20 999  6.0  7.0 99.00 99.00 99.00 999 1025.3 999.0   9.0 999.0 99.0 99.00",
        "2021 01 01 01 40 120  0.0  0.0 99.00 99.00 99.00 999 1025.3 999.0   9.0 999.0 99.0 99.00",
    ]
    table = mod.hourly(mod.read_records(lines))
    hours = {t.strftime(mod.FORMAT): v for t, v in table.items()}
    assert hours["2021-01-01T00:00:00Z"] == (7.9, 334.0)
    # 01:20 and 01:40 are both 20 min from 01:00 and 02:00; the earlier wins 01:00.
    assert hours["2021-01-01T01:00:00Z"] == (6.0, None)
    # A calm keeps no bearing.
    assert hours["2021-01-01T02:00:00Z"] == (0.0, None)


def test_script_refuses_data_before_a_header():
    with pytest.raises(ValueError, match="before a #YY header"):
        _script().read_records(["2021 01 01 00 00 334  7.9 10.1"])

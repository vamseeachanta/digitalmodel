"""Joint wind speed and Hs table at NDBC 44025 (New York Bight), 2015-2022 (#7312).

Comparators:
- conservation: joint hours plus wind-only hours equal the 66,155 hours of the
  held wind extract, and joint hours plus wave-only hours equal the 68,460
  hours with Hs in the held wave extract;
- independent implementation: numpy.histogram2d over the two held files read
  with the standard csv module and paired on the time_utc key;
- spot value: the largest hourly Hs, 7.08 m at 2020-12-17T06 UTC (see
  test_wave_scatter_ndbc_44025_7312.py), pairs with WSPD 19.3 m/s in the
  held wind extract at the same hour, so cell (18-20 m/s, 7.0-7.5 m) holds it;
- archived-run: data.json equals a recomputation from the held files.
"""

from __future__ import annotations

import copy
import csv
import gzip
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    RegionalMetoceanError,
    check_joint_wind_wave,
    compute_joint_wind_wave,
    load_regional_metocean,
)

ROOT = Path(__file__).resolve().parents[2]
REGION = "us_east_ny_bight_44025"
WIND = ROOT / "data" / "regional_metocean" / "ndbc_44025_2015_2022_wind_hourly.csv.gz"
WAVE = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44025_2015_2022_hourly.csv"
DATA_DIR = ROOT / "data" / "regional_metocean"


@pytest.fixture(scope="module")
def joint():
    return load_regional_metocean().regions[REGION]["joint_wind_wave"]


def _paired():
    with gzip.open(WIND, "rt", encoding="utf-8", newline="") as handle:
        wind = {r["time_utc"]: float(r["wspd_ms"]) for r in csv.DictReader(handle) if r["wspd_ms"]}
    with open(WAVE, encoding="utf-8", newline="") as handle:
        wave = {r["time_utc"]: float(r["hs_m"]) for r in csv.DictReader(handle) if r["hs_m"]}
    return wind, wave


def test_hours_are_conserved(joint):
    wind, wave = _paired()
    assert len(wind) == 66_155 and len(wave) == 68_460
    assert joint["joint_hours"] == 65_815
    assert joint["joint_hours"] + joint["wind_only_hours"] == len(wind)
    assert joint["joint_hours"] + joint["wave_only_hours"] == len(wave)
    assert sum(map(sum, joint["counts"])) == joint["joint_hours"]


def test_counts_match_independent_histogram(joint):
    wind, wave = _paired()
    keys = sorted(set(wind) & set(wave))
    expected, _, _ = np.histogram2d([wind[k] for k in keys], [wave[k] for k in keys],
                                    bins=[joint["wspd_edges_m_s"], joint["hs_edges_m"]])
    assert np.array_equal(expected.astype(int), np.array(joint["counts"]))
    r = np.corrcoef([wind[k] for k in keys], [wave[k] for k in keys])[0, 1]
    assert joint["pearson_r"] == round(float(r), 4)


def test_44025_archived_readings_and_correlation():
    wind, wave = _paired()
    hours = [f"2022-09-16T{hour}:00:00Z" for hour in (19, 20, 21)]
    assert [wind[t] for t in hours] == [3.0, 3.6, 3.2]
    assert [wave[t] for t in hours] == [0.35, 0.35, 0.35]

    # Use tenths of m/s and centimetres so the sums are exact integers.
    # These totals also let readers check Pearson's r without the gzip file.
    keys = sorted(wind.keys() & wave.keys())
    x = [round(10 * wind[t]) for t in keys]
    y = [round(100 * wave[t]) for t in keys]
    n, sx, sy = len(keys), sum(x), sum(y)
    sxx = sum(v * v for v in x)
    syy = sum(v * v for v in y)
    sxy = sum(a * b for a, b in zip(x, y))
    assert (n, sx, sy) == (65_815, 4_382_423, 8_502_984)
    assert (sxx, syy, sxy) == (369_071_257, 1_439_204_148, 677_577_861)
    r = (n * sxy - sx * sy) / math.sqrt((n * sxx - sx**2) * (n * syy - sy**2))
    assert round(r, 4) == 0.6866


def test_largest_hs_hour_lands_in_its_cell(joint):
    wind, wave = _paired()
    hour = "2020-12-17T06:00:00Z"
    assert (wind[hour], wave[hour]) == (19.3, 7.08)
    i = joint["wspd_edges_m_s"].index(18.0)
    j = joint["hs_edges_m"].index(7.0)
    assert joint["counts"][i][j] >= 1
    # No hour has Hs at or above 7.5 m.
    assert all(sum(row[j + 1:]) == 0 for row in joint["counts"])


def test_stored_table_equals_a_recomputation(joint):
    computed = compute_joint_wind_wave(WIND, WAVE, joint["wspd_edges_m_s"], joint["hs_edges_m"])
    assert {key: joint[key] for key in computed} == computed
    assert check_joint_wind_wave() == []


def test_joint_block_keeps_its_gaps(joint):
    assert "60 minutes" in joint["pairing"]
    assert "not established" in joint["not_established"]
    wind = load_regional_metocean().regions[REGION]["wind_resource"]
    assert "joint wind-wave" not in wind["not_established"]


def test_value_outside_the_edges_is_refused(tmp_path):
    wind = tmp_path / "wind.csv.gz"
    wave = tmp_path / "wave.csv"
    with gzip.open(wind, "wt", encoding="utf-8") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n2021-01-01T00:00:00Z,30.0,90\n")
    wave.write_text("time_utc,hs_m,tp_s\n2021-01-01T00:00:00Z,1.0,8\n", encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="outside the bin edges"):
        compute_joint_wind_wave(wind, wave, [0.0, 2.0, 26.0], [0.0, 0.5, 12.0])


def test_loader_refuses_counts_that_do_not_sum_to_joint_hours(tmp_path):
    for name in ("schema.json", "sources.yml"):
        shutil.copy(DATA_DIR / name, tmp_path / name)
    data = json.loads((DATA_DIR / "data.json").read_text(encoding="utf-8"))
    bad = copy.deepcopy(data)
    region = next(r for r in bad["regions"] if r["id"] == REGION)
    region["joint_wind_wave"]["counts"][0][0] += 1
    (tmp_path / "data.json").write_text(json.dumps(bad), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="joint counts sum"):
        load_regional_metocean(tmp_path)


def test_constant_series_is_refused_rather_than_divided_by_zero(tmp_path):
    wind = tmp_path / "wind.csv.gz"
    wave = tmp_path / "wave.csv"
    with gzip.open(wind, "wt", encoding="utf-8") as handle:
        handle.write("time_utc,wspd_ms,wdir_deg\n"
                     "2021-01-01T00:00:00Z,0.0,\n2021-01-01T01:00:00Z,0.0,\n")
    wave.write_text("time_utc,hs_m,tp_s\n2021-01-01T00:00:00Z,1.0,8\n"
                    "2021-01-01T01:00:00Z,2.0,8\n", encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="pearson_r is undefined"):
        compute_joint_wind_wave(wind, wave, [0.0, 2.0, 26.0], [0.0, 0.5, 12.0])


def _hourly_files(tmp_path, wind, wave, last="2022-09-16T21:00:00Z"):
    times = ["2022-09-16T19:00:00Z", "2022-09-16T20:00:00Z", last]
    wind_path, wave_path = tmp_path / "wind.csv.gz", tmp_path / "wave.csv"
    with gzip.open(wind_path, "wt", encoding="utf-8") as handle:
        handle.write("time_utc,wspd_ms\n")
        handle.writelines(f"{t},{v}\n" for t, v in zip(times, wind))
    wave_path.write_text("time_utc,hs_m\n" + "".join(
        f"{t},{v}\n" for t, v in zip(times, wave)), encoding="utf-8")
    return wind_path, wave_path


@pytest.mark.parametrize("wind,wave", [
    ([3.0, 3.6, 3.2], [0.35] * 3),  # 44025, 19–21 UTC on 16 September 2022
    ([3.2] * 3, [1, 2, 3]),
    ([3.2] * 3, [0.8] * 3),
])
def test_constant_decimals_have_no_correlation(tmp_path, wind, wave):
    paths = _hourly_files(tmp_path, wind, wave)
    with pytest.raises(RegionalMetoceanError, match="pearson_r is undefined"):
        compute_joint_wind_wave(*paths, [0, 26], [0, 12])


@pytest.mark.parametrize("edge", [float("nan"), float("inf")])
def test_nonfinite_joint_edges(tmp_path, edge):
    paths = _hourly_files(tmp_path, [1, 3, 5], [1, 2, 0.5])
    with pytest.raises(RegionalMetoceanError, match="edges"):
        compute_joint_wind_wave(*paths, [0, 2, edge], [0, 12])


@pytest.mark.parametrize("edge", [0, 1.25])
def test_loader_refuses_empty_or_reversed_joint_bins(tmp_path, edge):
    for name in ("schema.json", "sources.yml"):
        shutil.copy(DATA_DIR / name, tmp_path / name)
    data = json.loads((DATA_DIR / "data.json").read_text(encoding="utf-8"))
    region = next(r for r in data["regions"] if r["id"] == REGION)
    region["joint_wind_wave"]["hs_edges_m"][1] = edge
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="edges"):
        load_regional_metocean(tmp_path)


@pytest.mark.parametrize("last", [
    "", "2022-09-16", "21:00", "2022-09-16T21:30:00Z",
    "2022-09-16T19:00:00Z", "2022-09-16T21:00:00+01:00",
])
def test_joint_keys_require_unique_utc_hours(tmp_path, last):
    paths = _hourly_files(tmp_path, [1, 3, 5], [1, 2, 0.5], last)
    with pytest.raises(RegionalMetoceanError, match="timestamp"):
        compute_joint_wind_wave(*paths, [0, 26], [0, 12])


@pytest.mark.parametrize("wind,wave", [("NaN", ""), ("", "NaN")])
def test_unpaired_nonfinite_measurements_are_refused(tmp_path, wind, wave):
    paths = _hourly_files(tmp_path, [1, 3, wind], [1, 2, wave])
    with pytest.raises(RegionalMetoceanError, match="finite"):
        compute_joint_wind_wave(*paths, [0, 26], [0, 12])

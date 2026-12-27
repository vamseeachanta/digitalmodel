"""Joint wind speed and Hs table at NDBC 44017 (Montauk Point), 2015-2022 (#7312).

Comparators:
- conservation: joint hours plus wind-only hours equal the 50,959 hours of the
  wind extract built from the NDBC stdmet files 44017h2015 to 44017h2022, and
  joint hours plus wave-only hours equal the 58,120 hours with Hs in the held
  wave extract (the same eight files, sha256 in data/wave_scatter/sources.yml);
- independent implementation: numpy.histogram2d over the two held files read
  with the standard csv module and paired on the time_utc key;
- spot value: the largest hourly WSPD of the record, 22.0 m/s, is the stdmet
  line 2016 01 23 15 50 (WDIR 68, WVHT 5.03 m); it is the only hour at or
  above 22 m/s, so cell (22-24 m/s, 5.0-5.5 m) holds exactly one hour;
- archived-run: data.json equals a recomputation from the held files.
"""

from __future__ import annotations

import csv
import gzip
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    check_joint_wind_wave,
    compute_joint_wind_wave,
    load_regional_metocean,
)

ROOT = Path(__file__).resolve().parents[2]
REGION = "us_east_montauk_44017"
WIND = ROOT / "data" / "regional_metocean" / "ndbc_44017_2015_2022_wind_hourly.csv.gz"
WAVE = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44017_2015_2022_hourly.csv"


@pytest.fixture(scope="module")
def joint():
    return load_regional_metocean().regions[REGION]["joint_wind_wave"]


def _paired():
    with gzip.open(WIND, "rt", encoding="utf-8", newline="") as handle:
        wind = {r["time_utc"]: (float(r["wspd_ms"]), r["wdir_deg"])
                for r in csv.DictReader(handle) if r["wspd_ms"]}
    with open(WAVE, encoding="utf-8", newline="") as handle:
        wave = {r["time_utc"]: float(r["hs_m"]) for r in csv.DictReader(handle) if r["hs_m"]}
    return wind, wave


def test_hours_are_conserved(joint):
    wind, wave = _paired()
    assert len(wind) == 50_959 and len(wave) == 58_120
    assert joint["joint_hours"] == 50_328
    assert joint["joint_hours"] + joint["wind_only_hours"] == len(wind)
    assert joint["joint_hours"] + joint["wave_only_hours"] == len(wave)
    assert sum(map(sum, joint["counts"])) == joint["joint_hours"]


def test_counts_match_independent_histogram(joint):
    wind, wave = _paired()
    keys = sorted(set(wind) & set(wave))
    speeds = [wind[k][0] for k in keys]
    heights = [wave[k] for k in keys]
    expected, _, _ = np.histogram2d(speeds, heights,
                                    bins=[joint["wspd_edges_m_s"], joint["hs_edges_m"]])
    assert np.array_equal(expected.astype(int), np.array(joint["counts"]))
    assert joint["pearson_r"] == round(float(np.corrcoef(speeds, heights)[0, 1]), 4)


def test_largest_wind_hour_matches_the_stdmet_line(joint):
    wind, wave = _paired()
    hour = "2016-01-23T16:00:00Z"  # stdmet line 2016 01 23 15 50, nearest the top of hour 16
    assert wind[hour] == (22.0, "68")
    assert wave[hour] == 5.03
    assert max(speed for speed, _ in wind.values()) == 22.0
    i = joint["wspd_edges_m_s"].index(22.0)
    j = joint["hs_edges_m"].index(5.0)
    assert joint["counts"][i][j] == 1
    assert sum(joint["counts"][i]) == 1 and sum(joint["counts"][i + 1]) == 0


def test_stored_table_equals_a_recomputation(joint):
    computed = compute_joint_wind_wave(WIND, WAVE, joint["wspd_edges_m_s"], joint["hs_edges_m"])
    assert {key: joint[key] for key in computed} == computed
    assert REGION not in check_joint_wind_wave()


def test_joint_block_cites_the_ndbc_wind_not_the_isd_record(joint):
    region = load_regional_metocean().regions[REGION]
    assert joint["wind_citation_id"] == "ndbc_44017_stdmet_2015_2022_wind"
    assert joint["wave_citation_id"] == "ndbc_44017_stdmet_2015_2022"
    # The ISD 2003-2004 wind resource stays as it was; only the joint table uses the NDBC wind.
    assert region["wind_resource"]["years_used"] == [2003, 2004]
    assert "60 minutes" in joint["pairing"]
    assert "not established" in joint["not_established"]
    assert "do not overlap" not in region["not_established"]

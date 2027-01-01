"""Ten-year wave scatter, WA DoT Cape Naturaliste 02 buoy, 2011-2020 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the ten UTC calendar years 2011-01-01T00 to
  2020-12-31T23 (87,672 h: 3,653 days, leap years 2012, 2016 and 2020);
- independent implementation: numpy.histogram2d over the held CSV read
  with the standard csv module;
- extract rule: a zero peak period is not a measured period, so it never
  reaches the held file (the source files carry WPPE 0.0 with flag 1);
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import importlib.util
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DOTWA_CAPE_NATURALISTE_02,
    build_dotwa_cape_naturaliste_record,
    load_wave_scatter,
    sea_state_cases,
)

ROW = "dotwa-cape-naturaliste-02-2011-2020"
SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "data" / "dotwa_wave_hourly.py"


@pytest.fixture(scope="module")
def rows():
    return {r["id"]: r for r in load_wave_scatter()}


@pytest.fixture(scope="module")
def row(rows):
    return rows[ROW]


def _pairs():
    with open(DOTWA_CAPE_NATURALISTE_02, encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]


def test_record_length_and_gaps(row):
    record = row["record"]
    assert record["start_utc"] == "2011-01-01T00:00:00Z"
    assert record["end_utc"] == "2020-12-31T23:00:00Z"
    assert record["record_hours"] == 3653 * 24
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]
    # The 2017 file ends 2017-12-22T18:54Z and the next starts 2018-01-25T05:24Z
    # (source time_coverage attributes): at least 801 hours without a sample.
    assert record["longest_gap_hours"] >= 801


def test_counts_match_independent_histogram(row):
    rows, pairs = _pairs()
    assert len(rows) == row["record"]["record_hours"]
    hs, tp = np.array(pairs).T
    assert tp.min() > 0.0  # zero periods are skipped by the extract rule
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert expected.sum() == len(pairs)  # nothing falls outside the edges
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    # Station metadata from the files' global attributes (DoT WA, AODN).
    assert row["station"] == {"publisher_id": "CAPE-NATURALISTE-02", "latitude_deg": -33.5347,
                              "longitude_deg": 114.7645, "water_depth_m": 50.0}
    assert row["period_basis"] == "peak_spectral_period_wppe"
    assert row["tp_edges_s"][0] == 1.0 and row["tp_edges_s"][-1] == 30.0
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("Creative Commons Attribution 4.0")
    assert row["citation"]["page"].count("sha256") == 1
    assert row["citation"]["page"].count(" 20") >= 11  # eleven yearly files listed


def test_uncounted_years_name_the_instrument_of_each_source_file(row):
    # Source global attribute ``instrument`` (AODN THREDDS .das): the seven files
    # 2004-04-27 to 2010-02-10 name Datawell Waverider FL; the 2010-02-11 to
    # 2010-12-31 file names the same Directional Waverider MK III as the eleven
    # counted files, so 2010 is left out by the calendar window, not the instrument.
    reason = row["not_established"][0]
    assert "2004-2010 files name another instrument" not in reason
    assert "up to 2010-02-10" in reason and "Waverider FL" in reason
    assert "2010-02-11 to 2010-12-31" in reason and "MK III" in reason
    assert "calendar window" in reason


def test_zero_period_sample_is_skipped(tmp_path):
    netcdf4 = pytest.importorskip("netCDF4")
    path = tmp_path / "buoy.nc"
    with netcdf4.Dataset(path, "w") as ds:
        ds.createDimension("TIME", 3)
        times = ds.createVariable("TIME", "f8", ("TIME",))
        hs = ds.createVariable("WSSH", "f4", ("TIME",))
        tp = ds.createVariable("WPPE", "f4", ("TIME",))
        flag = ds.createVariable("WAVE_quality_control", "i1", ("TIME",))
        # 2000-01-01 00:05, 00:35 and 01:05 UTC as days since 1950-01-01.
        base = 18262.0
        times[:] = [base + 5 / 1440, base + 35 / 1440, base + 65 / 1440]
        hs[:] = [2.0, 2.5, 3.0]
        tp[:] = [0.0, 9.0, 10.0]
        flag[:] = [1, 1, 1]
    spec = importlib.util.spec_from_file_location("dotwa_wave_hourly", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    out = tmp_path / "out.csv"
    assert module.main([str(out), "--start", "2000-01-01T00:00:00Z",
                        "--end", "2000-01-01T01:00:00Z", str(path)]) == 0
    assert out.read_text(encoding="utf-8").splitlines() == [
        "time_utc,hs_m,tp_s",
        "2000-01-01T00:00:00Z,2.5,9",  # the 00:05 sample has WPPE 0 and is skipped
        "2000-01-01T01:00:00Z,3,10",
    ]


def test_data_json_rebuilds_from_held_record(rows):
    built = json.loads(json.dumps(build_dotwa_cape_naturaliste_record()))
    stored = {k: v for k, v in rows[built["id"]].items() if k != "citation"}
    assert built == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)
    assert {case["environment"]["water_depth_m"] for case in cases} == {50.0}

"""Three-year wave scatter, NDBC 44008 (Nantucket), 1996-1998 (#7313).

The files 44008h1996 to 44008h1998 have a ``YY`` header and two-digit years,
read as 19YY, and give DPD to two decimals. Every held DPD is the reciprocal
of a frequency on a 0.01 Hz step (16.67 s = 1/0.06 Hz, 25.00 s = 1/0.04 Hz),
unlike the 0.1 s step of 1982-1995, so the three years form a row of their
own. 44008h1996 holds one hour at DPD 25.00 s (Hs 0.02 m, 1996-07-09T17 UTC),
beyond the 23 s edge of the other 44008 rows, so this row counts Tp on the
1 to 30 s edges. The 14 lines of 44008h1996 with DPD 0.00 are gaps.

Comparators:
- reader: the first line of 44008h1996, read back as written;
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (1996-01-01T00 to
  1998-12-31T23 UTC, 26,304 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 9.35 m at
  1996-09-02T04 UTC (DPD 16.67 s), is the WVHT of the 44008h1996 stdmet line
  ``96 09 02 04``;
- period step: every held Tp is 1/f to two decimals with f on a 0.01 Hz step;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import importlib.util
import json
from datetime import datetime, timezone
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter, sea_state_cases

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44008-1996-1998"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_1996_1998_hourly.csv"


def _script():
    path = ROOT / "scripts" / "data" / "ndbc_stdmet_wave_hourly.py"
    spec = importlib.util.spec_from_file_location("ndbc_stdmet_wave_hourly", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows(path=SERIES):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_reader_reads_the_first_1996_line():
    lines = ["YY MM DD hh WD   WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS",
             "96 01 01 00 356   .2   .8   .89  6.25  4.97 999 1014.8 999.0   6.3 999.0 99.0"]
    assert _script().read_records(lines, with_mwd=True) == [
        (datetime(1996, 1, 1, 0, 0, tzinfo=timezone.utc), 0.89, 6.25, None)]


def test_record_length_spans_three_years(row):
    record = row["record"]
    assert record["start_utc"] == "1996-01-01T00:00:00Z"
    assert record["end_utc"] == "1998-12-31T23:00:00Z"
    assert record["record_hours"] == 26304
    assert record["valid_hours"] == 17633
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_hours_per_year():
    valid = [r["time_utc"][:4] for r in _rows() if r["hs_m"] and r["tp_s"]]
    assert {str(y): valid.count(str(y)) for y in range(1996, 1999)} == {
        "1996": 4674, "1997": 6133, "1998": 6826}


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))
    assert hs.max() < row["hs_edges_m"][-1] and tp.max() < row["tp_edges_s"][-1]


def test_largest_hour_is_the_stdmet_value():
    peak = max((r for r in _rows() if r["hs_m"]), key=lambda r: float(r["hs_m"]))
    assert peak == {"time_utc": "1996-09-02T04:00:00Z", "hs_m": "9.35", "tp_s": "16.67"}


def test_longest_period_hour_is_held_inside_the_wide_edges(row):
    longest = max((r for r in _rows() if r["tp_s"]), key=lambda r: float(r["tp_s"]))
    assert longest == {"time_utc": "1996-07-09T17:00:00Z", "hs_m": "0.02", "tp_s": "25"}
    assert row["tp_edges_s"][0] == 1.0 and row["tp_edges_s"][-1] == 30.0


def test_every_period_is_the_reciprocal_of_a_hundredth_hertz():
    # 1/f to two decimals, f = k * 0.01 Hz; 1982-1995 give DPD on a 0.1 s step instead.
    periods = [float(r["tp_s"]) for r in _rows() if r["tp_s"]]
    assert all(abs(100.0 / round(100.0 / t) - t) < 0.006 for t in periods)
    assert not all(abs(t * 10 - round(t * 10)) < 1e-6 for t in periods)


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    assert row["hs_edges_m"][-1] == 12.0
    # MWD is 999 in every line of 44008h1996 to 44008h1998, so no direction table is counted.
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_1996_1998_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_1996_1998_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

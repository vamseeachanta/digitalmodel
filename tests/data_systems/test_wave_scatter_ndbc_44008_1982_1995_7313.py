"""Fourteen-year wave scatter, NDBC 44008 (Nantucket), 1982-1995 (#7313).

The files 44008h1982 to 44008h1995 have a ``YY`` header and two-digit years,
read as 19YY. They hold DPD on a 0.1 s step (``07.10``), and 44008h1996 on
holds two decimals, so the row stops at 1995: no payload eras are pooled.
The record starts at the first line of 44008h1982, 1982-08-18T19 UTC.

Comparators:
- reader: the first line of 44008h1982, read back as written;
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (1982-08-18T19 to
  1995-12-31T23 UTC, 117,197 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 11.4 m at
  1991-08-19T20 UTC (DPD 14.3 s), is the WVHT of the 44008h1991 stdmet line
  ``91 08 19 20``;
- period step: every held Tp is a whole number of tenths of a second;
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
ROW = "ndbc-44008-1982-1995"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_1982_1995_hourly.csv"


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


def test_reader_reads_the_first_1982_line():
    lines = ["YY MM DD hh WD   WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS",
             "82 08 18 19 325 05.1 06.3 01.00 07.10 06.00 999 1015.1  17.3  19.5 999.0 99.0"]
    assert _script().read_records(lines, with_mwd=True) == [
        (datetime(1982, 8, 18, 19, 0, tzinfo=timezone.utc), 1.0, 7.1, None)]


def test_record_length_spans_fourteen_years(row):
    record = row["record"]
    assert record["start_utc"] == "1982-08-18T19:00:00Z"
    assert record["end_utc"] == "1995-12-31T23:00:00Z"
    assert record["record_hours"] == 117197
    assert record["valid_hours"] == 100509
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_hours_per_year():
    valid = [r["time_utc"][:4] for r in _rows() if r["hs_m"] and r["tp_s"]]
    assert {str(y): valid.count(str(y)) for y in range(1982, 1996)} == {
        "1982": 3077, "1983": 6044, "1984": 6979, "1985": 6026, "1986": 7559,
        "1987": 6522, "1988": 7398, "1989": 8583, "1990": 8633, "1991": 8476,
        "1992": 8024, "1993": 6156, "1994": 8566, "1995": 8466}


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
    assert peak == {"time_utc": "1991-08-19T20:00:00Z", "hs_m": "11.4", "tp_s": "14.3"}


def test_every_period_is_on_the_tenth_second_step():
    # 44008h1982 to 44008h1995 give DPD to 0.1 s; 44008h1996 on give two decimals.
    tenths = [float(r["tp_s"]) * 10 for r in _rows() if r["tp_s"]]
    assert all(abs(t - round(t)) < 1e-6 for t in tenths)
    assert max(tenths) == pytest.approx(200.0)


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    assert row["tp_edges_s"][-1] == 23.0
    assert row["hs_edges_m"][-1] == 12.0
    # MWD is 999 in every line of 44008h1982 to 44008h1995, so no direction table is counted.
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_1982_1995_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_1982_1995_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

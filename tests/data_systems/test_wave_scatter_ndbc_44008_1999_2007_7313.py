"""Nine-year wave scatter, NDBC 44008 (Nantucket), 1999-2007 (#7313).

The files 44008h1999 to 44008h2007 are the run that ends where the 2008-2013
row begins. 44008h1999 to 44008h2004 have no minute column and a ``YYYY``
header line; 44008h2005 and 44008h2006 add the minute column under the same
header; 44008h2007 has the ``#YY`` header pair of later years. The stdmet
reader takes its column positions from the header line of each file.

Comparators:
- reader: one line of each layout, with WVHT, DPD and MWD at their header
  positions, read back as written;
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (1999-01-01T00 to
  2007-12-31T23 UTC, 78,888 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 11.46 m at
  1999-09-17T05 UTC (DPD 14.29 s), is the WVHT of the 44008h1999 stdmet line
  ``1999 09 17 05``;
- exclusion: the seven stdmet lines with DPD 0.00 are held as gaps;
- continuity: the 2008-2013 extract starts one hour after this one ends;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import importlib.util
import json
from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter, sea_state_cases

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44008-1999-2007"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_1999_2007_hourly.csv"
NEXT = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2008_2013_hourly.csv"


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


# One line of each stdmet layout, copied from 44008h2004, 44008h2005 and 44008h2007.
LAYOUTS = {
    "no minute column (1999-2004)": [
        "YYYY MM DD hh  WD  WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS  TIDE",
        "2004 01 01 13 319 13.5 16.1  3.14  8.33  5.92 999 1020.3   5.9   6.5  -0.7 99.0 99.00",
    ],
    "minute column, YYYY header (2005-2006)": [
        "YYYY MM DD hh mm  WD  WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS  TIDE",
        "2005 01 01 01 00 179  6.3  7.0  1.59  5.56  4.72 999 1026.5  10.4   8.1   8.5 99.0 99.00",
    ],
    "#YY header pair (2007 on)": [
        "#YY  MM DD hh mm WDIR WSPD GST  WVHT   DPD   APD MWD   PRES  ATMP  WTMP  DEWP  VIS  TIDE",
        "#yr  mo dy hr mn degT m/s  m/s     m   sec   sec degT   hPa  degC  degC  degC  nmi    ft",
        "2007 12 31 23 00 284 12.5 14.4  3.51  7.69  6.24 277 1015.4   7.0   8.1   1.7 99.0 99.00",
    ],
}
EXPECTED = {
    "no minute column (1999-2004)": (datetime(2004, 1, 1, 13, 0, tzinfo=timezone.utc), 3.14, 8.33, None),
    "minute column, YYYY header (2005-2006)": (datetime(2005, 1, 1, 1, 0, tzinfo=timezone.utc), 1.59, 5.56, None),
    "#YY header pair (2007 on)": (datetime(2007, 12, 31, 23, 0, tzinfo=timezone.utc), 3.51, 7.69, 277.0),
}


@pytest.mark.parametrize("layout", sorted(LAYOUTS))
def test_reader_takes_columns_from_the_header(layout):
    assert _script().read_records(LAYOUTS[layout], with_mwd=True) == [EXPECTED[layout]]


def test_reader_without_header_keeps_the_later_layout():
    line = "2007 12 31 23 00 284 12.5 14.4  3.51  7.69  6.24 277 1015.4   7.0   8.1   1.7 99.0 99.00"
    assert _script().read_records([line]) == [EXPECTED["#YY header pair (2007 on)"][:3]]


def test_reader_drops_a_line_without_a_wave_period():
    # 44008h2005 holds WVHT, DPD and APD as 0.00 on this line; 0 s is no wave period.
    line = "2005 08 27 21 00  96  2.2  2.7  0.00  0.00  0.00 999 1019.7  22.3  21.8  19.9 99.0 99.00"
    assert _script().read_records([LAYOUTS["minute column, YYYY header (2005-2006)"][0], line]) == []


# The stdmet lines with WVHT and DPD below 99 but DPD 0.00 (44008h1999 to 44008h2007).
ZERO_PERIOD_HOURS = ("1999-08-31T06:00:00Z", "2000-02-20T02:00:00Z", "2000-04-26T01:00:00Z",
                     "2000-07-26T09:00:00Z", "2000-08-28T04:00:00Z", "2001-01-02T01:00:00Z",
                     "2005-08-27T21:00:00Z")


@pytest.mark.parametrize("hour", ZERO_PERIOD_HOURS)
def test_zero_period_hour_is_held_as_a_gap(hour):
    hours = {r["time_utc"]: r for r in _rows()}
    assert hours[hour] == {"time_utc": hour, "hs_m": "", "tp_s": ""}


def test_reader_refuses_a_header_without_wave_columns():
    with pytest.raises(ValueError, match="WVHT"):
        _script().read_records(["YYYY MM DD hh WD WSPD GST BAR"])


def test_record_length_spans_nine_years(row):
    record = row["record"]
    assert record["start_utc"] == "1999-01-01T00:00:00Z"
    assert record["end_utc"] == "2007-12-31T23:00:00Z"
    assert record["record_hours"] == 78888
    assert record["valid_hours"] == 74650
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_hours_per_year():
    valid = [r["time_utc"][:4] for r in _rows() if r["hs_m"] and r["tp_s"]]
    assert {str(y): valid.count(str(y)) for y in range(1999, 2008)} == {
        "1999": 8504, "2000": 8615, "2001": 6458, "2002": 8719, "2003": 7739,
        "2004": 8526, "2005": 8707, "2006": 8687, "2007": 8695}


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
    assert peak == {"time_utc": "1999-09-17T05:00:00Z", "hs_m": "11.46", "tp_s": "14.29"}


def test_record_joins_the_2008_2013_row():
    last = datetime.strptime(_rows()[-1]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    first = datetime.strptime(_rows(NEXT)[0]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    assert first - last == timedelta(hours=1)


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    assert row["tp_edges_s"][-1] == 23.0
    assert row["hs_edges_m"][-1] == 12.0
    # MWD is 999 in every line of 44008h1999 to 44008h2006, so no direction table is counted.
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_1999_2007_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_1999_2007_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

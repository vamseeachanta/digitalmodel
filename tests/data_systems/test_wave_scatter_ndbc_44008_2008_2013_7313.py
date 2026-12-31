"""Six-year wave scatter, NDBC 44008 (Nantucket), 2008-2013 (#7313).

The files 44008h2008 to 44008h2013 are the run before the missing 2014 file;
44008h2013 ends on 2013-03-26, so the record keeps the rest of 2013 as gaps.

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2008-01-01T00 to
  2013-12-31T23 UTC, 52,608 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module, and a plain sector count of the MWD extract;
- spot value: the largest hourly Hs of the extract, 10.97 m at
  2012-10-29T21 UTC (DPD 13.79 s, MWD 133 deg), is the WVHT of the 44008h2012
  stdmet line ``2012 10 29 20 50`` nearest that hour (10 min before it; the
  21:50 line has no wave values);
- continuity: no 2014 hour is held, and the 2015-2018 extract starts one year
  and one hour after this one ends;
- archived-run: data.json equals a rebuild from the held files.
"""

from __future__ import annotations

import csv
import json
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter, sea_state_cases

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44008-2008-2013"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2008_2013_hourly.csv"
MWD = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2008_2013_hourly_mwd.csv"
NEXT = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2015_2018_hourly.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows(path=SERIES):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_spans_six_years(row):
    record = row["record"]
    assert record["start_utc"] == "2008-01-01T00:00:00Z"
    assert record["end_utc"] == "2013-12-31T23:00:00Z"
    assert record["record_hours"] == 52608
    assert record["valid_hours"] == 40452
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_hours_per_year():
    valid = [r["time_utc"][:4] for r in _rows() if r["hs_m"] and r["tp_s"]]
    assert {y: valid.count(y) for y in ("2008", "2009", "2010", "2011", "2012", "2013")} == {
        "2008": 8413, "2009": 8105, "2010": 6041, "2011": 8201, "2012": 8089, "2013": 1603}


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_direction_table_matches_plain_sector_count(row):
    table = row["wave_direction"]
    assert table["valid_hours"] == row["record"]["valid_hours"]
    assert table["missing_direction_hours"] == 0
    hs_rows, mwd_rows = _rows(), _rows(MWD)
    assert [r["time_utc"] for r in hs_rows] == [r["time_utc"] for r in mwd_rows]
    edges = table["hs_edges_m"]
    expected = [[0] * 12 for _ in range(len(edges) - 1)]
    for a, b in zip(hs_rows, mwd_rows):
        if not (a["hs_m"] and a["tp_s"]):
            continue
        sector = int(((float(b["mwd_deg"]) + 15.0) % 360.0) // 30.0)
        band = int(np.searchsorted(edges, float(a["hs_m"]), side="right")) - 1
        expected[band][sector] += 1
    assert table["counts"] == expected


def test_largest_hour_is_the_stdmet_value():
    peak = max((r for r in _rows() if r["hs_m"]), key=lambda r: float(r["hs_m"]))
    assert peak == {"time_utc": "2012-10-29T21:00:00Z", "hs_m": "10.97", "tp_s": "13.79"}
    mwd = {r["time_utc"]: r["mwd_deg"] for r in _rows(MWD)}
    assert mwd[peak["time_utc"]] == "133"


def test_record_stops_before_the_missing_2014_file():
    rows = _rows()
    assert not any(r["time_utc"].startswith("2014") for r in rows + _rows(NEXT))
    assert max(r["time_utc"] for r in rows if r["hs_m"]) < "2013-03-27"
    last = datetime.strptime(rows[-1]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    first = datetime.strptime(_rows(NEXT)[0]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    assert first - last == timedelta(days=365, hours=1)


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # DPD reaches 19.05 s, so the Tp edges run to 23 s as in the 2015-2018 row.
    assert row["tp_edges_s"][-1] == 23.0
    assert row["hs_edges_m"][-1] == 12.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_2008_2013_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_2008_2013_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

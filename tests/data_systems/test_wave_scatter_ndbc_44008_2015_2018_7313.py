"""Four-year wave scatter, NDBC 44008 (Nantucket), 2015-2018 (#7313).

The station has no 2014 historical stdmet file, so 2015 is the first year of
the run of files that joins the 2019-2023 row.

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2015-01-01T00 to
  2018-12-31T23 UTC, 35,064 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module, and a plain sector count of the MWD extract;
- spot value: the largest hourly Hs of the extract, 9.04 m at
  2016-01-24T05 UTC (DPD 11.43 s, MWD 73 deg), is the WVHT of the 44008h2016
  stdmet line ``2016 01 24 04 50`` nearest that hour (10 min before it);
- continuity: the extract ends one hour before the 2019-2023 extract starts;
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
ROW = "ndbc-44008-2015-2018"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2015_2018_hourly.csv"
MWD = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2015_2018_hourly_mwd.csv"
NEXT = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2019_2023_hourly.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows(path=SERIES):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_spans_four_years(row):
    record = row["record"]
    assert record["start_utc"] == "2015-01-01T00:00:00Z"
    assert record["end_utc"] == "2018-12-31T23:00:00Z"
    assert record["record_hours"] == 35064
    assert record["valid_hours"] == 27250
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_hours_per_year():
    valid = [r["time_utc"][:4] for r in _rows() if r["hs_m"] and r["tp_s"]]
    assert {y: valid.count(y) for y in ("2015", "2016", "2017", "2018")} == {
        "2015": 8409, "2016": 6755, "2017": 6279, "2018": 5807}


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
    assert peak == {"time_utc": "2016-01-24T05:00:00Z", "hs_m": "9.04", "tp_s": "11.43"}
    mwd = {r["time_utc"]: r["mwd_deg"] for r in _rows(MWD)}
    assert mwd[peak["time_utc"]] == "73"


def test_record_joins_the_2019_2023_extract():
    last = datetime.strptime(_rows()[-1]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    first = datetime.strptime(_rows(NEXT)[0]["time_utc"], "%Y-%m-%dT%H:%M:%SZ")
    assert first - last == timedelta(hours=1)


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # DPD reaches 19.05 s, so the Tp edges run to 23 s as in the 2019-2023 row.
    assert row["tp_edges_s"][-1] == 23.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_2015_2018_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_2015_2018_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

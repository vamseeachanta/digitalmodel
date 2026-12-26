"""Five-year wave scatter, NDBC 42001 (Mid Gulf of Mexico), 2019-2023 (#7308).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2019-01-01T00 to
  2023-12-31T23 UTC, 43,824 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot values: the largest hourly Hs of the extract, 5.60 m at
  2023-12-16T02 UTC (DPD 10.81 s), is the WVHT of the 42001h2023 stdmet line
  ``2023 12 16 02 10`` (10 min after that hour); the longest DPD, 23.53 s at
  2019-07-20T23 UTC (WVHT 0.35 m), is that of the 42001h2019 line
  ``2019 07 20 22 40`` (20 min before it), which is why the row uses the
  1 to 30 s period edges;
- archived-run: data.json equals a rebuild from the held files.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter, sea_state_cases

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-42001-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_42001_2019_2023_hourly.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows():
    with open(SERIES, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_and_coverage(row):
    record = row["record"]
    assert record["start_utc"] == "2019-01-01T00:00:00Z"
    assert record["end_utc"] == "2023-12-31T23:00:00Z"
    assert record["record_hours"] == 43824
    assert record["valid_hours"] == 18626
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_spot_values_are_the_stdmet_lines():
    rows = [r for r in _rows() if r["hs_m"]]
    assert max(rows, key=lambda r: float(r["hs_m"])) == {
        "time_utc": "2023-12-16T02:00:00Z", "hs_m": "5.6", "tp_s": "10.81"}
    assert max(rows, key=lambda r: float(r["tp_s"])) == {
        "time_utc": "2019-07-20T23:00:00Z", "hs_m": "0.35", "tp_s": "23.53"}


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "42001", "latitude_deg": 25.922,
                              "longitude_deg": -89.638, "water_depth_m": 3195.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    assert row["hs_edges_m"][-1] == 12.0
    assert row["tp_edges_s"][0] == 1.0 and row["tp_edges_s"][-1] == 30.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_gaps_are_stated(row):
    # Less than half the hours hold Hs and Tp; the row says so.
    assert row["record"]["valid_hours"] / row["record"]["record_hours"] < 0.5
    assert any("hurricane seasons" in note for note in row["not_established"])


def test_direction_table_counts_the_same_hours(row):
    direction = row["wave_direction"]
    assert direction["valid_hours"] + direction["missing_direction_hours"] == \
        row["record"]["valid_hours"]
    assert sum(map(sum, direction["counts"])) == direction["valid_hours"]


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_42001_multiyear_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_42001_multiyear_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

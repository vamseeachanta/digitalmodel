"""Five-year wave scatter, NDBC 42040 (Luke Offshore Test Platform, 192 m), 2019-2023 (#7308).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2019-01-01T00 to
  2023-12-31T23 UTC, 43,824 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot values: the largest hourly Hs, 8.27 m at 2021-08-29T13 UTC (DPD
  12.12 s), is the WVHT of the 42040h2021 stdmet line ``2021 08 29 12 40``
  (20 min before that hour); the last hour of the 2020 file,
  2020-09-15T02 UTC, holds Hs 5.67 m, so the record stops inside a storm;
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
ROW = "ndbc-42040-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_42040_2019_2023_hourly.csv"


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
    assert record["valid_hours"] == 36567
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert record["longest_gap_hours"] == 5126
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_spot_values_are_the_stdmet_lines():
    rows = _rows()
    held = [r for r in rows if r["hs_m"]]
    assert max(held, key=lambda r: float(r["hs_m"])) == {
        "time_utc": "2021-08-29T13:00:00Z", "hs_m": "8.27", "tp_s": "12.12"}
    last_2020 = [r for r in held if r["time_utc"].startswith("2020")][-1]
    assert last_2020 == {"time_utc": "2020-09-15T02:00:00Z", "hs_m": "5.67", "tp_s": "10"}


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "42040", "latitude_deg": 29.207,
                              "longitude_deg": -88.237, "water_depth_m": 192.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # Hs reaches 8.27 m and DPD 14.81 s, inside the 12 m and 18 s outer edges.
    assert row["hs_edges_m"][-1] == 12.0
    assert row["tp_edges_s"][-1] == 18.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_storm_cut_and_gap_are_stated(row):
    notes = " ".join(row["not_established"])
    assert "2020-09-15" in notes and "2021-04-16" in notes


def test_direction_table_counts_the_same_hours(row):
    direction = row["wave_direction"]
    assert direction["valid_hours"] == 33170
    assert direction["valid_hours"] + direction["missing_direction_hours"] == \
        row["record"]["valid_hours"]
    assert sum(map(sum, direction["counts"])) == direction["valid_hours"]


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_42040_multiyear_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_42040_multiyear_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

"""Five-year wave scatter, NDBC 42002 (West Gulf of Mexico), 2019-2023 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2019-01-01T00 to
  2023-12-31T23 UTC, 43,824 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 10.76 m at
  2020-10-09T05 UTC (DPD 12.12 s), is the WVHT of the 42002h2020 stdmet line
  ``2020 10 09 04 40`` nearest that hour (20 min before it);
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter, sea_state_cases

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-42002-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_42002_2019_2023_hourly.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows():
    with open(SERIES, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_spans_five_years(row):
    record = row["record"]
    assert record["start_utc"] == "2019-01-01T00:00:00Z"
    assert record["end_utc"] == "2023-12-31T23:00:00Z"
    assert record["record_hours"] == 43824
    assert record["valid_hours"] == 42789
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_largest_hour_is_the_stdmet_value():
    peak = max((r for r in _rows() if r["hs_m"]), key=lambda r: float(r["hs_m"]))
    assert peak == {"time_utc": "2020-10-09T05:00:00Z", "hs_m": "10.76", "tp_s": "12.12"}


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "42002", "latitude_deg": 25.95,
                              "longitude_deg": -93.78, "water_depth_m": 3208.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # Hs reaches 10.76 m and DPD 16.0 s, inside the 12 m and 18 s outer edges.
    assert row["hs_edges_m"][-1] == 12.0
    assert row["tp_edges_s"][-1] == 18.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_42002_multiyear_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_42002_multiyear_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)


def test_no_gap_within_six_hours_of_a_storm_hour():
    # Every hour within 6 h of an hourly Hs of 5 m or more holds a value, so
    # the gaps of this record do not cut the storm peaks it counts.
    rows = _rows()
    storm = [i for i, r in enumerate(rows) if r["hs_m"] and float(r["hs_m"]) >= 5.0]
    assert storm
    for i in storm:
        for r in rows[max(0, i - 6): i + 7]:
            assert r["hs_m"] and r["tp_s"], r["time_utc"]

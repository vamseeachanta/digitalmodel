"""Multi-year wave scatter, WA DoT Rottnest Island 02 buoy, 2005-2010 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2005-01-01T00 to
  2010-12-31T15 UTC);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import gzip
import json

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DOTWA_ROTTNEST_02,
    build_dotwa_rottnest_record,
    load_wave_scatter,
    sea_state_cases,
)

ROW = "dotwa-rottnest-island-02-2005-2010"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _pairs():
    with gzip.open(DOTWA_ROTTNEST_02, "rt", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]


def test_record_length_spans_six_years(row):
    record = row["record"]
    assert record["start_utc"] == "2005-01-01T00:00:00Z"
    assert record["end_utc"] == "2010-12-31T15:00:00Z"
    assert record["record_hours"] == 52576
    assert record["valid_hours"] == 50202
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_counts_match_independent_histogram(row):
    rows, pairs = _pairs()
    assert len(rows) == row["record"]["record_hours"]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    # Station metadata from the files' global attributes (DoT WA, AODN).
    assert row["station"] == {"publisher_id": "ROTTNEST-ISLAND-02", "latitude_deg": -32.0942,
                              "longitude_deg": 115.4078, "water_depth_m": 48.0}
    assert row["period_basis"] == "peak_spectral_period_wppe"
    assert row["tp_edges_s"][-1] == 23.0
    assert row["citation"]["reuse_terms"].startswith("Creative Commons Attribution 4.0")


def test_data_json_rebuilds_from_held_record(row):
    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_dotwa_rottnest_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

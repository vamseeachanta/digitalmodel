"""Multi-year wave scatter, WA DoT Exmouth buoy, 2006-2009 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2006-10-03T16 to
  2009-08-17T03 UTC, the first and last sample hours of the four yearly
  delayed-mode files);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import json

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DOTWA_EXMOUTH,
    build_dotwa_exmouth_record,
    build_dotwa_rottnest_record,
    load_wave_scatter,
    sea_state_cases,
)

ROW = "dotwa-exmouth-2006-2009"


@pytest.fixture(scope="module")
def rows():
    return {r["id"]: r for r in load_wave_scatter()}


@pytest.fixture(scope="module")
def row(rows):
    return rows[ROW]


def _pairs():
    with open(DOTWA_EXMOUTH, encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]


def test_record_length_and_gaps(row):
    record = row["record"]
    assert record["start_utc"] == "2006-10-03T16:00:00Z"
    assert record["end_utc"] == "2009-08-17T03:00:00Z"
    assert record["record_hours"] == 25164
    assert record["valid_hours"] == 21555
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]
    # The yearly files leave 2007-12-31T03 to 2008-01-03T20 UTC uncovered (90 h).
    assert record["longest_gap_hours"] >= 90


def test_counts_match_independent_histogram(row):
    rows, pairs = _pairs()
    assert len(rows) == row["record"]["record_hours"]
    hs, tp = np.array(pairs).T
    assert hs.max() == 5.66 and tp.max() == 22.22
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    # Station metadata from the files' global attributes (DoT WA, AODN).
    assert row["station"] == {"publisher_id": "EXMOUTH", "latitude_deg": -21.6994,
                              "longitude_deg": 114.0986, "water_depth_m": 54.0}
    assert row["period_basis"] == "peak_spectral_period_wppe"
    assert row["tp_edges_s"][-1] == 23.0
    assert row["citation"]["reuse_terms"].startswith("Creative Commons Attribution 4.0")


def test_data_json_rebuilds_from_held_records(rows):
    for builder in (build_dotwa_exmouth_record, build_dotwa_rottnest_record):
        built = json.loads(json.dumps(builder()))
        stored = {k: v for k, v in rows[built["id"]].items() if k != "citation"}
        assert built == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

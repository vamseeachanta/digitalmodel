"""Five-year wave scatter, WA DoT Cape Naturaliste 02 buoy, 2005-2009 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the five UTC calendar years 2005-01-01T00 to
  2009-12-31T23 (43,824 h: 1,826 days, leap year 2008);
- independent implementation: numpy.histogram2d over the held CSV read
  with the standard csv module;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import json

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DOTWA_CAPE_NATURALISTE_02_2005_2009,
    build_dotwa_cape_naturaliste_2005_2009_record,
    load_wave_scatter,
    sea_state_cases,
)

ROW = "dotwa-cape-naturaliste-02-2005-2009"


@pytest.fixture(scope="module")
def rows():
    return {r["id"]: r for r in load_wave_scatter()}


@pytest.fixture(scope="module")
def row(rows):
    return rows[ROW]


def _pairs():
    with open(DOTWA_CAPE_NATURALISTE_02_2005_2009, encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]


def test_record_length_and_gaps(row):
    record = row["record"]
    assert record["start_utc"] == "2005-01-01T00:00:00Z"
    assert record["end_utc"] == "2009-12-31T23:00:00Z"
    assert record["record_hours"] == 1826 * 24
    assert record["valid_hours"] == 42170
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]
    # Longest run without a good sample in the held extract: 225 h from 2008-05-26T07Z.
    assert record["longest_gap_hours"] == 225


def test_counts_match_independent_histogram(row):
    rows, pairs = _pairs()
    assert len(rows) == row["record"]["record_hours"]
    hs, tp = np.array(pairs).T
    # Tp in the held extract runs from 3.79 s to 22.86 s: inside the 2 to 23 s edges.
    assert tp.min() == 3.79 and tp.max() == 22.86
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert expected.sum() == len(pairs)  # nothing falls outside the edges
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    # Station metadata from the files' global attributes (DoT WA, AODN):
    # geospatial_lat_min -33.534709, geospatial_lon_min 114.764455, water_depth 50.0.
    assert row["station"] == {"publisher_id": "CAPE-NATURALISTE-02", "latitude_deg": -33.5347,
                              "longitude_deg": 114.7645, "water_depth_m": 50.0}
    assert row["period_basis"] == "peak_spectral_period_wppe"
    assert row["tp_edges_s"][0] == 2.0 and row["tp_edges_s"][-1] == 23.0
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("Creative Commons Attribution 4.0")
    assert row["citation"]["page"].count("sha256") == 1
    assert row["citation"]["page"].count(" 20") >= 6  # six source files listed


def test_instrument_and_window_are_stated(row):
    # Source attribute ``instrument``: every file from 2004-04-27 to 2010-02-10 names
    # Datawell Waverider FL; the 2010-02-11 file onward names Directional Waverider MK III.
    reason = row["not_established"][0]
    assert "Waverider FL" in reason and "2010-02-11" in reason and "2011-2020" in reason
    # The buoy file gap 2008-12-26 to 2009-01-02 is a gap of the record, not of the window.
    assert "2008-12-26" in " ".join(row["not_established"])


def test_largest_hourly_hs_is_not_a_design_value(row):
    text = " ".join(row["not_established"])
    assert "8.2 m" in text and "2009-07-20" in text


def test_data_json_rebuilds_from_held_record(rows):
    built = json.loads(json.dumps(build_dotwa_cape_naturaliste_2005_2009_record()))
    stored = {k: v for k, v in rows[built["id"]].items() if k != "citation"}
    assert built == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)
    assert {case["environment"]["water_depth_m"] for case in cases} == {50.0}


def test_rows_of_the_same_buoy_do_not_overlap(rows):
    early, late = rows[ROW]["record"], rows["dotwa-cape-naturaliste-02-2011-2020"]["record"]
    assert early["end_utc"] < late["start_utc"]

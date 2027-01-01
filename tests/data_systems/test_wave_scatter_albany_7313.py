"""Ten-year wave scatter, WA DoT Albany 04 buoy, 2011-2020 (#7313).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the ten UTC calendar years 2011-01-01T00 to
  2020-12-31T23 (87,672 h: 3,653 days, leap years 2012, 2016 and 2020);
- independent implementation: numpy.histogram2d over the held CSV read
  with the standard csv module;
- extract rule: a zero peak period never reaches the held file (14 samples
  with WPPE 0.0 and flag 1 in the 2012 to 2015 source files);
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import json

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DOTWA_ALBANY_04,
    build_dotwa_albany_record,
    load_wave_scatter,
    sea_state_cases,
)

ROW = "dotwa-albany-04-2011-2020"


@pytest.fixture(scope="module")
def rows():
    return {r["id"]: r for r in load_wave_scatter()}


@pytest.fixture(scope="module")
def row(rows):
    return rows[ROW]


def _pairs():
    with open(DOTWA_ALBANY_04, encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]


def test_record_length_and_gaps(row):
    record = row["record"]
    assert record["start_utc"] == "2011-01-01T00:00:00Z"
    assert record["end_utc"] == "2020-12-31T23:00:00Z"
    assert record["record_hours"] == 3653 * 24
    assert record["valid_hours"] == 79770
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]
    # Longest run without a good sample in the held extract: 642 h from 2017-07-28T07Z.
    assert record["longest_gap_hours"] == 642


def test_counts_match_independent_histogram(row):
    rows, pairs = _pairs()
    assert len(rows) == row["record"]["record_hours"]
    hs, tp = np.array(pairs).T
    assert tp.min() > 0.0  # zero periods are skipped by the extract rule
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert expected.sum() == len(pairs)  # nothing falls outside the edges
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    # Station metadata from the files' global attributes (DoT WA, AODN):
    # geospatial_lat_min -35.198043, geospatial_lon_min 117.721955, water_depth 60.0.
    assert row["station"] == {"publisher_id": "ALBANY-04", "latitude_deg": -35.198,
                              "longitude_deg": 117.722, "water_depth_m": 60.0}
    assert row["period_basis"] == "peak_spectral_period_wppe"
    # The record holds WPPE 25.0 s (2015) and 28.57 s (2011, 2020): wide Tp edges.
    assert row["tp_edges_s"][0] == 1.0 and row["tp_edges_s"][-1] == 30.0
    assert row["wave_direction"] is None
    assert row["citation"]["reuse_terms"].startswith("Creative Commons Attribution 4.0")
    assert row["citation"]["page"].count("sha256") == 1
    assert row["citation"]["page"].count(" 20") >= 11  # eleven yearly files listed


def test_uncounted_years_name_the_instrument(row):
    # Source attribute ``instrument``: files 2005-07-26 to 2008-09-02 name Datawell
    # Waverider FL; from 2008-09-03 the files name Directional Waverider MK III.
    reason = row["not_established"][0]
    assert "Waverider FL" in reason and "2008-09-02" in reason
    assert "MK III" in reason and "calendar window" in reason


def test_largest_hourly_hs_is_not_a_design_value(row):
    text = " ".join(row["not_established"])
    assert "9.07 m" in text and "2020-05-06" in text


def test_data_json_rebuilds_from_held_record(rows):
    built = json.loads(json.dumps(build_dotwa_albany_record()))
    stored = {k: v for k, v in rows[built["id"]].items() if k != "citation"}
    assert built == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)
    assert {case["environment"]["water_depth_m"] for case in cases} == {60.0}

"""Eight-year wave scatter, NDBC 44017 (Montauk Point), 2015-2022, and its region (#7312).

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2015-01-01T00 to
  2022-12-31T23 UTC, 70,128 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 6.95 m at
  2017-03-14T19 UTC (DPD 10.00 s), is the WVHT of the 44017h2017 stdmet line
  ``2017 03 14 18 50`` nearest that hour (10 min before it);
- archived-run: data.json equals a rebuild from the held file;
- region link: ``us_east_montauk_44017`` references the row, and the
  station-page position lies within 0.05 deg of the ISD wind position.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    load_regional_metocean,
    operational_cases,
)
from digitalmodel.data_systems.wave_scatter import (
    build_ndbc_44017_2015_2022_record,
    load_wave_scatter,
    sea_state_cases,
)

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44017-2015-2022"
REGION = "us_east_montauk_44017"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44017_2015_2022_hourly.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows():
    with open(SERIES, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_spans_eight_years(row):
    record = row["record"]
    assert record["start_utc"] == "2015-01-01T00:00:00Z"
    assert record["end_utc"] == "2022-12-31T23:00:00Z"
    assert record["record_hours"] == 70128
    assert record["valid_hours"] == 58120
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
    assert peak == {"time_utc": "2017-03-14T19:00:00Z", "hs_m": "6.95", "tp_s": "10"}


def test_station_and_basis(row):
    # NDBC station page 44017, read 26 Dec 2026: 40.693 N 72.049 W, water depth 48 m.
    assert row["station"] == {"publisher_id": "44017", "latitude_deg": 40.693,
                              "longitude_deg": -72.049, "water_depth_m": 48.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # DPD reaches 21.05 s, so the Tp edges run to 23 s.
    assert row["hs_edges_m"][-1] == 12.0
    assert row["tp_edges_s"][-1] == 23.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44017_2015_2022_record())) == stored


def test_direction_table_counts_the_same_hours(row):
    # MWD of the same chosen records: 57,807 hours with a direction, 313 without.
    direction = row["wave_direction"]
    assert sum(map(sum, direction["counts"])) == direction["valid_hours"] == 57807
    assert direction["valid_hours"] + direction["missing_direction_hours"] == 58120


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)


def test_region_references_the_44017_scatter(row):
    catalogue = load_regional_metocean()
    region = catalogue.regions[REGION]
    assert region["scatter_diagrams"] == [{"database": "wave_scatter", "record_id": ROW}]
    station = row["station"]
    assert abs(region["bounds"]["north_of_lat_deg"] - station["latitude_deg"]) < 0.05
    assert abs(region["bounds"]["west_lon_deg"] - station["longitude_deg"]) < 0.05
    assert region["applicability"]["wave_min_water_depth_m"] == station["water_depth_m"]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    cases = operational_cases(REGION, catalogue=catalogue)
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == 58120
    for case in cases:
        assert case["environment"]["water_depth_m"] == 48.0
        assert case["load_case"]["region"] == REGION
        assert case["environment"]["wind"]["height_status"].startswith(NOT_ESTABLISHED)
    assert region["not_established"].startswith("current profiles, extremes by return period")


@pytest.mark.parametrize("argument", ["path", "direction_path"])
@pytest.mark.parametrize("value", [True, False, 0, -1, 10**100, None, float("nan"), ""])
def test_builder_refuses_invalid_paths_before_opening_files(monkeypatch, argument, value):
    # In particular, open(0) would consume and close standard input.
    with monkeypatch.context() as patch:
        patch.setattr("builtins.open", lambda *a, **kw: pytest.fail("unexpected file access"))
        with pytest.raises(ValueError, match=argument):
            build_ndbc_44017_2015_2022_record(**{argument: value})


def _build_sample(tmp_path, first, last, *, start="2015-01-01T00:00:00Z"):
    # Synthetic extracts with a gap between the two endpoint hours.
    end = "2022-12-31T23:00:00Z"
    waves = tmp_path / "waves.csv"
    directions = tmp_path / "directions.csv"
    waves.write_text(f"time_utc,hs_m,tp_s\n{start},{first}\n{end},{last}\n", encoding="utf-8")
    directions.write_text(f"time_utc,mwd_deg\n{start},\n{end},\n", encoding="utf-8")
    return build_ndbc_44017_2015_2022_record(waves, directions)


@pytest.mark.parametrize("partial", ["NaN,", ",10", "1,"])
def test_builder_refuses_unpaired_values(tmp_path, partial):
    with pytest.raises(ValueError, match="Hs and Tp"):
        _build_sample(tmp_path, partial, "1,5")


def test_builder_refuses_all_gaps(tmp_path):
    with pytest.raises(ValueError, match="valid"):
        _build_sample(tmp_path, ",", ",")


@pytest.mark.parametrize("start", ["2014-12-31T23:00:00Z", "2015-01-01T01:00:00Z"])
def test_builder_refuses_wrong_period(tmp_path, start):
    with pytest.raises(ValueError, match="2015-2022"):
        _build_sample(tmp_path, "1,5", "1,5", start=start)


def test_annual_counts_and_peak_follow_the_extract(tmp_path):
    sample = _build_sample(tmp_path, "0,2", "1.25,5")
    notes = " ".join(sample["not_established"])
    assert "2015, 2016, 2021 and 2022 hold 1, 0, 0 and 1" in notes
    assert "1.25 m on 2022-12-31" in notes
    assert sample["counts"][0][0] == 1

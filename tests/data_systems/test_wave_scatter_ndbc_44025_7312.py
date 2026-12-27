"""Eight-year wave scatter, NDBC 44025 (Long Island), 2015-2022, and its region (#7312).

Buoy 44025 lies 30 NM south of Islip, NY, in the New York Bight, a lease-area
buoy other than 44008 and 44017.

Comparators:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2015-01-01T00 to
  2022-12-31T23 UTC, 70,128 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- spot value: the largest hourly Hs of the extract, 7.08 m at
  2020-12-17T06 UTC (DPD 10.00 s, MWD 101 degT), is the WVHT of the
  44025h2020 stdmet line ``2020 12 17 05 40`` nearest that hour (20 min
  before it; the next wave record, 06 40, is 40 min after);
- archived-run: data.json equals a rebuild from the held file;
- region link: ``us_east_ny_bight_44025`` references the row at the
  station-page position (40.258 N 73.175 W, 40.2 m water depth, read
  26 Dec 2026).
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    extreme_values,
    load_regional_metocean,
    operational_cases,
)
from digitalmodel.data_systems.wave_scatter import (
    build_ndbc_44025_2015_2022_record,
    load_wave_scatter,
    sea_state_cases,
)
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44025-2015-2022"
REGION = "us_east_ny_bight_44025"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44025_2015_2022_hourly.csv"
MWD = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44025_2015_2022_hourly_mwd.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows(path=SERIES):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_length_spans_eight_years(row):
    record = row["record"]
    assert record["start_utc"] == "2015-01-01T00:00:00Z"
    assert record["end_utc"] == "2022-12-31T23:00:00Z"
    assert record["record_hours"] == 70128
    assert record["valid_hours"] == 68460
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
    assert peak == {"time_utc": "2020-12-17T06:00:00Z", "hs_m": "7.08", "tp_s": "10"}
    direction = {r["time_utc"]: r["mwd_deg"] for r in _rows(MWD)}
    assert direction["2020-12-17T06:00:00Z"] == "101"


def test_station_and_basis(row):
    # NDBC station page 44025, read 26 Dec 2026: 40.258 N 73.175 W, water depth 40.2 m.
    assert row["station"] == {"publisher_id": "44025", "latitude_deg": 40.258,
                              "longitude_deg": -73.175, "water_depth_m": 40.2}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # DPD reaches 17.39 s, inside the 2 to 18 s edges.
    assert row["hs_edges_m"][-1] == 12.0
    assert row["tp_edges_s"] == [float(i) for i in range(2, 19)]
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44025_2015_2022_record())) == stored


def test_direction_table_counts_the_same_hours(row):
    direction = row["wave_direction"]
    with_direction = sum(1 for r in _rows(MWD) if r["mwd_deg"])
    assert sum(map(sum, direction["counts"])) == direction["valid_hours"] == with_direction
    assert direction["valid_hours"] + direction["missing_direction_hours"] == 68460


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)


def test_region_references_the_44025_scatter(row):
    catalogue = load_regional_metocean()
    region = catalogue.regions[REGION]
    assert region["scatter_diagrams"] == [{"database": "wave_scatter", "record_id": ROW}]
    station = row["station"]
    assert region["bounds"] == {
        "west_lon_deg": station["longitude_deg"], "east_lon_deg": station["longitude_deg"],
        "north_of_lat_deg": station["latitude_deg"], "south_of_lat_deg": station["latitude_deg"],
    }
    assert region["applicability"]["wave_min_water_depth_m"] == station["water_depth_m"]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    # The wind resource was added later from the WSPD column of the same files (#7312).
    assert region["current_profiles"] == [] and region["wind_resource"]["record_hours"] == 66155
    source = catalogue.sources[region["citation_id"]]
    assert source["publisher"] == "NOAA National Data Buoy Center"
    assert "44025h2015" in source["edition_or_date"] and "44025h2022" in source["edition_or_date"]
    cases = operational_cases(REGION, catalogue=catalogue)
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == 68460
    for case in cases:
        assert case["environment"]["water_depth_m"] == 40.2
        assert case["load_case"]["region"] == REGION
        assert case["environment"]["wind"]["mean_m_s"] == 6.655
        assert case["environment"]["wind"]["associated_with_sea_state"].startswith(NOT_ESTABLISHED)
        validate_case_spec(case)
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, REGION, 100)
    assert region["not_established"].startswith("extremes by return period")


@pytest.mark.parametrize("argument", ["path", "direction_path"])
@pytest.mark.parametrize("value", [True, False, 0, -1, 10**100, None, float("nan"), ""])
def test_builder_refuses_invalid_paths_before_opening_files(monkeypatch, argument, value):
    # In particular, open(0) would consume and close standard input.
    with monkeypatch.context() as patch:
        patch.setattr("builtins.open", lambda *a, **kw: pytest.fail("unexpected file access"))
        with pytest.raises(ValueError, match=argument):
            build_ndbc_44025_2015_2022_record(**{argument: value})


def _build_sample(tmp_path, first, last, *, start="2015-01-01T00:00:00Z"):
    # Synthetic extracts with a gap between the two endpoint hours.
    end = "2022-12-31T23:00:00Z"
    waves = tmp_path / "waves.csv"
    directions = tmp_path / "directions.csv"
    waves.write_text(f"time_utc,hs_m,tp_s\n{start},{first}\n{end},{last}\n", encoding="utf-8")
    directions.write_text(f"time_utc,mwd_deg\n{start},\n{end},\n", encoding="utf-8")
    return build_ndbc_44025_2015_2022_record(waves, directions)


@pytest.mark.parametrize("partial", ["NaN,", ",10", "1,"])
def test_builder_refuses_unpaired_values(tmp_path, partial):
    with pytest.raises(ValueError, match="Hs and Tp"):
        _build_sample(tmp_path, partial, "1,5")


def test_builder_refuses_another_record_span(tmp_path):
    with pytest.raises(ValueError, match="2015-2022"):
        _build_sample(tmp_path, "1,5", "1,5", start="2016-01-01T00:00:00Z")

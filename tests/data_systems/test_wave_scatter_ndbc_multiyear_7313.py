"""Five-year wave scatter, NDBC 44008 (Nantucket), 2019-2023 (#7313).

Comparators:
- extraction rule: the stdmet-to-hourly rule of
  scripts/data/ndbc_stdmet_wave_hourly.py, applied to the 2023 hours of the
  five-year extract, equals the held 2023 extract
  (src/digitalmodel/wind_energy/data/ndbc_44008_2023_hourly.csv.gz) hour by hour;
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the record length (2019-01-01T00 to
  2023-12-31T23 UTC, 43,824 h);
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module;
- archived-run: data.json equals a rebuild from the held file.
"""

from __future__ import annotations

import csv
import gzip
import importlib.util
import json
from datetime import datetime, timezone
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    NDBC_44008_2023,
    load_wave_scatter,
    sea_state_cases,
)

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44008-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_2019_2023_hourly.csv"


def _script():
    path = ROOT / "scripts" / "data" / "ndbc_stdmet_wave_hourly.py"
    spec = importlib.util.spec_from_file_location("ndbc_stdmet_wave_hourly", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _rows():
    with open(SERIES, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_extraction_rule_nearest_record_within_30_minutes():
    script = _script()
    lines = [
        "#YY  MM DD hh mm WDIR WSPD GST  WVHT   DPD   APD MWD   PRES  ATMP  WTMP  DEWP  VIS  TIDE\n",
        "2023 01 08 06 10 314 10.8 12.8  1.84  5.88  4.88 273 1018.3 999.0   9.9 999.0 99.0 99.00\n",
        "2023 01 08 06 40 319 10.5 12.8  1.71  5.88  4.72 282 1018.7 999.0   9.8 999.0 99.0 99.00\n",
        "2023 01 08 07 00 323 11.1 13.7 99.00 99.00 99.00 999 1018.9 999.0   9.7 999.0 99.0 99.00\n",
        "2023 01 08 07 40 322 10.6 12.9  1.79  6.25  4.70 273 1019.3 999.0   9.5 999.0 99.0 99.00\n",
        "2023 01 08 08 10 325 11.7 14.6  1.91  5.88  4.89 300 1019.6 999.0   9.5 999.0 99.0 99.00\n",
    ]
    table = script.hourly(script.read_records(lines))
    hour = lambda h: datetime(2023, 1, 8, h, tzinfo=timezone.utc)  # noqa: E731
    # 06:00 takes 06:10; 07:00 takes 06:40 (20 min) over 07:40 (40 min); 08:00 takes 08:10.
    assert table[hour(6)] == (1.84, 5.88)
    assert table[hour(7)] == (1.71, 5.88)
    assert table[hour(8)] == (1.91, 5.88)


def test_2023_hours_equal_the_held_2023_extract():
    with gzip.open(NDBC_44008_2023, "rt", encoding="utf-8", newline="") as handle:
        held = {r["time_utc"]: (r["wvht_m"], r["dpd_s"]) for r in csv.DictReader(handle)}
    five = {r["time_utc"]: (r["hs_m"], r["tp_s"]) for r in _rows() if r["time_utc"].startswith("2023")}
    assert len(held) == len(five) == 8760
    for key, (hs, tp) in held.items():
        got = five[key]
        if hs:
            assert (float(got[0]), float(got[1])) == (float(hs), float(tp)), key
        else:
            assert got == ("", ""), key


def test_record_length_spans_five_years(row):
    record = row["record"]
    assert record["start_utc"] == "2019-01-01T00:00:00Z"
    assert record["end_utc"] == "2023-12-31T23:00:00Z"
    assert record["record_hours"] == 43824
    assert record["valid_hours"] == 40104
    assert record["valid_hours"] + record["missing_hours"] == record["record_hours"]
    assert sum(map(sum, row["counts"])) == record["valid_hours"]


def test_counts_match_independent_histogram(row):
    rows = _rows()
    assert len(rows) == row["record"]["record_hours"]
    pairs = [(float(r["hs_m"]), float(r["tp_s"])) for r in rows if r["hs_m"] and r["tp_s"]]
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[row["hs_edges_m"], row["tp_edges_s"]])
    assert np.array_equal(expected.astype(int), np.array(row["counts"]))


def test_station_and_basis(row):
    assert row["station"] == {"publisher_id": "44008", "latitude_deg": 40.5,
                              "longitude_deg": -69.25, "water_depth_m": 73.0}
    assert row["period_basis"] == "dominant_wave_period_dpd"
    # The record holds DPD up to 19.05 s, above the 18 s edge of the one-year row.
    assert row["tp_edges_s"][-1] == 23.0
    assert row["citation"]["reuse_terms"].startswith("United States Government work")


def test_data_json_rebuilds_from_held_record(row):
    from digitalmodel.data_systems.wave_scatter import build_ndbc_44008_multiyear_record

    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44008_multiyear_record())) == stored


def test_sea_state_cases_sum_to_one(row):
    cases = sea_state_cases(ROW)
    total = sum(case["environment"]["occurrence"]["probability"] for case in cases)
    assert total == pytest.approx(1.0, abs=1e-9)

"""Wave direction (MWD) distribution, NDBC 42002 (West Gulf), 2019-2023 (#7313).

Comparators:
- consistency with the held Hs/Tp extract: the MWD extract has the same hours,
  and an hour holds MWD only when it holds Hs and Tp (MWD comes from the same
  stdmet record as the Hs and Tp of that hour);
- conservation: the Hs-by-sector table total equals the hours with Hs, Tp and
  MWD, and those plus the hours without MWD equal the valid Hs/Tp hours;
- independent implementation: numpy.histogram2d over the held CSV files read
  with the standard csv module, with the sector shift done by modular
  arithmetic;
- spot value: the stdmet line ``2023 01 01 00 10`` of 42002h2023 holds
  WVHT 1.25, DPD 7.14 and MWD 97; it is the record nearest 2023-01-01T00 UTC
  within 30 minutes that holds WVHT and DPD.
"""

from __future__ import annotations

import csv
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    build_ndbc_42002_multiyear_record,
    load_wave_scatter,
)

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-42002-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series"
HS_TP = SERIES / "ndbc_42002_2019_2023_hourly.csv"
MWD = SERIES / "ndbc_42002_2019_2023_hourly_mwd.csv"


def _read(path):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def test_mwd_extract_matches_the_held_hours():
    hs_tp, mwd = _read(HS_TP), _read(MWD)
    assert [r["time_utc"] for r in mwd] == [r["time_utc"] for r in hs_tp]
    for a, b in zip(hs_tp, mwd):
        if b["mwd_deg"]:
            assert a["hs_m"] and a["tp_s"], a["time_utc"]
            assert 0.0 <= float(b["mwd_deg"]) <= 360.0


def test_spot_hour_holds_the_stdmet_mwd():
    hs_tp = {r["time_utc"]: r for r in _read(HS_TP)}
    mwd = {r["time_utc"]: r for r in _read(MWD)}
    hour = "2023-01-01T00:00:00Z"
    assert (float(hs_tp[hour]["hs_m"]), float(hs_tp[hour]["tp_s"])) == (1.25, 7.14)
    assert float(mwd[hour]["mwd_deg"]) == 97.0


def test_direction_table_is_conserved(row):
    direction = row["wave_direction"]
    assert direction is not None
    assert direction["basis"] == "mean_wave_direction_mwd_from_true_north"
    assert direction["sector_width_deg"] == 30.0
    assert direction["sector_centres_deg"] == [30.0 * k for k in range(12)]
    assert direction["hs_edges_m"] == row["hs_edges_m"]
    assert sum(map(sum, direction["counts"])) == direction["valid_hours"]
    assert direction["valid_hours"] + direction["missing_direction_hours"] == (
        row["record"]["valid_hours"]
    )
    # Every one of the 42,789 hours with Hs and Tp also holds MWD.
    assert direction["valid_hours"] == 42789
    assert direction["missing_direction_hours"] == 0


def test_direction_counts_match_independent_histogram(row):
    direction = row["wave_direction"]
    hs, deg = [], []
    for a, b in zip(_read(HS_TP), _read(MWD)):
        if b["mwd_deg"]:
            hs.append(float(a["hs_m"]))
            deg.append(float(b["mwd_deg"]))
    shifted = (np.array(deg) + 15.0) % 360.0
    expected, _, _ = np.histogram2d(np.array(hs), shifted,
                                    bins=[direction["hs_edges_m"], np.arange(0.0, 361.0, 30.0)])
    assert np.array_equal(expected.astype(int), np.array(direction["counts"]))


def test_held_row_equals_the_rebuilt_row(row):
    held = {k: v for k, v in row.items() if k != "citation"}
    assert build_ndbc_42002_multiyear_record() == held
    assert not any("wave direction distribution" in item for item in row["not_established"])


def test_sector_totals_are_pinned(row):
    # Hours per sector from N clockwise, counted from the held extracts at build time.
    totals = [sum(line[k] for line in row["wave_direction"]["counts"]) for k in range(12)]
    assert totals == [2496, 2911, 4898, 7958, 10650, 9322, 2171, 426, 174, 106, 375, 1302]

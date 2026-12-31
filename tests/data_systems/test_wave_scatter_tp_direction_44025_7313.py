"""Tp-by-direction table (DPD by MWD sector) of the NDBC 44025 2015-2022 row (#7313).

NDBC defines MWD as the direction from which the waves at the dominant period
(DPD) come (NDBC, Measurement Descriptions and Units,
https://www.ndbc.noaa.gov/faq/measdes.shtml), so DPD and MWD of one record form
a pair; the table needs no spectral directional data.

Comparators:
- conservation: the table total equals the Hs-by-direction table's valid
  hours (68,460 hours, all with MWD), and its per-sector totals equal the
  Hs-by-direction table's per-sector totals;
- independent implementation: numpy.histogram2d over the held DPD and MWD
  columns read with the standard csv module, with sector 0 wrapped around
  north;
- spot value: the longest DPD of the record, 17.39 s, lies in the 17-18 s bin;
- archived-run: data.json equals a rebuild from the held files.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    CatalogueValidationError,
    build_ndbc_44025_2015_2022_record,
    count_tp_direction_table,
    load_wave_scatter,
    _check_row,
)

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44025-2015-2022"
SERIES = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44025_2015_2022_hourly.csv"
MWD = ROOT / "data" / "wave_scatter" / "series" / "ndbc_44025_2015_2022_hourly_mwd.csv"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


def _pairs():
    with open(SERIES, encoding="utf-8", newline="") as handle:
        waves = list(csv.DictReader(handle))
    with open(MWD, encoding="utf-8", newline="") as handle:
        directions = list(csv.DictReader(handle))
    assert [w["time_utc"] for w in waves] == [d["time_utc"] for d in directions]
    return [(float(w["tp_s"]), float(d["mwd_deg"])) for w, d in zip(waves, directions)
            if w["tp_s"] and d["mwd_deg"]]


def test_table_conserves_the_direction_hours(row):
    table = row["wave_direction_tp"]
    hs_table = row["wave_direction"]
    assert table["valid_hours"] == hs_table["valid_hours"] == 68_460
    assert table["missing_direction_hours"] == hs_table["missing_direction_hours"] == 0
    assert sum(map(sum, table["counts"])) == table["valid_hours"]
    assert [sum(col) for col in zip(*table["counts"])] == [
        sum(col) for col in zip(*hs_table["counts"])]
    assert table["tp_edges_s"] == row["tp_edges_s"]
    assert table["sector_centres_deg"] == hs_table["sector_centres_deg"]


def test_counts_match_independent_histogram(row):
    table = row["wave_direction_tp"]
    tp, deg = np.array(_pairs()).T
    shifted = (deg + 15.0) % 360.0
    expected, _, _ = np.histogram2d(tp, shifted, bins=[table["tp_edges_s"], np.arange(0, 361, 30)])
    assert np.array_equal(expected.astype(int), np.array(table["counts"]))


def test_longest_period_lands_in_the_last_bin(row):
    table = row["wave_direction_tp"]
    assert max(tp for tp, _ in _pairs()) == 17.39
    assert sum(table["counts"][-1]) >= 1
    assert table["tp_edges_s"][-2:] == [17.0, 18.0]


def test_data_json_rebuilds_with_the_table(row):
    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(build_ndbc_44025_2015_2022_record())) == stored
    assert not any("Tp-by-direction" in item for item in row["not_established"])


def test_count_refuses_unpaired_or_out_of_range_values():
    with pytest.raises(ValueError, match="paired"):
        count_tp_direction_table([8.0], [], [2.0, 18.0])
    with pytest.raises(ValueError, match="outside the bin edges"):
        count_tp_direction_table([19.0], [90.0], [2.0, 18.0])
    with pytest.raises(ValueError, match="outside 0 to 360"):
        count_tp_direction_table([8.0], [361.0], [2.0, 18.0])
    # 350 degrees falls in the sector centred on north.
    assert count_tp_direction_table([8.0], [350.0], [2.0, 18.0])[0][0] == 1


def test_loader_refuses_a_table_whose_total_differs(row):
    bad = json.loads(json.dumps({k: v for k, v in row.items() if k != "citation"}))
    bad["wave_direction_tp"]["counts"][5][0] += 1
    with pytest.raises(CatalogueValidationError, match="Tp-by-direction"):
        _check_row(bad)


NDBC_MWD_ROWS = ["ndbc-44008-2023", "ndbc-44008-2019-2023", "ndbc-42002-2019-2023", "ndbc-44008-2015-2018",
                 "ndbc-44008-2008-2013", "ndbc-42001-2019-2023", "ndbc-42040-2019-2023",
                 "ndbc-44017-2015-2022", ROW]


def test_every_ndbc_row_with_mwd_holds_a_tp_direction_table():
    rows = {r["id"]: r for r in load_wave_scatter()}
    with_tp = sorted(rid for rid, r in rows.items() if r.get("wave_direction_tp"))
    assert with_tp == sorted(NDBC_MWD_ROWS)
    for rid in NDBC_MWD_ROWS:
        row = rows[rid]
        table, hs_table = row["wave_direction_tp"], row["wave_direction"]
        assert table["tp_edges_s"] == row["tp_edges_s"], rid
        assert sum(map(sum, table["counts"])) == table["valid_hours"] == hs_table["valid_hours"], rid
        assert [sum(c) for c in zip(*table["counts"])] == [sum(c) for c in zip(*hs_table["counts"])], rid
        # Per Tp bin, the table totals equal the Hs-Tp scatter's column totals
        # when every valid hour holds MWD.
        if hs_table["missing_direction_hours"] == 0:
            assert [sum(line) for line in table["counts"]] == [
                sum(c) for c in zip(*row["counts"])], rid
        assert not any("Tp-by-direction" in item for item in row["not_established"]), rid


@pytest.mark.parametrize("axis", ["sector", "period"])
def test_loader_refuses_redistribution_with_same_total(row, axis):
    bad = json.loads(json.dumps(row))
    counts = bad["wave_direction_tp"]["counts"]
    if axis == "sector":
        for line in counts:
            line[3], line[4] = line[4], line[3]
    else:
        counts[5], counts[6] = counts[6], counts[5]
    with pytest.raises(CatalogueValidationError, match="Tp-by-direction"):
        _check_row(bad)


@pytest.mark.parametrize("field,value", [
    ("tp_edges_s", 17), ("sector_centres_deg", 320),
    ("sector_width_deg", 25), ("missing_direction_hours", 3397),
])
def test_loader_refuses_inconsistent_direction_bins_and_gaps(row, field, value):
    bad = json.loads(json.dumps(row))
    table = bad["wave_direction_tp"]
    if isinstance(table[field], list):
        table[field][-1] = value
    else:
        table[field] = value
    with pytest.raises(CatalogueValidationError, match="Tp-by-direction"):
        _check_row(bad)


def test_partial_direction_coverage_cannot_overfill_a_period(row):
    partial = json.loads(json.dumps(row))
    # One missing northward observation in the 7–8 s bin.
    for key in ("wave_direction", "wave_direction_tp"):
        table = partial[key]
        table["valid_hours"] -= 1
        table["missing_direction_hours"] += 1
    next(line for line in partial["wave_direction"]["counts"] if line[0])[0] -= 1
    counts = partial["wave_direction_tp"]["counts"]
    counts[5][0] -= 1
    _check_row(partial)
    counts[5][0] -= 1
    counts[6][0] += 1
    with pytest.raises(CatalogueValidationError, match="Tp-by-direction"):
        _check_row(partial)

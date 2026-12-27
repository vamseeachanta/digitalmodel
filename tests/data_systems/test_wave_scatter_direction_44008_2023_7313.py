# ABOUTME: NDBC 44008 2023 row: Hs and Tp by MWD sector from the held 44008h2023 MWD extract (#7313).
# ABOUTME: Sector totals counted independently from the CSV; the extract matches the 2019-2023 one.
"""Direction tables of the single-year ``ndbc-44008-2023`` row (#7313).

The MWD extract ``data/wave_scatter/series/ndbc_44008_2023_hourly_mwd.csv``
was built by ``scripts/data/ndbc_stdmet_wave_hourly.py --mwd`` from NDBC
44008h2023 (fetched 27 Dec 2026); the same script without ``--mwd`` gives
the held Hs/Tp extract hour by hour.
"""

from __future__ import annotations

import csv
from pathlib import Path

from digitalmodel.data_systems.wave_scatter import (
    NDBC_44008_2023_MWD,
    build_record,
    load_wave_scatter,
)

ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "wave_scatter" / "series"
ROW = "ndbc-44008-2023"


def _row():
    return next(r for r in load_wave_scatter() if r["id"] == ROW)


def test_mwd_extract_is_the_2023_part_of_the_2019_2023_extract():
    with open(NDBC_44008_2023_MWD, encoding="utf-8", newline="") as handle:
        single = list(csv.DictReader(handle))
    with open(SERIES / "ndbc_44008_2019_2023_hourly_mwd.csv", encoding="utf-8", newline="") as handle:
        multi = [r for r in csv.DictReader(handle) if r["time_utc"].startswith("2023-")]
    assert len(single) == 8760
    assert single == multi


def test_row_holds_hs_and_tp_by_direction_for_every_valid_hour():
    row = _row()
    hs_table, tp_table = row["wave_direction"], row["wave_direction_tp"]
    assert hs_table["valid_hours"] == tp_table["valid_hours"] == 8701
    assert hs_table["missing_direction_hours"] == 0
    assert tp_table["tp_edges_s"] == row["tp_edges_s"]
    # Sector totals counted by hand from the extract, sector k centred on 30k deg.
    totals = [sum(c) for c in zip(*hs_table["counts"])]
    assert totals == [242, 551, 646, 1265, 1127, 1218, 1481, 959, 532, 358, 190, 132]
    assert [sum(c) for c in zip(*tp_table["counts"])] == totals
    # Every valid hour holds MWD, so the Tp table's bin totals equal the scatter's.
    assert [sum(line) for line in tp_table["counts"]] == [sum(c) for c in zip(*row["counts"])]
    assert not any("wave direction distribution" in item for item in row["not_established"])


def test_catalogue_row_rebuilds_from_the_held_extracts():
    row = {k: v for k, v in _row().items() if k != "citation"}
    assert build_record() == row

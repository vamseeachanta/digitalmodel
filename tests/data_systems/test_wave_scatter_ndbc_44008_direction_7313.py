"""Wave direction (MWD) distribution, NDBC 44008, 2019-2023 (#7313).

Comparators:
- consistency with the held Hs/Tp extract: the MWD extract has the same hours,
  and an hour holds MWD only when it holds Hs and Tp (MWD comes from the same
  stdmet record as the Hs and Tp of that hour);
- conservation: the Hs-by-sector table total equals the hours with Hs, Tp and
  MWD, and those plus the hours without MWD equal the valid Hs/Tp hours;
- independent implementation: numpy.histogram2d over the held CSV files read
  with the standard csv module, with the sector shift done by modular
  arithmetic;
- spot value: the stdmet line ``2023 01 01 00 10`` of 44008h2023 holds
  WVHT 1.50, DPD 7.14 and MWD 171; it is the record nearest 2023-01-01T00 UTC
  within 30 minutes that holds WVHT and DPD.
"""

from __future__ import annotations

import csv
import importlib.util
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import (
    DIRECTION_SECTOR_WIDTH_DEG,
    count_direction_table,
    load_wave_scatter,
)

ROOT = Path(__file__).resolve().parents[2]
ROW = "ndbc-44008-2019-2023"
SERIES = ROOT / "data" / "wave_scatter" / "series"
HS_TP = SERIES / "ndbc_44008_2019_2023_hourly.csv"
MWD = SERIES / "ndbc_44008_2019_2023_hourly_mwd.csv"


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


def test_direction_table_is_conserved(row):
    direction = row["wave_direction"]
    assert direction["basis"] == "mean_wave_direction_mwd_from_true_north"
    assert direction["sector_width_deg"] == DIRECTION_SECTOR_WIDTH_DEG == 30.0
    assert direction["sector_centres_deg"] == [30.0 * k for k in range(12)]
    assert direction["hs_edges_m"] == row["hs_edges_m"]
    total = sum(map(sum, direction["counts"]))
    assert total == direction["valid_hours"]
    assert direction["valid_hours"] + direction["missing_direction_hours"] == (
        row["record"]["valid_hours"]
    )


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


def test_sector_rule_on_its_edges():
    # Sector 0 is centred on north and holds [345, 360) and [0, 15).
    table = count_direction_table([1.0] * 5, [345.0, 359.0, 0.0, 14.99, 15.0], hs_edges_m=(0.0, 2.0))
    assert table == [[4, 1] + [0] * 10]
    with pytest.raises(ValueError):
        count_direction_table([1.0], [361.0], hs_edges_m=(0.0, 2.0))
    # 360 degrees is north; a width that does not divide 360 is refused.
    assert count_direction_table([1.0], [360.0], hs_edges_m=(0.0, 2.0))[0][0] == 1
    for width in (0.0, -30.0, 25.0, float("nan")):
        with pytest.raises(ValueError):
            count_direction_table([1.0], [10.0], hs_edges_m=(0.0, 2.0), sector_width_deg=width)


def test_script_keeps_mwd_of_the_chosen_record():
    path = ROOT / "scripts" / "data" / "ndbc_stdmet_wave_hourly.py"
    spec = importlib.util.spec_from_file_location("ndbc_stdmet_wave_hourly", path)
    script = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(script)
    lines = [
        "#YY  MM DD hh mm WDIR WSPD GST  WVHT   DPD   APD MWD   PRES  ATMP  WTMP  DEWP  VIS  TIDE",
        "2023 01 01 00 00 159  6.9  8.0 99.00 99.00 99.00 999 1012.8 999.0   8.6 999.0 99.0 99.00",
        "2023 01 01 00 10 157  6.8  8.0  1.50  7.14  5.48 171 1012.5 999.0   8.5 999.0 99.0 99.00",
        "2023 01 01 00 40 157  6.8  8.0  1.60  7.14  5.48 999 1012.5 999.0   8.5 999.0 99.0 99.00",
    ]
    table = script.hourly(script.read_records(lines, with_mwd=True))
    hours = sorted(table)
    assert table[hours[0]] == (1.5, 7.14, 171.0)
    assert table[hours[1]] == (1.6, 7.14, None)
    # Without MWD the rule and its result are unchanged.
    assert script.hourly(script.read_records(lines))[hours[0]] == (1.5, 7.14)

"""Two-digit years in NDBC stdmet files before 1999 (#7313).

The files 44008h1982 to 44008h1998 have a ``YY`` header line (no ``#``) and a
two-digit year in the first column, as read from
https://www.ndbc.noaa.gov/data/historical/stdmet/44008h1982.txt.gz and
44008h1998.txt.gz on 26 Dec 2026; 44008h1999 has a ``YYYY`` header and
four-digit years. The reader must give the year 19YY, not the year YY.

Comparators: lines copied from 44008h1982 and 44008h1998, read back as
written, with the time built from the line by hand.
"""

from __future__ import annotations

import importlib.util
from datetime import datetime, timezone
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]


def _script():
    path = ROOT / "scripts" / "data" / "ndbc_stdmet_wave_hourly.py"
    spec = importlib.util.spec_from_file_location("ndbc_stdmet_wave_hourly", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


HEADER = "YY MM DD hh WD   WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS"
LINES = {
    "44008h1982 first line": (
        "82 08 18 19 325 05.1 06.3 01.00 07.10 06.00 999 1015.1  17.3  19.5 999.0 99.0",
        (datetime(1982, 8, 18, 19, 0, tzinfo=timezone.utc), 1.0, 7.1, None),
    ),
    "44008h1998 second line": (
        "98 01 01 01 282 11.3 14.2  3.93 10.00  7.54 999 1013.4    .2 999.0 999.0 99.0",
        (datetime(1998, 1, 1, 1, 0, tzinfo=timezone.utc), 3.93, 10.0, None),
    ),
}


@pytest.mark.parametrize("label", sorted(LINES))
def test_two_digit_year_is_19yy(label):
    line, expected = LINES[label]
    assert _script().read_records([HEADER, line], with_mwd=True) == [expected]


def test_four_digit_year_is_unchanged():
    lines = [
        "YYYY MM DD hh  WD  WSPD GST  WVHT  DPD   APD  MWD  BAR    ATMP  WTMP  DEWP  VIS  TIDE",
        "1999 09 17 05 999 99.0 99.0 11.46 14.29 10.00 999 9999.0 999.0 999.0 999.0 99.0 99.00",
    ]
    (t, hs, tp), = _script().read_records(lines)
    assert t == datetime(1999, 9, 17, 5, 0, tzinfo=timezone.utc)
    assert (hs, tp) == (11.46, 14.29)


def test_three_digit_year_is_refused():
    with pytest.raises(ValueError, match="year"):
        _script().read_records([HEADER, "982 08 18 19 325 05.1 06.3 01.00 07.10 06.00 999 1015.1"])


@pytest.mark.parametrize("missing", ["NaN", "-inf"])
def test_nonfinite_measurements_do_not_count_as_valid_hours(tmp_path, missing):
    script = _script()
    records = script.read_records([
        "YYYY MM DD hh mm WD WSPD GST WVHT DPD APD MWD",
        f"2005 01 01 01 00 179 6.3 7 {missing} 5 4.72 150",
        f"2005 01 01 02 00 179 6.3 7 1.59 {missing} 4.72 150",
        f"2005 01 01 03 00 179 6.3 7 1.59 5 4.72 {missing}",
    ], with_mwd=True)
    start = datetime(2005, 1, 1, 1, tzinfo=timezone.utc)
    end = start.replace(hour=3)
    assert records == [(end, 1.59, 5, None)]
    path = tmp_path / "waves.csv"
    assert script.write_csv(path, script.hourly(records), start, end) == 1
    assert script.write_csv(path, script.hourly(records), start, end, with_mwd=True) == 0

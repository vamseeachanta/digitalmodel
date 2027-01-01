# ABOUTME: Build the hourly Hs/Tp extract of an NDBC buoy from its yearly historical stdmet files (#7313).
# ABOUTME: Standard library only; writes time_utc,hs_m,tp_s (or time_utc,mwd_deg) as plain CSV with empty gaps.
"""Hourly Hs and Tp extract of an NDBC buoy from historical standard meteorological files.

The yearly files are public, for example::

    https://www.ndbc.noaa.gov/data/historical/stdmet/44008h2023.txt.gz

Columns ``WVHT`` (significant wave height, m) and ``DPD`` (dominant wave
period, s) are used, at the positions named by each file's header line
(``YY ...`` with two-digit years before 1999, read as 19YY; ``YYYY ...``
before 2007, without a minute column before 2005; ``#YY ...`` from 2007); ``99.00`` marks a missing value (NDBC, Measurement
Descriptions and Units, https://www.ndbc.noaa.gov/faq/measdes.shtml). A record
is used only when both are present and DPD is positive. For each UTC hour the used record nearest
the top of the hour within 30 minutes is kept; on a tie the earlier record is
kept. This rule reproduces every hour of the held 2023 extract
``src/digitalmodel/wind_energy/data/ndbc_44008_2023_hourly.csv.gz``
(tested). Hours from ``--start`` to ``--end`` without a record are written with
empty values, so the record keeps its gaps.

With ``--mwd`` the output is ``time_utc,mwd_deg`` instead: the ``MWD`` (mean
wave direction at DPD, degrees from true north, the direction the waves come
from; ``999`` marks a missing value) of the same chosen record, empty when the
hour has no record or the record has no MWD. The hours and the choice of record
are those of the Hs/Tp extract, so the two files align line by line.

Usage::

    python scripts/data/ndbc_stdmet_wave_hourly.py OUT.csv --start 2019-01-01T00:00:00Z \
        --end 2023-12-31T23:00:00Z 44008h2019.txt.gz [...]
"""

from __future__ import annotations

import argparse
import gzip
import math
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Iterable

FORMAT = "%Y-%m-%dT%H:%M:%SZ"
MISSING = 99.0
WINDOW = timedelta(minutes=30)
_HOUR = timedelta(hours=1)


MISSING_DIRECTION = 999.0


# Column positions of the later layout (``#YY MM DD hh mm WDIR WSPD GST WVHT DPD
# APD MWD ...``), used until a header line is read.
_LATER_LAYOUT = {"minute": 4, "WVHT": 8, "DPD": 9, "MWD": 11}


def _layout(header: list[str]) -> dict[str, int | None]:
    """Column positions named by a stdmet header line.

    Files before 2005 have no minute column (``YYYY MM DD hh WD ...``); the
    minute column is ``mm`` from 2005 and ``mm`` under ``#YY`` from 2007.
    """
    names = [name.lstrip("#") for name in header]
    if "WVHT" not in names or "DPD" not in names:
        raise ValueError(f"stdmet header has no WVHT and DPD columns: {' '.join(header)}")
    return {
        "minute": names.index("mm") if "mm" in names else None,
        "WVHT": names.index("WVHT"),
        "DPD": names.index("DPD"),
        "MWD": names.index("MWD") if "MWD" in names else None,
    }


def _year(field: str) -> int:
    """Calendar year of a stdmet line: ``YYYY``, or ``YY`` meaning 19YY.

    Files before 1999 (for example 44008h1982 to 44008h1998) have a ``YY``
    header and two-digit years (``82 08 18 19 ...``); 44008h1999 and later
    have four-digit years.
    """
    if len(field) == 2:
        return 1900 + int(field)
    if len(field) == 4:
        return int(field)
    raise ValueError(f"stdmet year must have two or four digits, got {field!r}")


def read_records(lines: Iterable[str], with_mwd: bool = False) -> list[tuple]:
    """(time, WVHT, DPD) of each stdmet line with both values present.

    Column positions come from the file's header line (``YYYY ...`` or
    ``#YY ...``); the units line under ``#YY`` is skipped. Without a header
    the later layout is used. A line whose DPD is not positive holds no wave
    period and is not used (44008h2005 line ``2005 08 27 21 00`` gives WVHT,
    DPD and APD as 0.00). With ``with_mwd`` each tuple also holds MWD, or
    ``None`` when it is missing.
    """
    out: list[tuple] = []
    cols: dict[str, int | None] = dict(_LATER_LAYOUT)
    for line in lines:
        f = line.split()
        if not f:
            continue
        if not f[0].isdigit():
            if f[0].lstrip("#") in ("YY", "YYYY"):
                cols = _layout(f)
            continue
        hs, tp = float(f[cols["WVHT"]]), float(f[cols["DPD"]])
        if not (math.isfinite(hs) and math.isfinite(tp) and hs < MISSING and 0 < tp < MISSING):
            continue
        minute = int(f[cols["minute"]]) if cols["minute"] is not None else 0
        t = datetime(_year(f[0]), int(f[1]), int(f[2]), int(f[3]), minute, tzinfo=timezone.utc)
        if with_mwd:
            mwd = float(f[cols["MWD"]]) if cols["MWD"] is not None else MISSING_DIRECTION
            out.append((t, hs, tp, mwd if math.isfinite(mwd) and mwd < MISSING_DIRECTION else None))
        else:
            out.append((t, hs, tp))
    return out


def hourly(records: Iterable[tuple]) -> dict[datetime, tuple]:
    """Nearest record to each top of hour within 30 minutes; the earlier one on a tie.

    The values of the chosen record after its time are returned as a tuple.
    """
    best: dict[datetime, tuple[timedelta, datetime, tuple]] = {}
    for t, *values in records:
        floor = t.replace(minute=0, second=0, microsecond=0)
        for hour in (floor, floor + _HOUR):
            gap = abs(t - hour)
            if gap > WINDOW:
                continue
            cur = best.get(hour)
            if cur is None or (gap, t) < (cur[0], cur[1]):
                best[hour] = (gap, t, tuple(values))
    return {hour: v[2] for hour, v in best.items()}


def write_csv(out: Path, table: dict[datetime, tuple], start: datetime, end: datetime,
              with_mwd: bool = False) -> int:
    lines = ["time_utc,mwd_deg" if with_mwd else "time_utc,hs_m,tp_s"]
    t, valid = start, 0
    while t <= end:
        stamp = t.strftime(FORMAT)
        if with_mwd:
            mwd = table[t][2] if t in table else None
            lines.append(f"{stamp},{mwd:g}" if mwd is not None else f"{stamp},")
            valid += mwd is not None
        elif t in table:
            hs, tp = table[t][:2]
            lines.append(f"{stamp},{hs:g},{tp:g}")
            valid += 1
        else:
            lines.append(f"{stamp},,")
        t += _HOUR
    out.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return valid


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("--start", required=True, help="first hour, UTC, e.g. 2019-01-01T00:00:00Z")
    parser.add_argument("--end", required=True, help="last hour, UTC")
    parser.add_argument("--mwd", action="store_true", help="write time_utc,mwd_deg instead")
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args(argv)
    start = datetime.strptime(args.start, FORMAT).replace(tzinfo=timezone.utc)
    end = datetime.strptime(args.end, FORMAT).replace(tzinfo=timezone.utc)
    records = []
    for path in sorted(args.files):
        opener = gzip.open if path.suffix == ".gz" else open
        with opener(path, "rt", encoding="utf-8") as handle:
            records.extend(read_records(handle, with_mwd=args.mwd))
    valid = write_csv(args.out, hourly(records), start, end, with_mwd=args.mwd)
    what = "MWD" if args.mwd else "Hs and Tp"
    print(f"{args.out}: {valid} hours with {what} from {len(records)} records")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

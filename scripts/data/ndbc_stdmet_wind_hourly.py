# ABOUTME: Build the hourly wind extract of an NDBC buoy from its yearly historical stdmet files (#7312).
# ABOUTME: Standard library only; writes time_utc,wspd_ms,wdir_deg as gzip CSV, one line per hour with a speed.
"""Hourly wind extract of an NDBC buoy from historical standard meteorological files.

The yearly files are public, for example::

    https://www.ndbc.noaa.gov/data/historical/stdmet/44025h2015.txt.gz

Columns ``WSPD`` (wind speed, m/s) and ``WDIR`` (direction the wind comes
from, degrees clockwise from true north) are used at the positions named by
each file's ``#YY`` header line. ``99.0`` marks a missing speed and ``999`` a
missing direction (NDBC, Measurement Descriptions and Units,
https://www.ndbc.noaa.gov/faq/measdes.shtml). A record is used when its speed
is present. For each UTC hour the used record nearest the top of the hour
within 30 minutes is kept, and on a tie the earlier record is kept: the rule of
``ndbc_stdmet_wave_hourly.py``. A calm (0 m/s) keeps no bearing, as in the ISD
hourly series that ``regional_metocean.compute_wind_resource`` reads.

Only hours with a speed are written, so the line count is the number of
record hours. The output columns are those of the ISD hourly wind files
(``time_utc,wspd_ms,wdir_deg``).

Usage::

    python scripts/data/ndbc_stdmet_wind_hourly.py OUT.csv.gz 44025h2015.txt.gz [...]
"""

from __future__ import annotations

import argparse
import gzip
import re
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Iterable

FORMAT = "%Y-%m-%dT%H:%M:%SZ"
MISSING_SPEED = 99.0
MISSING_DIRECTION = 999.0
WINDOW = timedelta(minutes=30)
_HOUR = timedelta(hours=1)


def _layout(header: list[str]) -> dict[str, int]:
    names = [name.lstrip("#") for name in header]
    if names[0] != "YY" or "mm" not in names or "WSPD" not in names or "WDIR" not in names:
        raise ValueError(f"expected a #YY stdmet header with mm, WDIR and WSPD: {' '.join(header)}")
    return {"minute": names.index("mm"), "WDIR": names.index("WDIR"), "WSPD": names.index("WSPD")}


def read_records(lines: Iterable[str]) -> list[tuple[datetime, float, float | None]]:
    """(time, WSPD, WDIR or None) of each stdmet line with a speed present.

    Files from 2007 carry a ``#YY`` header with four-digit years and a minute
    column; a data line before any header is refused.
    """
    out: list[tuple[datetime, float, float | None]] = []
    cols: dict[str, int] | None = None
    for line in lines:
        f = line.split()
        if not f:
            continue
        if not f[0].isdigit():
            if f[0] == "#YY":
                cols = _layout(f)
            continue
        if cols is None:
            raise ValueError("stdmet data line before a #YY header")
        speed = float(f[cols["WSPD"]])
        if speed >= MISSING_SPEED:
            continue
        if speed < 0.0:
            raise ValueError(f"negative WSPD in line {line.strip()!r}")
        direction = float(f[cols["WDIR"]])
        if direction >= MISSING_DIRECTION or speed == 0.0:
            bearing = None
        elif 0.0 <= direction <= 360.0:
            bearing = direction
        else:
            raise ValueError(f"WDIR outside 0 to 360 in line {line.strip()!r}")
        t = datetime(int(f[0]), int(f[1]), int(f[2]), int(f[3]), int(f[cols["minute"]]),
                     tzinfo=timezone.utc)
        out.append((t, speed, bearing))
    return out


def hourly(records: Iterable[tuple]) -> dict[datetime, tuple]:
    """Nearest record to each top of hour within 30 minutes; the earlier one on a tie."""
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


def write_csv_gz(out: Path, table: dict[datetime, tuple], years: set[int]) -> int:
    """Write the hours of the given calendar years in time order; return the line count."""
    lines = ["time_utc,wspd_ms,wdir_deg"]
    for hour in sorted(t for t in table if t.year in years):
        speed, bearing = table[hour]
        lines.append(f"{hour.strftime(FORMAT)},{speed:.1f},"
                     + ("" if bearing is None else f"{bearing:g}"))
    # mtime=0 keeps the gzip bytes identical between rebuilds.
    with gzip.GzipFile(out, "wb", mtime=0) as handle:
        handle.write(("\n".join(lines) + "\n").encode("utf-8"))
    return len(lines) - 1


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args(argv)
    records, years = [], set()
    station = None
    for path in sorted(args.files):
        if args.out.exists() and args.out.samefile(path):
            raise ValueError("output would overwrite an input archive")
        # Station IDs can contain h, for example 4h394h2020.txt.gz.
        match = re.fullmatch(r"([a-zA-Z0-9]+)h(\d{4})\.txt\.gz", path.name)
        if not match:
            raise ValueError(f"expected a station archive like 44025h2015.txt.gz: {path.name}")
        if station is not None and station != match[1]:
            raise ValueError("all input archives must belong to one station")
        station = match[1]
        years.add(int(match[2]))
        with gzip.open(path, "rt", encoding="utf-8") as handle:
            records.extend(read_records(handle))
    table = hourly(records)
    hours = write_csv_gz(args.out, table, years)
    for year in sorted(years):
        year_hours = [v for t, v in table.items() if t.year == year]
        calm = sum(1 for speed, _ in year_hours if speed == 0.0)
        print(f"{year}: {len(year_hours)} hours with WSPD, {calm} calm")
    print(f"{args.out}: {hours} hours from {len(records)} records")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

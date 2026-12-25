# ABOUTME: Build the hourly Hs/Tp extract of an NDBC buoy from its yearly historical stdmet files (#7313).
# ABOUTME: Standard library only; writes time_utc,hs_m,tp_s as plain CSV with empty values for gaps.
"""Hourly Hs and Tp extract of an NDBC buoy from historical standard meteorological files.

The yearly files are public, for example::

    https://www.ndbc.noaa.gov/data/historical/stdmet/44008h2023.txt.gz

Columns ``WVHT`` (significant wave height, m) and ``DPD`` (dominant wave
period, s) are used; ``99.00`` marks a missing value (NDBC, Measurement
Descriptions and Units, https://www.ndbc.noaa.gov/faq/measdes.shtml). A record
is used only when both are present. For each UTC hour the used record nearest
the top of the hour within 30 minutes is kept; on a tie the earlier record is
kept. This rule reproduces every hour of the held 2023 extract
``src/digitalmodel/wind_energy/data/ndbc_44008_2023_hourly.csv.gz``
(tested). Hours from ``--start`` to ``--end`` without a record are written with
empty values, so the record keeps its gaps.

Usage::

    python scripts/data/ndbc_stdmet_wave_hourly.py OUT.csv --start 2019-01-01T00:00:00Z \
        --end 2023-12-31T23:00:00Z 44008h2019.txt.gz [...]
"""

from __future__ import annotations

import argparse
import gzip
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Iterable

FORMAT = "%Y-%m-%dT%H:%M:%SZ"
MISSING = 99.0
WINDOW = timedelta(minutes=30)
_HOUR = timedelta(hours=1)


def read_records(lines: Iterable[str]) -> list[tuple[datetime, float, float]]:
    """(time, WVHT, DPD) of each stdmet line with both values present."""
    out = []
    for line in lines:
        if line.startswith("#") or not line.strip():
            continue
        f = line.split()
        hs, tp = float(f[8]), float(f[9])
        if hs >= MISSING or tp >= MISSING:
            continue
        t = datetime(int(f[0]), int(f[1]), int(f[2]), int(f[3]), int(f[4]), tzinfo=timezone.utc)
        out.append((t, hs, tp))
    return out


def hourly(records: Iterable[tuple[datetime, float, float]]) -> dict[datetime, tuple[float, float]]:
    """Nearest record to each top of hour within 30 minutes; the earlier one on a tie."""
    best: dict[datetime, tuple[timedelta, datetime, float, float]] = {}
    for t, hs, tp in records:
        floor = t.replace(minute=0, second=0, microsecond=0)
        for hour in (floor, floor + _HOUR):
            gap = abs(t - hour)
            if gap > WINDOW:
                continue
            cur = best.get(hour)
            if cur is None or (gap, t) < (cur[0], cur[1]):
                best[hour] = (gap, t, hs, tp)
    return {hour: (v[2], v[3]) for hour, v in best.items()}


def write_csv(out: Path, table: dict[datetime, tuple[float, float]], start: datetime, end: datetime) -> int:
    lines = ["time_utc,hs_m,tp_s"]
    t, valid = start, 0
    while t <= end:
        if t in table:
            hs, tp = table[t]
            lines.append(f"{t.strftime(FORMAT)},{hs:g},{tp:g}")
            valid += 1
        else:
            lines.append(f"{t.strftime(FORMAT)},,")
        t += _HOUR
    out.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return valid


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("--start", required=True, help="first hour, UTC, e.g. 2019-01-01T00:00:00Z")
    parser.add_argument("--end", required=True, help="last hour, UTC")
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args(argv)
    start = datetime.strptime(args.start, FORMAT).replace(tzinfo=timezone.utc)
    end = datetime.strptime(args.end, FORMAT).replace(tzinfo=timezone.utc)
    records = []
    for path in sorted(args.files):
        opener = gzip.open if path.suffix == ".gz" else open
        with opener(path, "rt", encoding="utf-8") as handle:
            records.extend(read_records(handle))
    valid = write_csv(args.out, hourly(records), start, end)
    print(f"{args.out}: {valid} hours with Hs and Tp from {len(records)} records")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

# ABOUTME: Build the hourly Hs/Tp extract of an NDBC buoy from its yearly historical stdmet files (#7313).
# ABOUTME: Standard library only; writes time_utc,hs_m,tp_s (or time_utc,mwd_deg) as plain CSV with empty gaps.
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
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Iterable

FORMAT = "%Y-%m-%dT%H:%M:%SZ"
MISSING = 99.0
WINDOW = timedelta(minutes=30)
_HOUR = timedelta(hours=1)


MISSING_DIRECTION = 999.0


def read_records(lines: Iterable[str], with_mwd: bool = False) -> list[tuple]:
    """(time, WVHT, DPD) of each stdmet line with both values present.

    With ``with_mwd`` each tuple also holds MWD, or ``None`` when it is missing.
    """
    out: list[tuple] = []
    for line in lines:
        if line.startswith("#") or not line.strip():
            continue
        f = line.split()
        hs, tp = float(f[8]), float(f[9])
        if hs >= MISSING or tp >= MISSING:
            continue
        t = datetime(int(f[0]), int(f[1]), int(f[2]), int(f[3]), int(f[4]), tzinfo=timezone.utc)
        if with_mwd:
            mwd = float(f[11])
            out.append((t, hs, tp, None if mwd >= MISSING_DIRECTION else mwd))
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
